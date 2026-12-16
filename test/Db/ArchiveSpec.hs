module Db.ArchiveSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Database.SQLite.Simple (Connection, Only (..), close, execute, execute_, open, query_)
import qualified Db.Account as Account
import Db.Account (insertAccount)
import Db.Archive
  ( RestoreError (..)
  , RestoreMode (..)
  , exportLedgerArchive
  , restoreLedgerArchive
  )
import Db.Assignment (setAssignment)
import Db.Backup (checkIntegrity)
import Db.Category (insertCategory, insertCategoryGroup)
import qualified Db.Forecast as Forecast
import Db.Handle (wrapDbConn)
import Db.Maintenance (WalCheckpointBusy (..), eraseAllLedgerData)
import Db.Migrations (runMigrations)
import Db.Setup (expectRight, withTestDb)
import Db.Transaction (insertInflow)
import Domain.Archive (ArchiveEnvelope (..), LedgerArchiveV1 (..), buildArchiveEnvelope, validateAndVerifyArchive, verifiedLedger)
import Domain.ArchiveSpec (genLedger)
import Domain.Projection (ForecastScenario (..))
import Domain.Types (AccountType (Checking, CreditCard), TransactionStatus (Cleared), cents, mkYearMonth)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck
import Test.Hspec

-- | A fixed, deterministic export timestamp -- irrelevant to every
-- assertion below (the archive's own round-trip equality never
-- compares it against anything but itself).
asOf :: UTCTime
asOf = UTCTime (fromGregorian 2026 1 1) 0

-- | The two sentinel values the GDPR forensic-erasure test plants, then
-- checks are byte-for-byte gone from disk afterward -- an IBAN pattern
-- 'Domain.Types.mkIban' accepts, and a payee string distinctive enough
-- that it could never appear by coincidence elsewhere in the file (a
-- migration's own SQL text, a column name, ...).
sentinelIban :: Text
sentinelIban = "NL99TEST0123456789"

sentinelPayee :: Text
sentinelPayee = "SECRET_MERCHANT_XYZ"

-- | Seeds one account, one category group\/category, one assignment
-- and one inflow transaction -- small, but touching every table
-- 'exportLedgerArchive' reads except 'Db.Goal', 'Db.Recurring',
-- 'Db.PayeeRule' and 'Db.Forecast' (all legitimately empty lists here,
-- already covered on their own by "Domain.ArchiveSpec"'s ARCH-1
-- property test, which this integration test does not need to repeat).
seedLedger :: Connection -> IO ()
seedLedger conn = do
  let dbConn = wrapDbConn conn
  acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
  grp <- insertCategoryGroup dbConn "Everyday" >>= expectRight
  cat <- insertCategory dbConn grp.id "Groceries" >>= expectRight
  january <- expectRight (mkYearMonth 2026 1)
  setAssignment dbConn cat.id january (cents 5000)
  _tx <- insertInflow dbConn acc.id (fromGregorian 2026 1 5) "Salary" Cleared (cents 150000) Nothing >>= expectRight
  pure ()

spec :: Spec
spec = do
  around withTestDb $ do
    describe "Db.Archive.exportLedgerArchive / restoreLedgerArchive" $ do
      it "round-trips a seeded ledger into a fresh, empty database (IntoEmpty)" $ \conn -> do
        seedLedger conn
        envelope <- exportLedgerArchive (wrapDbConn conn) asOf
        length envelope.ledger.accounts `shouldBe` 1
        length envelope.ledger.transactions `shouldBe` 1
        withTestDb $ \targetConn -> do
          result <- restoreLedgerArchive (wrapDbConn targetConn) ":memory:" IntoEmpty envelope
          result `shouldBe` Right ()
          reExported <- exportLedgerArchive (wrapDbConn targetConn) asOf
          reExported.ledger `shouldBe` envelope.ledger

      it "rejects IntoEmpty against a target that already has ledger data" $ \conn -> do
        seedLedger conn
        envelope <- exportLedgerArchive (wrapDbConn conn) asOf
        withTestDb $ \targetConn -> do
          seedLedger targetConn -- target is non-empty
          result <- restoreLedgerArchive (wrapDbConn targetConn) ":memory:" IntoEmpty envelope
          result `shouldBe` Left RestoreTargetNotEmpty

      it "rejects an archive whose payload hash has been tampered with" $ \conn -> do
        seedLedger conn
        envelope <- exportLedgerArchive (wrapDbConn conn) asOf
        let tampered = envelope {payloadSha256 = envelope.payloadSha256 <> "0"}
        withTestDb $ \targetConn -> do
          result <- restoreLedgerArchive (wrapDbConn targetConn) ":memory:" IntoEmpty tampered
          result `shouldBe` Left RestoreHashMismatch

      it "ReplaceWithBackup backs up the old data before replacing it with the imported archive" $ \sourceConn -> do
        seedLedger sourceConn
        importedEnvelope <- exportLedgerArchive (wrapDbConn sourceConn) asOf
        withSystemTempDirectory "bucktracker-archive-restore-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "target.db"
          bracket (open dbPath) close $ \targetConn -> do
            execute_ targetConn "PRAGMA foreign_keys = ON"
            runMigrations (wrapDbConn targetConn)
            -- Pre-existing data on the *target*, distinct from what's
            -- being imported -- this is what the pre-restore backup
            -- must preserve.
            _ <- insertAccount (wrapDbConn targetConn) "Old Savings" Checking "" >>= expectRight
            result <- restoreLedgerArchive (wrapDbConn targetConn) dbPath ReplaceWithBackup importedEnvelope
            result `shouldBe` Right ()
            reExported <- exportLedgerArchive (wrapDbConn targetConn) asOf
            reExported.ledger `shouldBe` importedEnvelope.ledger
          let backupsDir = tmpDir </> "backups"
          backupExists <- doesDirectoryExist backupsDir
          backupExists `shouldBe` True
          backupFiles <- listDirectory backupsDir
          backupFiles `shouldSatisfy` any ("pre-restore-" `isPrefixOf`)
          [backupFile] <- pure backupFiles
          backedUpAccounts <- bracket (open (backupsDir </> backupFile)) close (Account.listAccounts . wrapDbConn)
          map (.name) backedUpAccounts `shouldBe` ["Old Savings"]

      it "ReplaceWithBackup erases a target containing a CreditCard account without a foreign-key violation (T71-01)" $ \sourceConn -> do
        seedLedger sourceConn
        importedEnvelope <- exportLedgerArchive (wrapDbConn sourceConn) asOf
        withSystemTempDirectory "bucktracker-archive-restore-cc-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "target.db"
          bracket (open dbPath) close $ \targetConn -> do
            execute_ targetConn "PRAGMA foreign_keys = ON"
            runMigrations (wrapDbConn targetConn)
            card <- insertAccount (wrapDbConn targetConn) "Old Visa" CreditCard "" >>= expectRight
            _tx <- insertInflow (wrapDbConn targetConn) card.id (fromGregorian 2026 1 5) "Old purchase" Cleared (cents 5000) Nothing >>= expectRight
            result <- restoreLedgerArchive (wrapDbConn targetConn) dbPath ReplaceWithBackup importedEnvelope
            result `shouldBe` Right ()
            reExported <- exportLedgerArchive (wrapDbConn targetConn) asOf
            reExported.ledger `shouldBe` importedEnvelope.ledger

      it "preserves an archived forecast scenario's archived status across export and restore (T71-03)" $ \conn -> do
        seedLedger conn
        sid <- Forecast.insertScenario (wrapDbConn conn) "Old Plan" >>= expectRight
        execute conn "UPDATE forecast_scenarios SET archived_at = ? WHERE id = ?" (asOf, sid)
        envelope <- exportLedgerArchive (wrapDbConn conn) asOf
        case envelope.ledger.forecastScenarios of
          [scenario] -> scenario.archivedAt `shouldBe` Just asOf
          _ -> expectationFailure "expected exactly one forecast scenario"
        withTestDb $ \targetConn -> do
          result <- restoreLedgerArchive (wrapDbConn targetConn) ":memory:" IntoEmpty envelope
          result `shouldBe` Right ()
          reExported <- exportLedgerArchive (wrapDbConn targetConn) asOf
          reExported.ledger `shouldBe` envelope.ledger

  -- | AUDIT-41 (ARCH-1): "Domain.ArchiveSpec"'s own ARCH-1 property only
  -- ever round-trips through 'Data.Aeson.encode'\/'Data.Aeson.eitherDecode'
  -- in memory — it never actually touches a real, migrated SQLite
  -- database. This closes that gap: every 'Domain.ArchiveSpec.genLedger'
  -- case restores cleanly into a fresh @:memory:@ database
  -- ('restoreLedgerArchive' itself, not just the pure codec), re-exports
  -- byte-identically, and leaves the database passing both
  -- @PRAGMA integrity_check@ and @PRAGMA foreign_key_check@ — so a
  -- restore that merely "looks right" in memory but would actually
  -- violate a real @FOREIGN KEY@\/@CHECK@ constraint (or leave a
  -- corrupted page behind) can never pass unnoticed. @maxSuccess = 30@:
  -- each case spins up a real SQLite connection and runs a full
  -- migration, so this is deliberately far more expensive per case than
  -- the in-memory property it complements.
  describe "Db.Archive (ARCH-1): restoring genLedger into a real, migrated SQLite database" $
    modifyMaxSuccess (const 30) $
      it "succeeds, re-exports an identical archive, and leaves integrity_check/foreign_key_check clean" $
        property $
          forAll genLedger $ \ledger ->
            ioProperty $ case validateAndVerifyArchive ledger of
              Left errs -> pure (counterexample ("initial validation failed: " ++ show errs) False)
              Right verified ->
                withTestDb $ \targetConn -> do
                  let envelope = buildArchiveEnvelope asOf (verifiedLedger verified)
                  result <- restoreLedgerArchive (wrapDbConn targetConn) ":memory:" IntoEmpty envelope
                  case result of
                    Left err -> pure (counterexample ("restore failed: " ++ show err) False)
                    Right () -> do
                      reExported <- exportLedgerArchive (wrapDbConn targetConn) asOf
                      integrity <- checkIntegrity (wrapDbConn targetConn)
                      fkViolations <- query_ targetConn "PRAGMA foreign_key_check" :: IO [(Text, Int, Text, Int)]
                      let expected = verifiedLedger verified
                          actual = reExported.ledger
                          diffs =
                            [ fieldLabel
                            | (fieldLabel, eq) <-
                                [ ("settings" :: String, expected.settings == actual.settings)
                                , ("accounts", expected.accounts == actual.accounts)
                                , ("categoryGroups", expected.categoryGroups == actual.categoryGroups)
                                , ("categories", expected.categories == actual.categories)
                                , ("categoryGoals", expected.categoryGoals == actual.categoryGoals)
                                , ("assignments", expected.assignments == actual.assignments)
                                , ("transactions", expected.transactions == actual.transactions)
                                , ("recurringRules", expected.recurringRules == actual.recurringRules)
                                , ("payeeRules", expected.payeeRules == actual.payeeRules)
                                , ("forecastScenarios", expected.forecastScenarios == actual.forecastScenarios)
                                ]
                            , not eq
                            ]
                      pure $
                        counterexample ("re-exported ledger differs in fields: " ++ show diffs ++ "\nexpected: " ++ show expected ++ "\nactual: " ++ show actual) (actual == expected)
                          .&&. counterexample ("integrity_check failed: " ++ show integrity) (integrity == Right ())
                          .&&. counterexample ("foreign_key_check reported violations: " ++ show fkViolations) (null fkViolations)

  around withTestDb $
    describe "Db.Maintenance.eraseAllLedgerData with a CreditCard account (T71-01)" $
      it "erases ledger data without a foreign-key violation when a CreditCard account's payment category still has rows" $ \conn -> do
        card <- insertAccount (wrapDbConn conn) "ICS Visa" CreditCard "" >>= expectRight
        _tx <- insertInflow (wrapDbConn conn) card.id (fromGregorian 2026 1 5) sentinelPayee Cleared (cents 10000) Nothing >>= expectRight
        eraseAllLedgerData (wrapDbConn conn)
        rows <- query_ conn "SELECT COUNT(*) FROM accounts"
        rows `shouldBe` [Only (0 :: Int)]

  around withTestDb $
    describe "Db.Maintenance.eraseAllLedgerData PRAGMA isolation (AUDIT-42)" $ do
      it "leaves secure_delete OFF on the connection it hands back to the pool" $ \conn -> do
        seedLedger conn
        eraseAllLedgerData (wrapDbConn conn)
        rows <- query_ conn "PRAGMA secure_delete"
        rows `shouldBe` [Only (0 :: Int)]

      it "restores secure_delete even when the erase itself fails" $ \conn -> do
        execute_ conn "DROP TABLE webhooks"
        eraseAllLedgerData (wrapDbConn conn) `shouldThrow` anyException
        rows <- query_ conn "PRAGMA secure_delete"
        rows `shouldBe` [Only (0 :: Int)]

  describe "a concurrent reader blocking the WAL checkpoint (AUDIT-42)" $ do
    it "makes eraseAllLedgerData fail with WalCheckpointBusy instead of claiming a clean wipe" $
      withBlockedCheckpoint $ \_ conn -> do
        eraseAllLedgerData (wrapDbConn conn) `shouldThrow` (\WalCheckpointBusy -> True)
        rows <- query_ conn "PRAGMA secure_delete"
        rows `shouldBe` [Only (0 :: Int)]

    it "never strands a ReplaceWithBackup restore halfway: the archive's rows still land" $
      withBlockedCheckpoint $ \dbPath conn -> do
        envelope <- exportLedgerArchive (wrapDbConn conn) asOf
        restoreLedgerArchive (wrapDbConn conn) dbPath ReplaceWithBackup envelope `shouldReturn` Right ()
        rows <- query_ conn "SELECT COUNT(*) FROM transactions"
        rows `shouldBe` [Only (1 :: Int)]

  describe "Db.Maintenance.eraseAllLedgerData (GDPR right to erasure)" $
    it "leaves no trace of a sentinel IBAN or payee anywhere in the on-disk file" $
      withSystemTempDirectory "bucktracker-erase-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "forensic.db"
        bracket (open dbPath) close $ \conn -> do
          execute_ conn "PRAGMA foreign_keys = ON"
          runMigrations (wrapDbConn conn)
          let dbConn = wrapDbConn conn
          acc <- insertAccount dbConn "Sentinel Checking" Checking sentinelIban >>= expectRight
          _tx <- insertInflow dbConn acc.id (fromGregorian 2026 1 5) sentinelPayee Cleared (cents 10000) Nothing >>= expectRight
          pure ()

        -- Red first: confirm the sentinels are genuinely present before
        -- erasure, so a false "no trace found" below can never be
        -- mistaken for success.
        beforeBytes <- BS.readFile dbPath
        BS.isInfixOf (encodeUtf8 sentinelPayee) beforeBytes `shouldBe` True

        bracket (open dbPath) close (eraseAllLedgerData . wrapDbConn)

        afterBytes <- BS.readFile dbPath
        BS.isInfixOf (encodeUtf8 sentinelIban) afterBytes `shouldBe` False
        BS.isInfixOf (encodeUtf8 sentinelPayee) afterBytes `shouldBe` False

        walExists <- doesFileExist (dbPath <> "-wal")
        when walExists $ do
          walBytes <- BS.readFile (dbPath <> "-wal")
          BS.isInfixOf (encodeUtf8 sentinelIban) walBytes `shouldBe` False
          BS.isInfixOf (encodeUtf8 sentinelPayee) walBytes `shouldBe` False

-- | A seeded WAL-mode database whose checkpoint can never complete: a
-- second connection holds a read snapshot open for the whole action.
withBlockedCheckpoint :: (FilePath -> Connection -> IO ()) -> IO ()
withBlockedCheckpoint action =
  withSystemTempDirectory "bucktracker-checkpoint-test" $ \tmpDir -> do
    let dbPath = tmpDir </> "busy.db"
    bracket (open dbPath) close $ \conn -> do
      _ <- query_ conn "PRAGMA journal_mode = WAL" :: IO [Only Text]
      execute_ conn "PRAGMA foreign_keys = ON"
      runMigrations (wrapDbConn conn)
      seedLedger conn
      bracket (open dbPath) close $ \reader -> do
        execute_ reader "BEGIN DEFERRED"
        _ <- query_ reader "SELECT COUNT(*) FROM accounts" :: IO [Only Int]
        action dbPath conn
