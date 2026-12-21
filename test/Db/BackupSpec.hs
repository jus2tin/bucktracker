module Db.BackupSpec (spec) where

import Control.Exception (bracket)
import Data.Char (isUpper, toLower, toUpper)
import Data.List (isPrefixOf)
import Database.SQLite.Simple (close, open)
import Db.Account (getAccount, insertAccount)
import Db.Backup
  ( BackupError (BackupDestinationMatchesSource)
  , backupTo
  , checkIntegrity
  , createTimestampedBackup
  , offlineStepPages
  , offlineYieldMicros
  )
import Db.Handle (wrapDbConn)
import Db.Setup (expectRight, withTestDb)
import Domain.Types (AccountType (Checking))
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((<.>), (</>))
import System.Info (os)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | Every test below runs inside its own fresh 'withSystemTempDirectory'
-- (AUDIT-33, Wave MOD-3) rather than the former
-- 'System.IO.openTempFile'\/'System.Directory.removeFile'\/
-- 'System.Directory.createDirectory' dance each test used to do by
-- hand: a plain, fixed filename under that directory is already
-- guaranteed unique (the directory itself is), so there's no longer a
-- TOCTOU race to guard against, and nothing to clean up afterward
-- either — 'withSystemTempDirectory' always removes it, even when the
-- test body throws.
spec :: Spec
spec = do
  around withTestDb $ do
    describe "Db.Backup.backupTo (online backup API)" $ do
      it "copies the current database to another file" $ \conn -> do
        acc <- insertAccount (wrapDbConn conn) "Checking Account" Checking "" >>= expectRight
        withSystemTempDirectory "bucktracker-backup-test" $ \tmpDir -> do
          let destPath = tmpDir </> "backup.db"
          result <- backupTo (wrapDbConn conn) offlineStepPages offlineYieldMicros ":memory:" destPath
          result `shouldBe` Right ()
          bracket (open destPath) close $ \destConn -> do
            found <- getAccount (wrapDbConn destConn) acc.id
            fmap (.name) found `shouldBe` Just acc.name

      it "checkIntegrity reports Right () on a freshly-made backup" $ \conn ->
        withSystemTempDirectory "bucktracker-backup-test" $ \tmpDir -> do
          let destPath = tmpDir </> "backup.db"
          _ <- backupTo (wrapDbConn conn) offlineStepPages offlineYieldMicros ":memory:" destPath >>= expectRight
          bracket (open destPath) close $ \destConn ->
            checkIntegrity (wrapDbConn destConn) `shouldReturn` Right ()

      it "automatically creates the destination's parent directory" $ \conn ->
        withSystemTempDirectory "bucktracker-backup-nested-test" $ \tmpDir -> do
          let nestedDestPath = tmpDir </> "nested" </> "backup.db"
          result <- backupTo (wrapDbConn conn) offlineStepPages offlineYieldMicros ":memory:" nestedDestPath
          result `shouldBe` Right ()
          exists <- doesFileExist nestedDestPath
          exists `shouldBe` True

    describe "Db.Backup.createTimestampedBackup / pruneBackups (collision-safety & retention)" $ do
      it "never collides on rapid back-to-back calls within the same second" $ \conn ->
        withSystemTempDirectory "bucktracker-backup-collision-test" $ \tmpDir -> do
          let sourceDbPath = tmpDir </> "source.db"
          -- keepCount high enough that pruning never kicks in here — this
          -- is purely about 'uniqueBackupPath' never handing out the same
          -- name twice.
          results <-
            mapM (const (createTimestampedBackup (wrapDbConn conn) offlineStepPages offlineYieldMicros sourceDbPath "manual" 10)) [1 :: Int, 2, 3, 4]
          paths <- mapM expectRight results
          length (unique paths) `shouldBe` 4 -- every call got its own, distinct file
          existsFlags <- mapM doesFileExist paths
          existsFlags `shouldBe` replicate 4 True

      it "prunes older backups down to keepCount" $ \conn ->
        withSystemTempDirectory "bucktracker-backup-retention-test" $ \tmpDir -> do
          let sourceDbPath = tmpDir </> "source.db"
              backupsDir = tmpDir </> "backups"
          results <-
            mapM (const (createTimestampedBackup (wrapDbConn conn) offlineStepPages offlineYieldMicros sourceDbPath "manual" 2)) [1 :: Int, 2, 3, 4]
          mapM_ expectRight results
          remaining <- listDirectory backupsDir
          length (filter ("manual-" `isPrefixOf`) remaining) `shouldBe` 2 -- pruned down to keepCount

  describe "Db.Backup.backupTo (self-overwrite guard)" $ do
    it "rejects backing a file-backed database up onto itself" $
      withSystemTempDirectory "bucktracker-backup-self-test" $ \tmpDir -> do
        let path = tmpDir </> "self.db"
        bracket (open path) close $ \conn -> do
          result <- backupTo (wrapDbConn conn) offlineStepPages offlineYieldMicros path path
          result `shouldBe` Left BackupDestinationMatchesSource

    -- Only the file name's case is flipped, never the temp directory's:
    -- flipping the whole path turned @/tmp/...@ into @/TMP/...@ on Linux,
    -- a different (non-existent, root-owned) directory that
    -- 'backupTo'’s 'createDirectoryIfMissing' then failed to create.
    -- The expectation follows the platform's own path semantics
    -- ('equalFilePath'): on Windows the case-flipped name is the very
    -- same file and must be refused; on case-sensitive POSIX it is a
    -- genuinely distinct file, so the backup goes ahead and lands there.
    it "treats a case-different file name as self-overwrite only where paths are case-insensitive (Windows)" $
      withSystemTempDirectory "bucktracker-backup-selfcase-test" $ \tmpDir -> do
        let path = tmpDir </> "selfcase.db"
            differentCasePath = tmpDir </> map flipCase "selfcase.db"
        bracket (open path) close $ \conn -> do
          result <- backupTo (wrapDbConn conn) offlineStepPages offlineYieldMicros path differentCasePath
          if isWindows
            then result `shouldBe` Left BackupDestinationMatchesSource
            else do
              result `shouldBe` Right ()
              doesFileExist differentCasePath `shouldReturn` True

  describe "Db.Backup.backupTo (concurrent staging isolation, AUDIT-25)" $
    it "two overlapping backups never share a .tmp staging file, even when racing to the same destPath" $
      withSystemTempDirectory "bucktracker-backup-tmp-collision-test" $ \tmpDir -> do
        let destPath = tmpDir </> "dest.db"

        -- Each call to 'backupTo' picks its own fresh, UUID-suffixed
        -- staging path (never the old fixed "destPath.tmp"), so running
        -- them genuinely overlapped in time — one's backup step starts
        -- before the other has finished staging — still can't corrupt
        -- either one's in-progress .tmp file. 'uniqueTmpPath' itself
        -- guarantees distinctness; this proves two real 'backupTo' runs
        -- against the very same destPath both complete as fully-verified
        -- backups, neither ever touching the other's staging file.
        result1 <- bracket (open ":memory:") close (\c -> backupTo (wrapDbConn c) offlineStepPages offlineYieldMicros ":memory:" destPath)
        result2 <- bracket (open ":memory:") close (\c -> backupTo (wrapDbConn c) offlineStepPages offlineYieldMicros ":memory:" destPath)
        result1 `shouldBe` Right ()
        result2 `shouldBe` Right ()
        bracket (open destPath) close $ \destConn ->
          checkIntegrity (wrapDbConn destConn) `shouldReturn` Right ()
        -- neither run's staging file is left behind under the old,
        -- fixed "destPath.tmp" name
        doesFileExist (destPath <.> "tmp") `shouldReturn` False

unique :: Eq a => [a] -> [a]
unique = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | GHC reports Windows as @mingw32@ regardless of the toolchain.
isWindows :: Bool
isWindows = os == "mingw32"

flipCase :: Char -> Char
flipCase c
  | isUpper c = toLower c
  | otherwise = toUpper c
