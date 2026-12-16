module Db.TxSpec (spec) where

import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad.Except (ExceptT (..))
import Data.Text (Text)
import Database.SQLite.Simple (Connection, Only (Only), execute, execute_, query_)
import Db.Handle (wrapDbConn)
import Db.Setup (withTestDb)
import Db.Tx (withImmediateTransaction, withImmediateTransactionE, withReadSnapshot)
import Test.Hspec

newtype Boom = Boom String deriving stock (Show)
instance Exception Boom

spec :: Spec
spec = around withTestDb $
  describe "Db.Tx" $ do
    describe "withImmediateTransaction" $ do
      it "commits every write once the action completes normally" $ \conn -> do
        withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Checking")
        names <- accountNames conn
        names `shouldBe` ["Checking"]

      it "rolls back every write so far if the action throws, and re-throws" $ \conn -> do
        result <-
          try (withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Checking" >> throwIO (Boom "nope")))
            :: IO (Either Boom ())
        case result of
          Left (Boom _) -> pure ()
          Right () -> expectationFailure "expected the action to throw"
        names <- accountNames conn
        names `shouldBe` []

      it "leaves the connection usable for a later transaction after a rollback" $ \conn -> do
        _ <-
          try (withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Checking" >> throwIO (Boom "nope")))
            :: IO (Either Boom ())
        withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Savings")
        names <- accountNames conn
        names `shouldBe` ["Savings"]

      it "rolls back if COMMIT itself fails (AUDIT-21: a deferred foreign-key violation), leaving the connection usable afterward" $ \conn -> do
        result <-
          try
            ( withImmediateTransaction (wrapDbConn conn) $ do
                execute_ conn "PRAGMA defer_foreign_keys = ON"
                insertAccount conn "Checking"
                insertGhostTransaction conn
            )
            :: IO (Either SomeException ())
        case result of
          Left _ -> pure ()
          Right () -> expectationFailure "expected COMMIT to throw on the deferred foreign-key violation"
        names <- accountNames conn
        names `shouldBe` []
        -- the connection is left clean, not stuck mid-transaction:
        withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Savings")
        names2 <- accountNames conn
        names2 `shouldBe` ["Savings"]

    describe "withImmediateTransactionE" $ do
      it "commits every write when the action returns Right" $ \conn -> do
        result <- withImmediateTransactionE (wrapDbConn conn) (ExceptT (Right <$> insertAccount conn "Checking")) :: IO (Either Text ())
        result `shouldBe` Right ()
        names <- accountNames conn
        names `shouldBe` ["Checking"]

      it "rolls back every write so far when the action returns Left, without throwing" $ \conn -> do
        result <-
          withImmediateTransactionE (wrapDbConn conn) (ExceptT (insertAccount conn "Checking" >> pure (Left "nope")))
            :: IO (Either Text ())
        result `shouldBe` Left "nope"
        names <- accountNames conn
        names `shouldBe` []

      it "leaves the connection usable for a later transaction after a Left rollback" $ \conn -> do
        _ <-
          withImmediateTransactionE (wrapDbConn conn) (ExceptT (insertAccount conn "Checking" >> pure (Left "nope")))
            :: IO (Either Text ())
        withImmediateTransaction (wrapDbConn conn) (insertAccount conn "Savings")
        names <- accountNames conn
        names `shouldBe` ["Savings"]

    describe "withReadSnapshot" $
      it "returns whatever the read action produces, without writing anything itself" $ \conn -> do
        insertAccount conn "Checking"
        names <- withReadSnapshot (wrapDbConn conn) (accountNames conn)
        names `shouldBe` ["Checking"]

insertAccount :: Connection -> Text -> IO ()
insertAccount conn accName =
  execute conn "INSERT INTO accounts (name, type, archived_at) VALUES (?, 'checking', NULL)" (Only accName)

-- | An inflow transaction pointing at an account id that doesn't
-- exist. Only legal with @PRAGMA defer_foreign_keys = ON@ first: the
-- foreign-key violation is then deferred until @COMMIT@, instead of
-- failing this @INSERT@ immediately — exactly the "COMMIT itself
-- fails" case AUDIT-21 fixes.
insertGhostTransaction :: Connection -> IO ()
insertGhostTransaction conn =
  execute_
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount) \
    \VALUES (999999, '2026-01-01', 'Ghost', 'uncleared', 'inflow', 100)"

accountNames :: Connection -> IO [Text]
accountNames conn = map (\(Only n) -> n) <$> query_ conn "SELECT name FROM accounts ORDER BY id"
