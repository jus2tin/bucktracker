-- | MTL-03: focused unit tests for the MTL @Has*@ @ReaderT@\/@ExceptT@
-- pattern (@docs\/phases\/mtl-has-reader-pattern-spec.md@) — not an
-- end-to-end HTTP test (those already live in every other
-- "Api.*Spec"), just the plumbing itself: capability lookups over
-- 'ConnEnv', 'db'\/'dbE' against a real (in-memory) 'DbConn', and
-- 'runConnMutation''s 'Left'\/'Right' routing.
module Api.MonadSpec (spec) where

import Control.Monad (void)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.Reader (runReaderT)
import Control.Exception (bracket)
import qualified Data.Vault.Lazy as Vault
import Data.Text (Text)
import Db.Handle (wrapDbPool)
import Db.Pool (closePool, createPool)
import Db.Setup (withTestDbConn)
import Servant (runHandler)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Api.Assets (emptyAssetManifest)
import Api.Error (domainErrorText)
import Api.Middleware (CsrfToken (CsrfToken), generateCsrfToken, unCsrfToken)
import Api.Monad
  ( ActionM
  , AppEnv (AppEnv)
  , ConnEnv (ConnEnv)
  , askCreateBackup
  , askCsrfToken
  , askDbConn
  , db
  , dbE
  , runAppM
  , runConnMutation
  )
import qualified Db.Account as Db
import Domain.Error (DomainError (EmptyName))
import Domain.Types (AccountType (Checking))

spec :: Spec
spec = do
  describe "Has* capability lookups over ConnEnv" $
    around withTestDbConn $ do
      it "askCsrfToken reads the ConnEnv's CsrfToken" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        result <- runReaderT askCsrfToken env
        unCsrfToken result `shouldBe` "tok"

      it "askCreateBackup reads the ConnEnv's backup capability" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        result <- runReaderT askCreateBackup env
        (case result of Nothing -> True; Just _ -> False) `shouldBe` True

      it "askDbConn reads the ConnEnv's connection" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        borrowed <- runReaderT askDbConn env
        accounts <- Db.listAccounts borrowed
        accounts `shouldBe` []

  describe "db / dbE over ConnEnv" $
    around withTestDbConn $ do
      it "db runs a plain Db.* query against the checked-out connection" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        accounts <- runReaderT (db Db.listAccounts) env
        accounts `shouldBe` []

      it "dbE passes through a Right result" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        outcome <-
          runExceptT
            (runReaderT (dbE domainErrorText (\c -> Db.insertAccount c "Checking" Checking "")) env)
        case outcome of
          Right acc -> acc.name `shouldBe` "Checking"
          Left err -> expectationFailure ("expected Right, got Left " <> show err)

      it "dbE maps a Left DomainError via the supplied toText" $ \conn -> do
        let env = ConnEnv conn "test.db" (CsrfToken "tok") Nothing emptyAssetManifest
        outcome <-
          runExceptT
            (runReaderT (dbE domainErrorText (\c -> Db.insertAccount c "" Checking "")) env)
        outcome `shouldBe` Left (domainErrorText (EmptyName "account"))

  describe "runConnMutation" $
    around withTestAppEnv $ do
      it "routes a Left outcome into the onOutcome callback" $ \env -> do
        result <- runHandler (runAppM env (runConnMutation pure failingAction))
        result `shouldBe` Right (Left "boom")

      it "routes a Right outcome into the onOutcome callback" $ \env -> do
        result <- runHandler (runAppM env (runConnMutation pure (pure "ok" :: ActionM Text)))
        result `shouldBe` Right (Right "ok")

      it "runs the mutation and the outcome callback against the same checkout" $ \env -> do
        result <-
          runHandler
            ( runAppM
                env
                ( runConnMutation
                    (either (const (pure Nothing)) (const (db (fmap listToMaybeAccount . Db.listAccounts))))
                    (void (db (\c -> Db.insertAccount c "Checking" Checking "")))
                )
            )
        case result of
          Right (Just acc) -> acc.name `shouldBe` "Checking"
          Right Nothing -> expectationFailure "expected the inserted account to be visible within the same checkout"
          Left err -> expectationFailure ("expected a successful ServerError-free run, got " <> show err)

failingAction :: ActionM Text
failingAction = throwError "boom"

listToMaybeAccount :: [a] -> Maybe a
listToMaybeAccount []      = Nothing
listToMaybeAccount (x : _) = Just x

-- | Builds a real, pooled 'AppEnv' (file-backed, migrated once via
-- 'Db.Pool.createPool') for 'runConnMutation' tests, which need a
-- genuine 'Api.Monad.withConnEnv' pool checkout underneath — unlike the
-- bare-'DbConn' 'ConnEnv' tests above. No backup capability wired up
-- (not under test here).
withTestAppEnv :: (AppEnv -> IO ()) -> IO ()
withTestAppEnv action =
  withSystemTempDirectory "bucktracker-monad-test" $ \dir ->
    bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool -> do
      csrfToken <- generateCsrfToken
      multipartVaultKey <- Vault.newKey
      action (AppEnv (wrapDbPool Nothing pool) dir (dir </> "test.db") 8080 csrfToken multipartVaultKey Nothing emptyAssetManifest)
