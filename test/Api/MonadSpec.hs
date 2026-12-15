-- | MTL-03: focused unit tests for the MTL @Has*@ @ReaderT@\/@ExceptT@
-- pattern (@docs\/phases\/mtl-has-reader-pattern-spec.md@, simplified
-- AUDIT-39) — not an end-to-end HTTP test (those already live in every
-- other "Api.*Spec"), just the plumbing itself: 'HasAppEnv' capability
-- lookups over 'ConnEnv' (which now embeds the whole 'AppEnv'), 'db'\/
-- 'dbE' against a real (pooled) 'DbConn', and 'runConnMutation''s
-- 'Left'\/'Right' routing.
module Api.MonadSpec (spec) where

import Control.Monad (void)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.Reader (runReaderT)
import Control.Exception (bracket)
import qualified Data.Vault.Lazy as Vault
import Data.Text (Text)
import Db.Handle (wrapDbPool, withDbConn)
import Db.Pool (closePool, createPool)
import Servant (runHandler)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Api.Assets (emptyAssetManifest)
import Api.Middleware (generateCsrfToken, CsrfToken (unCsrfToken))
import Api.Monad
  ( ActionM
  , AppEnv (AppEnv, appCsrfToken, appPool)
  , AppError (ErrDomain, ErrForm)
  , ConnEnv (ConnEnv, connApp)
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
import Infra.Webhook (noopWebhookDispatcher)

spec :: Spec
spec = do
  describe "HasAppEnv capability lookups over ConnEnv" $
    around withTestConnEnv $ do
      it "askCsrfToken reads the embedded AppEnv's CsrfToken" $ \env -> do
        result <- runReaderT askCsrfToken env
        result.unCsrfToken `shouldBe` env.connApp.appCsrfToken.unCsrfToken

      it "askCreateBackup reads the embedded AppEnv's backup capability" $ \env -> do
        result <- runReaderT askCreateBackup env
        (case result of Nothing -> True; Just _ -> False) `shouldBe` True

      it "askDbConn reads the ConnEnv's own connection" $ \env -> do
        borrowed <- runReaderT askDbConn env
        accounts <- Db.listAccounts borrowed
        accounts `shouldBe` []

  describe "db / dbE over ConnEnv" $
    around withTestConnEnv $ do
      it "db runs a plain Db.* query against the checked-out connection" $ \env -> do
        accounts <- runReaderT (db Db.listAccounts) env
        accounts `shouldBe` []

      it "dbE passes through a Right result" $ \env -> do
        outcome <-
          runExceptT
            (runReaderT (dbE (\c -> Db.insertAccount c "Checking" Checking "")) env)
        case outcome of
          Right acc -> acc.name `shouldBe` "Checking"
          Left err -> expectationFailure ("expected Right, got Left " <> show err)

      it "dbE wraps a Left DomainError as ErrDomain" $ \env -> do
        outcome <-
          runExceptT
            (runReaderT (dbE (\c -> Db.insertAccount c "" Checking "")) env)
        outcome `shouldBe` Left (ErrDomain (EmptyName "account"))

  describe "runConnMutation" $
    around withTestAppEnv $ do
      it "routes a Left outcome into the onOutcome callback" $ \env -> do
        result <- runHandler (runAppM env (runConnMutation pure failingAction))
        result `shouldBe` Right (Left (ErrForm "boom"))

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
failingAction = throwError (ErrForm "boom")

listToMaybeAccount :: [a] -> Maybe a
listToMaybeAccount []      = Nothing
listToMaybeAccount (x : _) = Just x

-- | Builds a real, pooled 'AppEnv' (file-backed, migrated once via
-- 'Db.Pool.createPool') for 'runConnMutation' tests, which need a
-- genuine 'Api.Monad.withConnEnv' pool checkout underneath. No backup
-- capability wired up (not under test here).
withTestAppEnv :: (AppEnv -> IO ()) -> IO ()
withTestAppEnv action =
  withSystemTempDirectory "bucktracker-monad-test" $ \dir ->
    bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool -> do
      csrfToken <- generateCsrfToken
      multipartVaultKey <- Vault.newKey
      action (AppEnv (wrapDbPool Nothing pool) dir (dir </> "test.db") 8080 csrfToken multipartVaultKey Nothing emptyAssetManifest noopWebhookDispatcher)

-- | 'withTestAppEnv', plus one 'DbConn' borrowed from that same pool
-- for the duration — a 'ConnEnv' exactly as 'Api.Monad.withConnEnv'
-- would build one (AUDIT-39: 'ConnEnv' now embeds the whole 'AppEnv' it
-- came from, rather than one field per capability), for the
-- capability-lookup\/'db'\/'dbE' tests above that exercise 'ConnEnv'
-- directly without going through a real HTTP 'AppM' handler.
withTestConnEnv :: (ConnEnv -> IO ()) -> IO ()
withTestConnEnv action =
  withTestAppEnv $ \env ->
    withDbConn env.appPool (\conn -> action (ConnEnv conn env))
