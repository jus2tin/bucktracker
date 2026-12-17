-- | Track 9 Step API-2's @api_tokens@ repository: insert\/list CRUD,
-- and 'insertApiToken''s own AUDIT-47 validation (name\/scopes\/hash)
-- ahead of migration @0002@'s own @CHECK@ constraints.
module Db.ApiTokenSpec (spec) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Hspec

import Db.ApiToken (insertApiToken, listApiTokens)
import Db.Setup (expectRight, withTestDbConn)
import Domain.ApiToken (TokenScope (ScopeReadLedger))

-- | 64 lowercase hex characters — satisfies 'Db.ApiToken.validateApiTokenHash'
-- and migration @0002_api_tokens_and_webhooks.sql@'s own
-- @CHECK (length(token_sha256) = 64)@.
validHash :: Text
validHash = Text.replicate 64 "a"

spec :: Spec
spec = around withTestDbConn $
  describe "Db.ApiToken.insertApiToken" $ do
    it "round-trips a valid token with its requested name and scopes" $ \conn -> do
      tok <- insertApiToken conn "Plugin" (Set.fromList [ScopeReadLedger]) validHash >>= expectRight
      tok.name `shouldBe` "Plugin"
      tok.scopes `shouldBe` Set.fromList [ScopeReadLedger]
      all' <- listApiTokens conn
      all' `shouldBe` [tok]

    it "rejects a blank name before ever touching the database" $ \conn -> do
      result <- insertApiToken conn "   " (Set.fromList [ScopeReadLedger]) validHash
      case result of
        Left _ -> pure ()
        Right _ -> expectationFailure "expected a blank name to be rejected"
      all' <- listApiTokens conn
      all' `shouldBe` []

    it "rejects an empty scope set, without inserting a token nobody can ever use" $ \conn -> do
      result <- insertApiToken conn "No scopes" Set.empty validHash
      case result of
        Left _ -> pure ()
        Right _ -> expectationFailure "expected an empty scope set to be rejected"
      all' <- listApiTokens conn
      all' `shouldBe` []

    it "rejects a hash that isn't exactly 64 hex characters" $ \conn -> do
      result <- insertApiToken conn "Short hash" (Set.fromList [ScopeReadLedger]) "abc"
      case result of
        Left _ -> pure ()
        Right _ -> expectationFailure "expected a non-64-hex hash to be rejected"
      all' <- listApiTokens conn
      all' `shouldBe` []

    it "rejects a hash containing a non-hex character, even at exactly 64 characters" $ \conn -> do
      let notHex = Text.replicate 63 "a" <> "g"
      result <- insertApiToken conn "Bad hex" (Set.fromList [ScopeReadLedger]) notHex
      case result of
        Left _ -> pure ()
        Right _ -> expectationFailure "expected a non-hex 64-character hash to be rejected"
      all' <- listApiTokens conn
      all' `shouldBe` []
