module Db.AccountSpec (spec) where

import Db.Account (archiveAccount, getAccount, insertAccount, listAccounts, unarchiveAccount)
import Db.Setup (expectRight, withTestDb)
import Domain.Account (isArchived)
import Domain.Error (DomainError (EmptyName))
import Domain.Types (AccountType (Cash, Checking, Tracking))
import Test.Hspec

spec :: Spec
spec = around withTestDb $
  describe "Db.Account" $ do
    it "rejects an empty name without adding a row" $ \conn -> do
      result <- insertAccount conn "   " Checking ""
      result `shouldBe` Left (EmptyName "account")
      accounts <- listAccounts conn
      accounts `shouldBe` []

    it "round-trips a valid account" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      acc.name `shouldBe` "Checking Account"
      acc.accountType `shouldBe` Checking
      isArchived acc `shouldBe` False
      found <- getAccount conn acc.id
      found `shouldBe` Just acc

    it "listAccounts returns all accounts, sorted by id" $ \conn -> do
      a1 <- insertAccount conn "A" Checking "" >>= expectRight
      a2 <- insertAccount conn "B" Tracking "" >>= expectRight
      accounts <- listAccounts conn
      accounts `shouldBe` [a1, a2]

    it "archiveAccount sets archived_at, which persists on re-fetch" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      maybeArchived <- getAccount conn acc.id
      case maybeArchived of
        Just archived -> isArchived archived `shouldBe` True
        Nothing -> expectationFailure "account disappeared after archiveAccount"

    it "archiveAccount is idempotent: archiving twice doesn't move the timestamp" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      firstArchive <- getAccount conn acc.id
      archiveAccount conn acc.id
      secondArchive <- getAccount conn acc.id
      fmap (.archivedAt) secondArchive `shouldBe` fmap (.archivedAt) firstArchive

    it "unarchiveAccount clears archived_at" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      unarchiveAccount conn acc.id
      maybeActive <- getAccount conn acc.id
      case maybeActive of
        Just active -> isArchived active `shouldBe` False
        Nothing -> expectationFailure "account disappeared after unarchiveAccount"
