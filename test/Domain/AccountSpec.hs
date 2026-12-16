module Domain.AccountSpec (spec) where

import Data.Proxy (Proxy (Proxy))
import qualified Data.Text as Text
import Domain.Account
import Domain.Error (DomainError (..))
import Domain.Gen (World (..), genWorld)
import Domain.Transaction (transactionAmount)
import Domain.Types
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Classes.Base (monoidLaws, semigroupLaws)
import Test.Laws (testLaws)

spec :: Spec
spec = do
  describe "mkAccountKind" $ do
    it "accepts a CreditCard type paired with Just a payment category" $
      property $ \cid -> mkAccountKind CreditCard (Just cid) == Just (CreditCardAccount cid)

    it "accepts every non-CreditCard type paired with Nothing" $ do
      mkAccountKind Checking Nothing `shouldBe` Just CheckingAccount
      mkAccountKind Savings Nothing `shouldBe` Just SavingsAccount
      mkAccountKind Cash Nothing `shouldBe` Just CashAccount
      mkAccountKind Tracking Nothing `shouldBe` Just TrackingAccount

    it "rejects a CreditCard type paired with Nothing (the AUDIT-hole mkAccount used to silently allow)" $
      mkAccountKind CreditCard Nothing `shouldBe` Nothing

    it "rejects a non-CreditCard type paired with Just a payment category" $
      property $ \cid -> do
        mkAccountKind Checking (Just cid) `shouldBe` Nothing
        mkAccountKind Savings (Just cid) `shouldBe` Nothing
        mkAccountKind Cash (Just cid) `shouldBe` Nothing
        mkAccountKind Tracking (Just cid) `shouldBe` Nothing

    it "accountKindType . accountKindPaymentCategoryId round-trips every AccountKind back through mkAccountKind" $
      property $ \kind -> mkAccountKind (accountKindType kind) (accountKindPaymentCategoryId kind) == Just kind

  describe "mkAccount" $ do
    it "rejects an empty (or whitespace-only) name" $
      mkAccount (AccountId 1) "   " CheckingAccount "" `shouldBe` Left (EmptyName "account")

    it "accepts every non-empty name" $
      property $ \kind ->
        case mkAccount (AccountId 1) "Checking Account" kind "" of
          Right acc -> acc.name == "Checking Account" && acc.kind == kind
          Left _    -> False

    it "leaves the IBAN Nothing when given a blank IBAN" $
      case mkAccount (AccountId 1) "Checking" CheckingAccount "" of
        Right acc -> acc.iban `shouldBe` Nothing
        Left _    -> expectationFailure "mkAccount with a valid name should succeed"

    it "normalizes a human-typed IBAN (spaces, lowercase) the same as the bank's compact form" $
      case mkAccount (AccountId 1) "Checking" CheckingAccount "nl91 abna 0417 164300" of
        Right acc -> fmap ibanToText acc.iban `shouldBe` Just "NL91ABNA0417164300"
        Left _    -> expectationFailure "mkAccount with a valid name should succeed"

    it "AUDIT-42: treats a whitespace-only IBAN as blank" $
      fmap (.iban) (mkAccount (AccountId 1) "Checking" CheckingAccount " \t ") `shouldBe` Right Nothing

    it "AUDIT-42: rejects a 35-character IBAN instead of silently dropping it" $
      mkAccount (AccountId 1) "Checking" CheckingAccount ("NL" <> Text.replicate 33 "1") `shouldBe` Left InvalidIban

    it "AUDIT-42: rejects non-blank input that normalizes to nothing" $
      mkAccount (AccountId 1) "Checking" CheckingAccount "--" `shouldBe` Left InvalidIban

  describe "isOnBudget" $
    it "is true for every AccountType except Tracking" $
      property $ \ty -> isOnBudgetType ty == (ty /= Tracking)

  describe "sameBudgetStatus" $
    it "matches isOnBudget on both accounts" $
      property $ \ka kb ->
        case (mkAccount (AccountId 1) "A" ka "", mkAccount (AccountId 2) "B" kb "") of
          (Right a, Right b) -> sameBudgetStatus a b == (isOnBudget a == isOnBudget b)
          _                  -> False

  describe "buildAccountsStrip" $ do
    it "lists active on-budget accounts, then active tracking ones, then only those archived ones still holding a balance" $
      property $ forAllShrink genWorld shrink $ \w ->
        let active = filter (not . isArchived) w.wAccounts
            balanceOf aid = foldMap transactionAmount [tx | tx <- w.wTransactions, tx.accountId == aid]
            expected = filter isOnBudget active ++ filter (not . isOnBudget) active
              ++ [a | a <- w.wAccounts, isArchived a, balanceOf a.id /= zeroCents]
        in map (\item -> item.account.id) (buildAccountsStrip w.wAccounts w.wTransactions) === map (.id) expected

    it "sums each account's own transactions into its balance/clearedBalance/unclearedCount" $
      property $ forAllShrink genWorld shrink $ \w ->
        let items = buildAccountsStrip w.wAccounts w.wTransactions
            txsFor aid = [tx | tx <- w.wTransactions, tx.accountId == aid]
            expectedBalance aid = foldMap transactionAmount (txsFor aid)
            expectedCleared aid = foldMap (\tx -> if tx.status /= Uncleared then transactionAmount tx else zeroCents) (txsFor aid)
            expectedUncleared aid = length (filter (\tx -> tx.status == Uncleared) (txsFor aid))
            checkItem item =
              item.balance == expectedBalance item.account.id
                && item.clearedBalance == expectedCleared item.account.id
                && item.unclearedCount == expectedUncleared item.account.id
        in all checkItem items

  testLaws (semigroupLaws (Proxy @StripAccumulator))
  testLaws (monoidLaws (Proxy @StripAccumulator))
