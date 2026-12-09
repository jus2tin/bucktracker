-- Deliberately asserts `mempty <> a == a` and `a <> mempty == a`
-- literally, as the Monoid identity laws they are (CLAUDE.md "QuickCheck
-- Lawfulness") — not something to "simplify" away. GHC itself doesn't
-- know the HLint-only pragma below (confirmed still live under
-- -Werror on GHC 9.10.3/GHC2024, AUDIT-36), hence suppressing just
-- that one warning rather than the hint HLint would otherwise
-- (wrongly) raise.
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Monoid law, left identity" #-}
{-# HLINT ignore "Monoid law, right identity" #-}
module Domain.AccountSpec (spec) where

import Domain.Account
import Domain.Error (DomainError (..))
import Domain.Gen (World (..), genCents, genWorld)
import Domain.Transaction (transactionAmount)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

genStripAccumulator :: Gen StripAccumulator
genStripAccumulator = StripAccumulator <$> genCents <*> genCents <*> (getNonNegative <$> arbitrary)

spec :: Spec
spec = do
  describe "mkAccount" $ do
    it "rejects an empty (or whitespace-only) name" $
      mkAccount (AccountId 1) "   " Checking "" `shouldBe` Left (EmptyName "account")

    it "accepts every non-empty name" $
      property $ \ty ->
        case mkAccount (AccountId 1) "Checking Account" ty "" of
          Right acc -> acc.name == "Checking Account" && acc.accountType == ty
          Left _    -> False

    it "leaves the IBAN Nothing when given a blank IBAN" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc -> acc.iban `shouldBe` Nothing
        Left _    -> expectationFailure "mkAccount with a valid name should succeed"

    it "normalizes a human-typed IBAN (spaces, lowercase) the same as the bank's compact form" $
      case mkAccount (AccountId 1) "Checking" Checking "nl91 abna 0417 164300" of
        Right acc -> fmap ibanToText acc.iban `shouldBe` Just "NL91ABNA0417164300"
        Left _    -> expectationFailure "mkAccount with a valid name should succeed"

  describe "isOnBudget" $
    it "is true for every AccountType except Tracking" $
      property $ \ty -> isOnBudgetType ty == (ty /= Tracking)

  describe "sameBudgetStatus" $
    it "matches isOnBudget on both accounts" $
      property $ \ta tb ->
        case (mkAccount (AccountId 1) "A" ta "", mkAccount (AccountId 2) "B" tb "") of
          (Right a, Right b) -> sameBudgetStatus a b == (isOnBudget a == isOnBudget b)
          _                  -> False

  describe "buildAccountsStrip" $ do
    it "returns exactly one item per account, in the same order 'genWorld' built them in \
       \(every on-budget account already precedes every tracking account there)" $
      property $ forAll genWorld $ \w ->
        map (\item -> item.account.id) (buildAccountsStrip w.wAccounts w.wTransactions) === map (.id) w.wAccounts

    it "sums each account's own transactions into its balance/clearedBalance/unclearedCount" $
      property $ forAll genWorld $ \w ->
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

  describe "Semigroup/Monoid StripAccumulator" $ do
    it "<> is associative" $
      property $ forAll genStripAccumulator $ \a -> forAll genStripAccumulator $ \b -> forAll genStripAccumulator $ \c ->
        (a <> b) <> c == a <> (b <> c)

    it "mempty is the left identity" $
      property $ forAll genStripAccumulator $ \a -> mempty <> a == a

    it "mempty is the right identity" $
      property $ forAll genStripAccumulator $ \a -> a <> mempty == a
