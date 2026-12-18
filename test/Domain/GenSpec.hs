-- | Properties of the shared generators themselves ("Domain.Gen",
-- AUDIT-43): every ledger-wide invariant elsewhere in this suite is
-- only as strong as the worlds it's checked against, so a generator
-- that quietly stopped producing credit cards or archived entities
-- would leave all of them green and meaningless. 'checkCoverage' turns
-- that into a failing test. The same goes for shrinking: a shrinker
-- that breaks a world's own consistency would report nonsense
-- counterexamples for perfectly fine code.
module Domain.GenSpec (spec) where

import Data.Either (rights)
import Data.List (nub, sort)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, maybeToList)
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Budget (Assignment (..))
import Domain.Calendar (Months (..))
import Domain.Category (Category, isArchivedCategory)
import Domain.Gen
import Domain.Percentage (BasisPoints, mkRawBasisPoints)
import Domain.Settings (CategoryRolloverPolicy (..), OverspendPolicy (..), SurplusPolicy (..))
import Domain.Transaction (Categorization (Categorized), Transaction, TransactionLine (..), pattern TransferLeg)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | One view over both world types, so every check below runs against
-- each of them.
data Ledger = Ledger
  { accounts     :: [Account]
  , categories   :: [Category]
  , months       :: [YearMonth]
  , assignments  :: [Assignment]
  , transactions :: [Transaction]
  }

fromWorld :: World -> Ledger
fromWorld w = Ledger w.wAccounts w.wCategories [w.wMonth] w.wAssignments w.wTransactions

fromMultiMonth :: MultiMonthWorld -> Ledger
fromMultiMonth w = Ledger w.mmwAccounts w.mmwCategories w.mmwMonths w.mmwAssignments w.mmwTransactions

spec :: Spec
spec = do
  describe "genWorld" (worldSpec genWorld fromWorld)
  describe "genMultiMonthWorld" (worldSpec genMultiMonthWorld fromMultiMonth)

  describe "shrink (always strictly simpler, so shrinking terminates)" $ do
    it "Cents moves towards zero" $
      property $ \c -> all (\c' -> magnitude c' < magnitude c || magnitude c' == magnitude c && c' > c) (shrink c)
    it "PositiveCents stays positive and strictly decreases" $
      property $ \p -> all (< p) (shrink (p :: PositiveCents))
    it "YearMonth strictly decreases" $
      property $ \ym -> all (< ym) (shrink (ym :: YearMonth))
    it "Months never yields itself" $
      property $ \m -> m `notElem` shrink (m :: Months)
    it "BasisPoints never yields itself" $
      property $ \b -> b `notElem` shrink (b :: BasisPoints)
    it "SurplusPolicy strictly decreases" $
      property $ \p -> all (< p) (shrink (p :: SurplusPolicy))
    it "CategoryRolloverPolicy never yields itself" $
      property $ \p -> p `notElem` shrink (p :: CategoryRolloverPolicy)

    it "each of them actually has something simpler to offer" $ do
      shrink (cents 500) `shouldNotBe` []
      map (not . null . shrink) (maybeToList (mkPositiveCents (cents 500))) `shouldBe` [True]
      map (not . null . shrink) (rights [mkYearMonth 2026 11]) `shouldBe` [True]
      shrink (Months 12) `shouldNotBe` []
      shrink (mkRawBasisPoints 250) `shouldNotBe` []
      shrink SweepToRta `shouldBe` [KeepInCategory]
      shrink (CategoryRolloverPolicy CarryCategoryDebt KeepInCategory) `shouldNotBe` []
  where
    magnitude c = abs (toInteger (centsValue c))

worldSpec :: (Show w, Arbitrary w) => Gen w -> (w -> Ledger) -> Spec
worldSpec gen toLedger = do
  it "regularly covers cards with purchases and payoffs, archived entities and mixed rollover overrides" $
    checkCoverage $
      forAll gen $ \w ->
        let l = toLedger w
            cardPayments = Map.fromList [(a.id, pid) | a <- l.accounts, not (isArchived a), Just pid <- [a.paymentCategoryId]]
            onCard tx = Map.member tx.accountId cardPayments
            isPurchase tx = case tx.categorization of
              Categorized ls -> any ((< zeroCents) . (.amount)) (toList ls)
              _ -> False
            isPayoff tx = case tx.categorization of
              TransferLeg _ _ amt -> amt > zeroCents
              _ -> False
            overrides = [(c.overspendOverride, c.surplusOverride) | c <- l.categories]
         in cover 50 (not (Map.null cardPayments)) "active credit card"
              . cover 30 (any (\tx -> onCard tx && isPurchase tx) l.transactions) "card purchase"
              . cover 20 (any (\tx -> onCard tx && isPayoff tx) l.transactions) "card payoff"
              . cover 25 (any isArchived l.accounts) "archived account"
              . cover 25 (any isArchivedCategory l.categories) "archived category"
              . cover 30 (length (nub overrides) > 1 && any (isJust . fst) overrides && any (isJust . snd) overrides) "mixed rollover overrides"
              $ True

  it "numbers its transfers 1, 2, 3, ..., exactly two legs each" $
    forAll gen $ \w ->
      let tids = [tid | tx <- (toLedger w).transactions, TransferLeg tid _ _ <- [tx.categorization]]
          n = length tids `div` 2
       in sort tids === concat [[testId i, testId i] | i <- [1 .. n]]

  it "is internally consistent" $
    forAll gen (inconsistencies . toLedger)

  it "stays internally consistent, and changes, under every shrink" $
    forAll gen $ \w ->
      conjoin [inconsistencies (toLedger w') .&&. (show w' =/= show w) | w' <- take 40 (shrink w)]

-- | Holds when nothing in the ledger points at anything that isn't
-- also in it, and every transfer still has both its legs.
inconsistencies :: Ledger -> Property
inconsistencies l =
  conjoin
    [ counterexample "no account" (not (null l.accounts))
    , counterexample "no category" (not (null l.categories))
    , counterexample "no month" (not (null l.months))
    , counterexample "unknown account" (all (all (`elem` accountIds) . accountsOf) l.transactions)
    , counterexample "unknown category" (all (`elem` categoryIds) (concatMap categoriesOf l.transactions ++ map (.categoryId) l.assignments ++ paymentIds))
    , counterexample "activity outside the world's months" (all (`elem` l.months) (map (dayToYearMonth . (.date)) l.transactions ++ map (.month) l.assignments))
    , counterexample "duplicate transaction id" (nub txIds === txIds)
    , counterexample "a transfer without exactly two balanced legs" (all (\legs -> length legs == 2 && mconcat legs == zeroCents) (Map.elems transfers))
    , counterexample "categorized line on a tracking account" (all onBudgetOnly l.transactions)
    ]
  where
    accountIds = map (.id) l.accounts
    categoryIds = map (.id) l.categories
    paymentIds = [pid | a <- l.accounts, Just pid <- [a.paymentCategoryId]]
    txIds = map (.id) l.transactions
    onBudgetIds = [a.id | a <- l.accounts, isOnBudget a]
    transfers = Map.fromListWith (++) [(tid, [amt]) | tx <- l.transactions, TransferLeg tid _ amt <- [tx.categorization]]
    accountsOf tx = tx.accountId : [other | TransferLeg _ other _ <- [tx.categorization]]
    categoriesOf tx = [line.categoryId | Categorized ls <- [tx.categorization], line <- toList ls]
    onBudgetOnly tx = case tx.categorization of
      Categorized _ -> tx.accountId `elem` onBudgetIds
      _ -> True
