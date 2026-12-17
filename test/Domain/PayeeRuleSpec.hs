-- | Pure matching-engine coverage for Track G Step G-2
-- (docs/phases/track-g-daily-driver-polish-spec.md §3.2, §6.1.2): rule
-- matching precedence, the archived-rule\/archived-target skip, and
-- QuickCheck law coverage for 'PayeeMatchMode's hand-written
-- 'Db.Field.TextEnum' mapping (CLAUDE.md "QuickCheck Lawfulness").
module Domain.PayeeRuleSpec (spec) where

import Data.Int (Int64)
import Data.List (permutations)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (UTCTime))
import Data.Time.Calendar (fromGregorian)
import Domain.Gen (testId)
import Domain.Id (IdSet, emptyIdSet, fromListIdSet, memberIdSet)
import Domain.Internal.Reconstruct (PayeeRuleFields (..), unsafeReconstructPayeeRule)
import Domain.Import.Rules
import Domain.Types (AccountId, CategoryId)
import Test.Hspec
import Test.QuickCheck

-- | An arbitrary, fixed "archived at" timestamp — its exact value never
-- matters to any test here, only whether the field is 'Just' or
-- 'Nothing'.
someTime :: UTCTime
someTime = UTCTime (fromGregorian 2026 1 1) 0

-- | Builds an already-valid rule directly (bypassing 'mkPayeeRule's own
-- pattern validation, which these tests don't care about) — the same
-- convention 'Db.Recurring'\'s own row-assembly code uses to rebuild an
-- already-valid value via 'unsafeReconstructRecurringRule'.
mkRule :: Int64 -> Text -> PayeeMatchMode -> PayeeRuleAction -> Int -> Maybe UTCTime -> PayeeRule
mkRule rid rulePattern matchMode action priority archivedAt =
  unsafeReconstructPayeeRule
    PayeeRuleFields
      { id = testId (fromIntegral rid)
      , rulePattern = rulePattern
      , matchMode = matchMode
      , action = action
      , priority = priority
      , archivedAt = archivedAt
      }

cat :: Int -> CategoryId
cat = testId

acct :: Int -> AccountId
acct = testId

activeCats :: [Int] -> IdSet CategoryId
activeCats = fromListIdSet . map cat

activeAccts :: [Int] -> IdSet AccountId
activeAccts = fromListIdSet . map acct

spec :: Spec
spec = do
  describe "matchesPayee" $ do
    it "MatchContains is a case-insensitive substring match" $ do
      matchesPayee MatchContains "ALDI" "Aldi Markt 12" `shouldBe` True
      matchesPayee MatchContains "ALDI" "Lidl" `shouldBe` False

    it "MatchExact requires the whole (case-insensitive) payee to match" $ do
      matchesPayee MatchExact "Netflix" "Netflix" `shouldBe` True
      matchesPayee MatchExact "Netflix" "Netflix.com" `shouldBe` False

    it "MatchPrefix matches only a leading (case-insensitive) substring" $ do
      matchesPayee MatchPrefix "Albert Heijn" "Albert Heijn 1234" `shouldBe` True
      matchesPayee MatchPrefix "Albert Heijn" "Some Albert Heijn Store" `shouldBe` False

  describe "findMatchingRule - precedence (spec sec3.2: priority ASC, specificity DESC, id ASC)" $ do
    it "prefers MatchExact over MatchPrefix over MatchContains at equal priority" $ do
      let rs =
            [ mkRule 1 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing
            , mkRule 2 "netflix" MatchPrefix (ActionCategory (cat 2)) 100 Nothing
            , mkRule 3 "netflix" MatchExact (ActionCategory (cat 3)) 100 Nothing
            ]
      fmap (.id) (findMatchingRule (activeCats [1, 2, 3]) emptyIdSet "Netflix" rs) `shouldBe` Just (testId 3)

    it "a lower priority number wins over a more specific match mode" $ do
      let rs =
            [ mkRule 1 "netflix" MatchExact (ActionCategory (cat 1)) 200 Nothing
            , mkRule 2 "netflix" MatchContains (ActionCategory (cat 2)) 50 Nothing
            ]
      fmap (.id) (findMatchingRule (activeCats [1, 2]) emptyIdSet "Netflix" rs) `shouldBe` Just (testId 2)

    it "the lowest id breaks a full tie (same priority, same specificity)" $ do
      let rs =
            [ mkRule 5 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing
            , mkRule 2 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing
            ]
      fmap (.id) (findMatchingRule (activeCats [1]) emptyIdSet "Netflix" rs) `shouldBe` Just (testId 2)

    it "returns Nothing when no active rule's pattern matches" $
      findMatchingRule (activeCats [1]) emptyIdSet "Albert Heijn" [mkRule 1 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing]
        `shouldBe` Nothing

  describe "findMatchingRule - archived-rule and archived-target skip" $ do
    it "never selects an archived rule, even as the only otherwise-matching one" $ do
      let rs = [mkRule 1 "netflix" MatchContains (ActionCategory (cat 1)) 100 (Just someTime)]
      findMatchingRule (activeCats [1]) emptyIdSet "Netflix" rs `shouldBe` Nothing

    it "never selects a rule whose target category is archived (not in the active set)" $ do
      let rs = [mkRule 1 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing]
      findMatchingRule emptyIdSet emptyIdSet "Netflix" rs `shouldBe` Nothing

    it "never selects a rule whose target account is archived (not in the active set)" $ do
      let rs = [mkRule 1 "savings sweep" MatchContains (ActionTransfer (acct 1)) 100 Nothing]
      findMatchingRule emptyIdSet emptyIdSet "Savings Sweep" rs `shouldBe` Nothing

    it "an ActionInflow rule never needs a target to be active" $ do
      let rs = [mkRule 1 "salary" MatchContains ActionInflow 100 Nothing]
      fmap (.id) (findMatchingRule emptyIdSet emptyIdSet "Salary" rs) `shouldBe` Just (testId 1)

    it "falls through an archived/blocked higher-precedence rule to a lower-precedence active one" $ do
      let rs =
            [ mkRule 1 "netflix" MatchExact (ActionCategory (cat 99)) 100 Nothing -- archived target, id 99 not active
            , mkRule 2 "netflix" MatchContains (ActionCategory (cat 1)) 100 Nothing
            ]
      fmap (.id) (findMatchingRule (activeCats [1]) emptyIdSet "Netflix" rs) `shouldBe` Just (testId 2)

  describe "QuickCheck: findMatchingRule determinism & archived-exclusion invariants" $ do
    it "the result never depends on the input list's order (ids are always distinct, so the ranking is a total order)" $
      property $ \(RuleSetFixture activeC activeA payee rs) ->
        case [findMatchingRule activeC activeA payee perm | perm <- take 20 (permutations rs)] of
          [] -> True -- unreachable: 'permutations' always yields at least the input list itself
          (r : rest) -> all (== r) rest

    it "never returns an archived rule" $
      property $ \(RuleSetFixture activeC activeA payee rs) ->
        case findMatchingRule activeC activeA payee rs of
          Nothing -> True
          Just r -> isNothing r.archivedAt

    it "never returns a rule whose target category/account isn't in the active set" $
      property $ \(RuleSetFixture activeC activeA payee rs) ->
        case findMatchingRule activeC activeA payee rs of
          Nothing -> True
          Just r -> case r.action of
            ActionCategory cid -> memberIdSet cid activeC
            ActionTransfer aid -> memberIdSet aid activeA
            ActionInflow -> True

  describe "PayeeMatchMode TextEnum round-trip (CLAUDE.md QuickCheck Lawfulness)" $ do
    it "payeeMatchModeFromText . payeeMatchModeToText == Just, for every mode" $
      property $ \m -> payeeMatchModeFromText (payeeMatchModeToText m) == Just m

    it "payeeMatchModeFromText rejects unknown text" $
      payeeMatchModeFromText "bogus-mode" `shouldBe` Nothing

  describe "mkPayeeRuleAction (migration 0008's own CHECK, re-validated)" $ do
    it "accepts a category action with a category target and no account target" $
      mkPayeeRuleAction "category" (Just (cat 1)) Nothing `shouldBe` Right (ActionCategory (cat 1))

    it "accepts an inflow action with neither target" $
      mkPayeeRuleAction "inflow" Nothing Nothing `shouldBe` Right ActionInflow

    it "accepts a transfer action with an account target and no category target" $
      mkPayeeRuleAction "transfer" Nothing (Just (acct 1)) `shouldBe` Right (ActionTransfer (acct 1))

    it "rejects a category action with a stray account target" $
      mkPayeeRuleAction "category" (Just (cat 1)) (Just (acct 1)) `shouldSatisfy` isLeftAction

    it "rejects an inflow action carrying any target" $
      mkPayeeRuleAction "inflow" (Just (cat 1)) Nothing `shouldSatisfy` isLeftAction

    it "rejects an unknown action_kind" $
      mkPayeeRuleAction "bogus" Nothing Nothing `shouldSatisfy` isLeftAction

  describe "validatePayeeRulePattern" $ do
    it "rejects a blank (or whitespace-only) pattern" $
      validatePayeeRulePattern "   " `shouldSatisfy` isLeftAction

    it "rejects a pattern over 120 characters" $
      validatePayeeRulePattern (Text.replicate 121 "a") `shouldSatisfy` isLeftAction

    it "accepts a pattern exactly 120 characters long (AUDIT-48)" $
      validatePayeeRulePattern (Text.replicate 120 "a") `shouldBe` Right (Text.replicate 120 "a")

    it "accepts and trims a valid pattern" $
      validatePayeeRulePattern "  Netflix  " `shouldBe` Right "Netflix"

isLeftAction :: Either e a -> Bool
isLeftAction (Left _) = True
isLeftAction (Right _) = False

-- | A small, self-consistent fixture for the two determinism\/exclusion
-- properties above: a payee, a handful of rules targeting a small,
-- fixed id space (\[1..4\]), and the active category\/account sets
-- drawn from that same space — so "archived target" (not in the active
-- set) is actually reachable, not a near-impossible generate-and-reject.
data RuleSetFixture = RuleSetFixture (IdSet CategoryId) (IdSet AccountId) Text [PayeeRule]
  deriving stock (Show)

instance Arbitrary RuleSetFixture where
  arbitrary = do
    activeCatIds <- sublistOf [1 .. 4 :: Int]
    activeAcctIds <- sublistOf [1 .. 4 :: Int]
    payee <- elements ["Netflix", "Albert Heijn", "Salary", "Savings Sweep"]
    n <- choose (0, 6)
    rs <- vectorOf n (genRule payee)
    pure (RuleSetFixture (activeCats activeCatIds) (activeAccts activeAcctIds) payee rs)
    where
      genRule payee = do
        rid <- choose (1, 1000)
        patternChoice <- elements [payee, Text.take 3 payee, "no-match-at-all"]
        mode <- elements [minBound .. maxBound]
        action <-
          oneof
            [ ActionCategory . cat <$> choose (1, 5)
            , pure ActionInflow
            , ActionTransfer . acct <$> choose (1, 5)
            ]
        priority <- choose (1, 300)
        archived <- elements [Nothing, Just someTime]
        pure (mkRule rid patternChoice mode action priority archived)
