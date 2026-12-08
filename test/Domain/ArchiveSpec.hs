-- | Track 7 Step T7-1: 'Domain.Archive''s own property-based coverage —
-- the @ARCH-1@ lossless round trip (export -> JSON -> decode -> verify
-- reproduces identical entities, and therefore identical monthly
-- totals too, since every budget figure is a pure function of the
-- entities themselves) plus the negative cases
-- 'Domain.Archive.validateAndVerifyArchive' and the hand-written codecs
-- must reject.
module Domain.ArchiveSpec (spec) where

import Control.Monad (zipWithM)
import qualified Data.Aeson as Aeson
import Data.Either (isLeft)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)

import Domain.Account (Account, mkAccount, unsafeReconstructAccount)
import Domain.Archive
import Domain.Category (CategoryGroup, mkCategory, mkCategoryGroup)
import Domain.Gen
import Domain.Goal (CategoryGoal, GoalKind (..), mkCategoryGoal)
import Domain.Import.Rules (PayeeMatchMode (..), PayeeRule, PayeeRuleAction (..), unsafeReconstructPayeeRule)
import Domain.Percentage (mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence (..)
  , ForecastEvent
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , unsafeReconstructForecastEvent
  )
import Domain.Recurring (RecurringRule, mkRecurringSchedule, unsafeReconstructRecurringRule)
import Domain.Settings (UserSettings (..))
import Domain.Transaction (Categorization (..), Transaction, unsafeReconstructTransaction)
import Domain.Types
import Domain.Validation (mkNonEmptyName)
import Test.Hspec
import Test.QuickCheck

-- * A complete archive world generator, layered on top of
-- 'Domain.Gen.genMultiMonthWorld' (already a correct, Invariant-1-
-- satisfying ledger): one optional 'CreditCard' account with its own
-- dedicated, deliberately untouched payment category (so the Track 6
-- Step SET-4 generalized conservation law still holds -- a card with
-- zero activity contributes 'zeroCents' on both sides of it), plus a
-- 'UserSettings', a handful of 'CategoryGoal's, 'RecurringRule's,
-- 'PayeeRule's and 'ForecastScenario's, every one wired to reference
-- only ids that actually exist in this same world.

genUserSettings :: Gen UserSettings
genUserSettings =
  UserSettings
    <$> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary
    <*> arbitrary

genGroup :: Int -> Gen CategoryGroup
genGroup n = case mkCategoryGroup (CategoryGroupId (fromIntegral n)) (Text.pack ("Group " ++ show n)) of
  Right g -> pure g
  Left _  -> genGroup n -- unreachable: the name is never empty

genGoalFor :: CategoryId -> Gen (CategoryId, CategoryGoal)
genGoalFor cid = do
  kind <- elements [MonthlyFunding, TargetBalance, TargetByMonth]
  targetCents <- choose (1, 100000000)
  (mYear, mMonth) <- case kind of
    TargetByMonth -> ((,) . Just <$> choose (2000, 2100)) <*> (Just <$> choose (1, 12))
    _             -> pure (Nothing, Nothing)
  case mkCategoryGoal kind (cents targetCents) mYear mMonth of
    Right g -> pure (cid, g)
    Left _  -> genGoalFor cid -- unreachable: every branch above supplies valid input

genRecurringRule :: Int -> CategoryId -> Gen RecurringRule
genRecurringRule n categoryId = do
  amt <- genPositiveCents
  expectedDayInt <- choose (1, 28)
  cadence <- elements [CadenceMonthly, CadenceQuarterly, CadenceAnnual]
  mAnchor <- case cadence of
    CadenceMonthly -> pure Nothing
    _              -> Just <$> choose (1, 12)
  isFixed <- arbitrary
  case (mkDayOfMonth expectedDayInt, mkRecurringSchedule cadence mAnchor) of
    (Right expectedDay, Right schedule) ->
      pure
        ( unsafeReconstructRecurringRule
            (RecurringRuleId (fromIntegral n))
            (Text.pack ("Rule " ++ show n))
            (Text.pack ("Payee " ++ show n))
            categoryId
            amt
            schedule
            expectedDay
            isFixed
            Nothing
        )
    _ -> genRecurringRule n categoryId -- unreachable: every branch above supplies valid input

genPayeeRule :: Int -> [CategoryId] -> [AccountId] -> Gen PayeeRule
genPayeeRule n catIds accIds = do
  matchMode <- elements [MatchContains, MatchExact, MatchPrefix]
  priority <- choose (0, 100)
  action <-
    oneof
      ( [ActionCategory <$> elements catIds | not (null catIds)]
          ++ [pure ActionInflow]
          ++ [ActionTransfer <$> elements accIds | not (null accIds)]
      )
  pure
    (unsafeReconstructPayeeRule (PayeeRuleId (fromIntegral n)) (Text.pack ("pattern " ++ show n)) matchMode action priority Nothing)

genForecastEvent :: Int -> ScenarioId -> [AccountId] -> [CategoryId] -> Gen ForecastEvent
genForecastEvent n scenarioId accIds catIds = do
  accountId' <- elements accIds
  action <-
    oneof
      ( [pure PlannedInflow]
          ++ [PlannedExpense <$> elements catIds | not (null catIds)]
          ++ [PlannedTransfer <$> elements accIds | not (null accIds)]
      )
  amt <- genPositiveCents
  cadence <- elements [ForecastOnce, ForecastMonthly, ForecastQuarterly, ForecastAnnual]
  startDate <- arbitrary
  hasEnd <- arbitrary
  endDate <- if hasEnd then Just <$> arbitrary else pure Nothing
  expectedDayInt <- choose (1, 28)
  case (mkDayOfMonth expectedDayInt, mkNonEmptyName "forecast event" (Text.pack ("Event " ++ show n))) of
    (Right expectedDay, Right name) ->
      pure (unsafeReconstructForecastEvent (ForecastEventId (fromIntegral n)) scenarioId name accountId' action amt cadence startDate endDate expectedDay)
    _ -> genForecastEvent n scenarioId accIds catIds -- unreachable: every branch above supplies valid input

genScenario :: Int -> [AccountId] -> [CategoryId] -> [RecurringRuleId] -> Gen ForecastScenario
genScenario n accIds catIds ruleIds = do
  isBaseline <- arbitrary
  excludeDiscretionary <- arbitrary
  nEvents <- choose (0, 3)
  events <- mapM (\i -> genForecastEvent (n * 100 + i) (ScenarioId (fromIntegral n)) accIds catIds) [1 .. nEvents]
  overrideRuleIds <- sublistOf ruleIds
  overrides <- traverse (\rid -> (,) rid <$> genOverride) overrideRuleIds
  rateAccIds <- sublistOf accIds
  rates <- traverse (\aid -> (,) aid <$> genRate) rateAccIds
  pure
    ForecastScenario
      { id = ScenarioId (fromIntegral n)
      , name = Text.pack ("Scenario " ++ show n)
      , isBaseline = isBaseline
      , excludeDiscretionary = excludeDiscretionary
      , events = events
      , ruleOverrides = Map.fromList overrides
      , accountRates = Map.fromList rates
      }
  where
    genOverride = oneof [pure PauseRule, OverrideAmount <$> genPositiveCents]
    genRate = mkRawBasisPoints <$> choose (-5000, 5000)

genLedger :: Gen LedgerArchiveV1
genLedger = do
  mmw <- genMultiMonthWorld
  settings <- genUserSettings
  baseGroup <- genGroup 1
  includeCard <- arbitrary
  let baseAccounts = mmwAccounts mmw
      baseCategories = mmwCategories mmw
      nextAccId = length baseAccounts + 1
      nextCatId = length baseCategories + 1

  (accounts, groups, categories) <-
    if includeCard
      then do
        cardCat <- genCategory nextCatId (CategoryGroupId 2)
        cardGroup <- genGroup 2
        let cardAcc =
              unsafeReconstructAccount
                (AccountId (fromIntegral nextAccId))
                (Text.pack ("Card " ++ show nextAccId))
                CreditCard
                Nothing
                Nothing
                Nothing
                (Just cardCat.id)
        pure (baseAccounts ++ [cardAcc], [baseGroup, cardGroup], baseCategories ++ [cardCat])
      else pure (baseAccounts, [baseGroup], baseCategories)

  let catIds = map (.id) categories
      accIds = map (.id) accounts

  goalCatIds <- sublistOf catIds
  goals <- traverse genGoalFor goalCatIds

  nRules <- choose (0, 2)
  ruleCatIds <- vectorOf nRules (elements catIds)
  rules <- zipWithM genRecurringRule [1 ..] ruleCatIds

  nPayeeRules <- choose (0, 2)
  payeeRules <- mapM (\i -> genPayeeRule i catIds accIds) [1 .. nPayeeRules]

  nScenarios <- choose (0, 2)
  let ruleIds = map (.id) rules
  scenarios <- mapM (\i -> genScenario i accIds catIds ruleIds) [1 .. nScenarios]

  pure
    LedgerArchiveV1
      { settings = Just settings
      , accounts = accounts
      , categoryGroups = groups
      , categories = categories
      , categoryGoals = goals
      , assignments = mmwAssignments mmw
      , transactions = renumberTransfers (mmwTransactions mmw)
      , recurringRules = rules
      , payeeRules = payeeRules
      , forecastScenarios = scenarios
      }

-- | 'Domain.Gen.genTransferTxs' always tags every leg it builds with
-- the same literal @'TransferId' 0@ (fine for 'Domain.Budget''s own
-- tests, which never look at the id itself) — but
-- 'Domain.Archive.validateAndVerifyArchive' requires every
-- 'TransferId' to have exactly 2 legs globally, so every transfer pair
-- in a 'Domain.Gen.MultiMonthWorld' needs its own fresh, distinct one.
-- Transfer legs always arrive adjacent, two at a time, in the order
-- 'Domain.Gen.genMultiMonthWorld' built them, so a left-to-right walk
-- pairing up consecutive 'TransferLeg' transactions is enough.
renumberTransfers :: [Transaction] -> [Transaction]
renumberTransfers = go (1 :: Int)
  where
    go _ [] = []
    go n (tx : rest)
      | isTransferLeg tx =
          case rest of
            (tx2 : rest2) -> retagTransferId n tx : retagTransferId n tx2 : go (n + 1) rest2
            []             -> [tx] -- unreachable: every transfer has exactly 2 legs
      | otherwise = tx : go n rest

    isTransferLeg tx = case tx.categorization of
      TransferLeg {} -> True
      _              -> False

    retagTransferId n tx = case tx.categorization of
      TransferLeg _ otherAcc amt ->
        unsafeReconstructTransaction tx.id tx.accountId tx.date tx.payee tx.status (TransferLeg (TransferId (fromIntegral n)) otherAcc amt) tx.importHash
      _ -> tx

-- * Fixed fixtures for the negative cases

unsafeFromRight :: Show e => Either e a -> a
unsafeFromRight = either (error . show) id

fixedGroup :: CategoryGroup
fixedGroup = unsafeFromRight (mkCategoryGroup (CategoryGroupId 1) "Group")

fixedAccountA, fixedAccountB :: Account
fixedAccountA = unsafeFromRight (mkAccount (AccountId 1) "Checking" Checking "")
fixedAccountB = unsafeFromRight (mkAccount (AccountId 2) "Savings" Savings "")

emptyLedger :: LedgerArchiveV1
emptyLedger =
  LedgerArchiveV1
    { settings = Nothing
    , accounts = []
    , categoryGroups = []
    , categories = []
    , categoryGoals = []
    , assignments = []
    , transactions = []
    , recurringRules = []
    , payeeRules = []
    , forecastScenarios = []
    }

isUnknownReference :: ArchiveError -> Bool
isUnknownReference (ArchiveUnknownReference _ _) = True
isUnknownReference _                             = False

isInvalidTransfer :: ArchiveError -> Bool
isInvalidTransfer (ArchiveInvalidTransfer _ _) = True
isInvalidTransfer _                            = False

spec :: Spec
spec = describe "Domain.Archive" $ do
  describe "ARCH-1 round trip" $
    it "export -> JSON -> decode -> verify reproduces an identical ledger (and therefore identical monthly totals)" $
      forAll genLedger $ \ledger ->
        case validateAndVerifyArchive ledger of
          Left errs -> counterexample ("initial validation failed: " ++ show errs) False
          Right verified ->
            let encoded = Aeson.encode (verifiedLedger verified)
             in case Aeson.eitherDecode encoded of
                  Left err -> counterexample ("decode failed: " ++ err) False
                  Right decoded ->
                    case validateAndVerifyArchive decoded of
                      Left errs2 -> counterexample ("re-validation failed: " ++ show errs2) False
                      Right _    -> property (decoded == ledger)

  describe "validateAndVerifyArchive" $ do
    it "accepts an entirely empty ledger" $
      validateAndVerifyArchive emptyLedger `shouldSatisfy` isRightArchive

    it "rejects a category whose groupId does not resolve inside the archive" $ do
      let danglingCat = unsafeFromRight (mkCategory (CategoryId 1) (CategoryGroupId 99) "Cat")
          ledger = emptyLedger {categoryGroups = [fixedGroup], categories = [danglingCat]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isUnknownReference
        Right _   -> expectationFailure "expected a dangling foreign key to be rejected"

    it "rejects a transfer leg without its matching counterpart" $ do
      let loneLeg =
            unsafeReconstructTransaction
              (TransactionId 1)
              (AccountId 1)
              (fromGregorian 2026 1 1)
              "Transfer"
              Uncleared
              (TransferLeg (TransferId 1) (AccountId 2) (cents 100))
              Nothing
          ledger = emptyLedger {accounts = [fixedAccountA, fixedAccountB], transactions = [loneLeg]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isInvalidTransfer
        Right _   -> expectationFailure "expected a lone transfer leg to be rejected"

  describe "verifyPayloadSha256" $
    it "detects a tampered payload hash" $ do
      let env = buildArchiveEnvelope (UTCTime (fromGregorian 2026 1 1) 0) emptyLedger
          tampered = env {payloadSha256 = Text.reverse env.payloadSha256 <> "0"}
      verifyPayloadSha256 env `shouldBe` True
      verifyPayloadSha256 tampered `shouldBe` False

  describe "FromJSON LedgerArchiveV1" $
    it "rejects an archive whose account JSON has an empty name (a smart-constructor bypass attempt)" $ do
      let badJson =
            "{\"settings\":null,\
            \\"accounts\":[{\"id\":1,\"name\":\"\",\"accountType\":\"checking\",\"archivedAt\":null,\
            \\"iban\":null,\"lastReconciledAt\":null,\"paymentCategoryId\":null}],\
            \\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft
  where
    isRightArchive = either (const False) (const True)
