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
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)

import Domain.Account (Account, AccountFields (..), AccountKind (CheckingAccount, CreditCardAccount, SavingsAccount), mkAccount, unsafeReconstructAccount)
import Domain.Archive
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), available, defaultCategoryRolloverPolicy, rolloverMonthsWithDeltas)
import Domain.Category (Category, CategoryGroup, mkCategory, mkCategoryGroup)
import Domain.Gen
import Domain.Goal (CategoryGoal, GoalKind (..), mkCategoryGoal)
import Domain.Import.Rules (PayeeMatchMode (..), PayeeRule, PayeeRuleAction (..), PayeeRuleFields (..), unsafeReconstructPayeeRule)
import Domain.Percentage (mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence (..)
  , ForecastEvent
  , ForecastEventFields (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , unsafeReconstructForecastEvent
  )
import Domain.Recurring (RecurringRule, RecurringRuleFields (..), mkRecurringSchedule, unsafeReconstructRecurringRule)
import Domain.Settings (UserSettings (..))
import Domain.Transaction
  ( Categorization (..)
  , Transaction
  , TransactionFields (..)
  , TransactionLine (..)
  , mkSpendingTransaction
  , mkTransferPair
  , unsafeReconstructTransaction
  )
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
            RecurringRuleFields
              { id = RecurringRuleId (fromIntegral n)
              , name = Text.pack ("Rule " ++ show n)
              , payeeMatch = Text.pack ("Payee " ++ show n)
              , categoryId = categoryId
              , amount = amt
              , schedule = schedule
              , expectedDay = expectedDay
              , isFixedObligation = isFixed
              , archivedAt = Nothing
              }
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
    ( unsafeReconstructPayeeRule
        PayeeRuleFields
          { id = PayeeRuleId (fromIntegral n)
          , rulePattern = Text.pack ("pattern " ++ show n)
          , matchMode = matchMode
          , action = action
          , priority = priority
          , archivedAt = Nothing
          }
    )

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
      pure
        ( unsafeReconstructForecastEvent
            ForecastEventFields
              { id = ForecastEventId (fromIntegral n)
              , scenarioId = scenarioId
              , name = name
              , accountId = accountId'
              , action = action
              , amount = amt
              , cadence = cadence
              , startDate = startDate
              , endDate = endDate
              , expectedDay = expectedDay
              }
        )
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
      , archivedAt = Nothing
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
  let baseAccounts = mmw.mmwAccounts
      baseCategories = mmw.mmwCategories
      nextAccId = length baseAccounts + 1
      nextCatId = length baseCategories + 1

  (accounts, groups, categories) <-
    if includeCard
      then do
        cardCat <- genCategory nextCatId (CategoryGroupId 2)
        cardGroup <- genGroup 2
        let cardAcc =
              unsafeReconstructAccount
                AccountFields
                  { id = AccountId (fromIntegral nextAccId)
                  , name = Text.pack ("Card " ++ show nextAccId)
                  , kind = CreditCardAccount cardCat.id
                  , archivedAt = Nothing
                  , iban = Nothing
                  , lastReconciledAt = Nothing
                  }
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
  rawScenarios <- mapM (\i -> genScenario i accIds catIds ruleIds) [1 .. nScenarios]
  -- At most one scenario may be the baseline (T71-03): clear every
  -- generated 'isBaseline' past the first, rather than rejecting the
  -- whole ledger and biasing the generator's distribution.
  let scenarios = case break (.isBaseline) rawScenarios of
        (keptAsIs, s : rest) -> keptAsIs ++ [s] ++ map (\sc -> sc {isBaseline = False}) rest
        (keptAsIs, [])       -> keptAsIs

  pure
    LedgerArchiveV1
      { settings = Just settings
      , accounts = accounts
      , categoryGroups = groups
      , categories = categories
      , categoryGoals = goals
      , assignments = mmw.mmwAssignments
      , transactions = renumberTransfers mmw.mmwTransactions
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
        unsafeReconstructTransaction
          TransactionFields
            { id = tx.id
            , accountId = tx.accountId
            , date = tx.date
            , payee = tx.payee
            , status = tx.status
            , categorization = TransferLeg (TransferId (fromIntegral n)) otherAcc amt
            , importHash = tx.importHash
            }
      _ -> tx

-- * Fixed fixtures for the negative cases

unsafeFromRight :: Show e => Either e a -> a
unsafeFromRight = either (error . show) id

fixedGroup :: CategoryGroup
fixedGroup = unsafeFromRight (mkCategoryGroup (CategoryGroupId 1) "Group")

fixedAccountA, fixedAccountB :: Account
fixedAccountA = unsafeFromRight (mkAccount (AccountId 1) "Checking" CheckingAccount "")
fixedAccountB = unsafeFromRight (mkAccount (AccountId 2) "Savings" SavingsAccount "")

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

isDuplicateAssignment :: ArchiveError -> Bool
isDuplicateAssignment (ArchiveDuplicateAssignment _ _) = True
isDuplicateAssignment _                                = False

isDuplicateImportHash :: ArchiveError -> Bool
isDuplicateImportHash (ArchiveDuplicateImportHash _ _) = True
isDuplicateImportHash _                                = False

isMultipleBaseline :: ArchiveError -> Bool
isMultipleBaseline ArchiveMultipleBaselineScenarios = True
isMultipleBaseline _                                = False

-- | A fixed Step SET-4 §5.1 world with one CreditCard account, a
-- dedicated spending category, its own payment category, a manual
-- 'Assignment' made *directly* onto that payment category (the T71-02
-- failure mode: @available(paymentCategory)@ wrongly absorbs this into
-- "Domain.Archive.checkConservation"'s old formula), a card purchase,
-- and a later payoff transfer.
data CardManualAssignmentWorld = CardManualAssignmentWorld
  { checking   :: Account
  , card       :: Account
  , groceries  :: Category
  , payment    :: Category
  , month1     :: YearMonth
  , month2     :: YearMonth
  , assigns    :: [Assignment]
  , purchaseTx :: Transaction
  , checkingLeg :: Transaction
  , cardLeg :: Transaction
  }

cardManualAssignmentWorld :: CardManualAssignmentWorld
cardManualAssignmentWorld =
  CardManualAssignmentWorld checking' card' groceries' payment' m1 m2 assigns' purchaseTx' checkingLeg' cardLeg'
  where
    checking' = unsafeFromRight (mkAccount (AccountId 1) "Checking" CheckingAccount "")
    groceries' = unsafeFromRight (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")
    payment' = unsafeFromRight (mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment")
    m1 = unsafeFromRight (mkYearMonth 2026 6)
    m2 = nextYearMonth m1
    card' =
      unsafeReconstructAccount
        AccountFields
          { id = AccountId 2
          , name = "ICS Visa"
          , kind = CreditCardAccount payment'.id
          , archivedAt = Nothing
          , iban = Nothing
          , lastReconciledAt = Nothing
          }
    purchaseLine = TransactionLine groceries'.id (negateCents (cents 3000)) :| []
    purchaseTx' = mkSpendingTransaction (TransactionId 1) card'.id (fromGregorian 2026 6 15) "Bol.com" Cleared purchaseLine Nothing
    assigns' =
      [ Assignment groceries'.id m1 (cents 10000)
      , Assignment payment'.id m1 (cents 5000) -- the manual assignment directly onto the payment category
      ]
    (checkingLeg', cardLeg') =
      unsafeFromRight (mkTransferPair (TransferId 1) (TransactionId 2, checking'.id) (TransactionId 3, card'.id) (fromGregorian 2026 7 5) Cleared (cents 3000))

cardManualAssignmentLedger :: LedgerArchiveV1
cardManualAssignmentLedger =
  emptyLedger
    { accounts = [w.checking, w.card]
    , categoryGroups = [fixedGroup]
    , categories = [w.groceries, w.payment]
    , assignments = w.assigns
    , transactions = [w.purchaseTx, w.checkingLeg, w.cardLeg]
    }
  where
    w = cardManualAssignmentWorld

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
              TransactionFields
                { id = TransactionId 1
                , accountId = AccountId 1
                , date = fromGregorian 2026 1 1
                , payee = "Transfer"
                , status = Uncleared
                , categorization = TransferLeg (TransferId 1) (AccountId 2) (cents 100)
                , importHash = Nothing
                }
          ledger = emptyLedger {accounts = [fixedAccountA, fixedAccountB], transactions = [loneLeg]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isInvalidTransfer
        Right _   -> expectationFailure "expected a lone transfer leg to be rejected"

    it "accepts a CreditCard purchase with a manual Assignment directly onto the payment category, plus a payoff transfer (T71-02)" $
      validateAndVerifyArchive cardManualAssignmentLedger `shouldSatisfy` isRightArchive

    it "the naive available(paymentCategory) formula diverges from the correct cumulative envelope-delta sum once a manual Assignment lands on the payment category (T71-02 regression guard)" $
      let w = cardManualAssignmentWorld
          budgetsWithDeltas =
            rolloverMonthsWithDeltas
              (const defaultCategoryRolloverPolicy)
              [w.checking, w.card]
              [w.groceries.id, w.payment.id]
              [w.month1, w.month2]
              w.assigns
              [w.purchaseTx, w.checkingLeg, w.cardLeg]
       in case budgetsWithDeltas of
            ((mb1, delta1) : _) ->
              let naivePaymentAvailable = [available cm | cm <- mb1.categoryMonths, cm.categoryId == w.payment.id]
                  correctCumulativeDelta = mconcat (Map.elems delta1)
               in naivePaymentAvailable `shouldNotBe` [correctCumulativeDelta]
            [] -> expectationFailure "expected at least one month of budgets"

    it "rejects a transfer whose two legs each give the wrong counterAccountId (T71-03)" $ do
      let accC = fixedAccountA
          accS = fixedAccountB
          accOther = unsafeFromRight (mkAccount (AccountId 3) "Other" CheckingAccount "")
          legA =
            unsafeReconstructTransaction
              TransactionFields
                { id = TransactionId 1
                , accountId = accC.id
                , date = fromGregorian 2026 1 1
                , payee = "Transfer"
                , status = Uncleared
                , categorization = TransferLeg (TransferId 1) accOther.id (negateCents (cents 100))
                , importHash = Nothing
                }
          legB =
            unsafeReconstructTransaction
              TransactionFields
                { id = TransactionId 2
                , accountId = accS.id
                , date = fromGregorian 2026 1 1
                , payee = "Transfer"
                , status = Uncleared
                , categorization = TransferLeg (TransferId 1) accOther.id (cents 100)
                , importHash = Nothing
                }
          ledger = emptyLedger {accounts = [accC, accS, accOther], transactions = [legA, legB]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isInvalidTransfer
        Right _   -> expectationFailure "expected mismatched counterAccountId to be rejected"

    it "rejects two assignments for the same (categoryId, month) pair (T71-03)" $ do
      let groceries = unsafeFromRight (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")
          month1 = unsafeFromRight (mkYearMonth 2026 6)
          ledger =
            emptyLedger
              { categoryGroups = [fixedGroup]
              , categories = [groceries]
              , assignments = [Assignment groceries.id month1 (cents 1000), Assignment groceries.id month1 (cents 2000)]
              }
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isDuplicateAssignment
        Right _   -> expectationFailure "expected duplicate (categoryId, month) assignments to be rejected"

    it "rejects two transactions on the same account sharing an importHash (T71-03)" $ do
      let txA =
            unsafeReconstructTransaction
              TransactionFields
                { id = TransactionId 1
                , accountId = fixedAccountA.id
                , date = fromGregorian 2026 1 1
                , payee = "x"
                , status = Uncleared
                , categorization = Inflow (cents 100)
                , importHash = Just (ImportHash "h1")
                }
          txB =
            unsafeReconstructTransaction
              TransactionFields
                { id = TransactionId 2
                , accountId = fixedAccountA.id
                , date = fromGregorian 2026 1 2
                , payee = "y"
                , status = Uncleared
                , categorization = Inflow (cents 200)
                , importHash = Just (ImportHash "h1")
                }
          ledger = emptyLedger {accounts = [fixedAccountA], transactions = [txA, txB]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isDuplicateImportHash
        Right _   -> expectationFailure "expected duplicate (accountId, importHash) transactions to be rejected"

    it "rejects more than one baseline forecast scenario (T71-03)" $ do
      let s1 = ForecastScenario (ScenarioId 1) "A" True False [] Map.empty Map.empty Nothing
          s2 = ForecastScenario (ScenarioId 2) "B" True False [] Map.empty Map.empty Nothing
          ledger = emptyLedger {forecastScenarios = [s1, s2]}
      case validateAndVerifyArchive ledger of
        Left errs -> NE.toList errs `shouldSatisfy` any isMultipleBaseline
        Right _   -> expectationFailure "expected more than one baseline scenario to be rejected"

  describe "verifyPayloadSha256" $
    it "detects a tampered payload hash" $ do
      let env = buildArchiveEnvelope (UTCTime (fromGregorian 2026 1 1) 0) emptyLedger
          tampered = env {payloadSha256 = Text.reverse env.payloadSha256 <> "0"}
      verifyPayloadSha256 env `shouldBe` True
      verifyPayloadSha256 tampered `shouldBe` False

  describe "FromJSON LedgerArchiveV1" $ do
    it "rejects an archive whose account JSON has an empty name (a smart-constructor bypass attempt)" $ do
      let badJson =
            "{\"settings\":null,\
            \\"accounts\":[{\"id\":1,\"name\":\"\",\"accountType\":\"checking\",\"archivedAt\":null,\
            \\"iban\":null,\"lastReconciledAt\":null,\"paymentCategoryId\":null}],\
            \\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft

    it "rejects an account JSON with a non-null but structurally invalid iban (a smart-constructor bypass attempt, T71-03)" $ do
      let badJson =
            "{\"settings\":null,\
            \\"accounts\":[{\"id\":1,\"name\":\"Checking\",\"accountType\":\"checking\",\"archivedAt\":null,\
            \\"iban\":\"THIS-IBAN-STRING-IS-FAR-TOO-LONG-TO-EVER-BE-VALID-12345\",\"lastReconciledAt\":null,\"paymentCategoryId\":null}],\
            \\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft

    it "rejects a zero-cent transfer leg (T71-03)" $ do
      let badJson =
            "{\"settings\":null,\"accounts\":[],\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\
            \\"assignments\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[],\
            \\"transactions\":[{\"id\":1,\"accountId\":1,\"date\":\"2026-01-01\",\"payee\":\"x\",\
            \\"status\":\"uncleared\",\"importHash\":null,\"kind\":\"transfer\",\"transferId\":1,\
            \\"counterAccountId\":2,\"amountCents\":0}]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft

    -- | Post-Track 9 AccountKind refactor: a CreditCard account missing
    -- its payment category, or a non-CreditCard account carrying one,
    -- is now unrepresentable as an 'Domain.Account.AccountKind' at all
    -- (rejected by 'Domain.Account.mkAccountKind' itself) — so this
    -- malformed pairing must already fail cleanly right here, at
    -- 'Domain.Archive.Codec.accountFromJSON', rather than reach
    -- "Domain.Archive.Verify"'s own @checkCreditCardCoupling@ (which no
    -- longer even checks for it).
    it "rejects a CreditCard account JSON with no paymentCategoryId (a smart-constructor bypass attempt)" $ do
      let badJson =
            "{\"settings\":null,\
            \\"accounts\":[{\"id\":1,\"name\":\"ICS Visa\",\"accountType\":\"credit_card\",\"archivedAt\":null,\
            \\"iban\":null,\"lastReconciledAt\":null,\"paymentCategoryId\":null}],\
            \\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft

    it "rejects a non-CreditCard account JSON that carries a paymentCategoryId anyway (a smart-constructor bypass attempt)" $ do
      let badJson =
            "{\"settings\":null,\
            \\"accounts\":[{\"id\":1,\"name\":\"Checking\",\"accountType\":\"checking\",\"archivedAt\":null,\
            \\"iban\":null,\"lastReconciledAt\":null,\"paymentCategoryId\":1}],\
            \\"categoryGroups\":[],\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      (Aeson.eitherDecode badJson :: Either String LedgerArchiveV1) `shouldSatisfy` isLeft
  where
    isRightArchive = either (const False) (const True)
