-- | Track 7 Step T7-1: 'Domain.Archive''s own property-based coverage —
-- the @ARCH-1@ lossless round trip (export -> JSON -> decode -> verify
-- reproduces identical entities, and therefore identical monthly
-- totals too, since every budget figure is a pure function of the
-- entities themselves) plus the negative cases
-- 'Domain.Archive.validateAndVerifyArchive' and the hand-written codecs
-- must reject.
-- | 'genLedger' is also re-exported for "Db.ArchiveSpec"'s own ARCH-1
-- SQLite round-trip property (AUDIT-41): the exact same
-- strictly-valid-by-construction ledger generator, so a real,
-- migrated SQLite database is exercised against the identical
-- distribution this module's own in-memory ARCH-1 property already
-- covers, rather than a second, possibly-diverging generator.
module Domain.ArchiveSpec (spec, genLedger) where

import Control.Monad (zipWithM)
import qualified Data.Aeson as Aeson
import Data.Either (fromRight, isLeft)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime (..), addDays, fromGregorian)

import Domain.Account (Account, AccountFields (..), AccountKind (CheckingAccount, CreditCardAccount, SavingsAccount, TrackingAccount), isOnBudget, mkAccount, sameBudgetStatus, unsafeReconstructAccount)
import Domain.Archive
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), available, defaultCategoryRolloverPolicy, rolloverMonthsWithDeltas)
import Domain.Category (Category, CategoryGroup, GroupRole (SavingsGoalsGroup, StandardGroup), mkCategory, mkCategoryGroup)
import Domain.Gen
import Domain.Goal (CategoryGoal, GoalKind (..), mkCategoryGoal)
import Domain.Import.Rules (PayeeMatchMode (..), PayeeRule, PayeeRuleAction (..), PayeeRuleFields (..), unsafeReconstructPayeeRule)
import Domain.Percentage (mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence (..)
  , ForecastEvent
  , ForecastEventDraft (..)
  , ForecastEventFields (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , mkForecastEvent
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
-- 'Domain.Gen.genMultiMonthWorld' (already a correct ledger, active
-- credit cards and archived entities included): adds a 'UserSettings',
-- a handful of 'CategoryGoal's, 'RecurringRule's, 'PayeeRule's and
-- 'ForecastScenario's, every one wired to reference only ids that
-- actually exist in this same world.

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

-- | Builds every event through 'mkForecastEvent' itself (AUDIT-41),
-- never 'unsafeReconstructForecastEvent' — so 'genLedger' can never
-- again produce an event 'Domain.Archive.Verify.validateAndVerifyArchive'
-- would reject: a 'PlannedExpense' only ever targets an on-budget
-- account's own category, a 'PlannedTransfer' only ever targets a
-- distinct, same-budget-status counterpart, and @endDate@ (generated
-- as @startDate@ plus a non-negative offset, never independently) is
-- always @>= startDate@.
genForecastEvent :: Int -> ScenarioId -> [Account] -> [CategoryId] -> Gen ForecastEvent
genForecastEvent n scenarioId accounts catIds = do
  acc <- elements accounts
  let onBudgetCats = if isOnBudget acc then catIds else []
      sameStatusCounterparts = [a | a <- accounts, a.id /= acc.id, sameBudgetStatus acc a]
  action <-
    oneof
      ( [pure PlannedInflow]
          ++ [PlannedExpense <$> elements onBudgetCats | not (null onBudgetCats)]
          ++ [PlannedTransfer . (.id) <$> elements sameStatusCounterparts | not (null sameStatusCounterparts)]
      )
  let mCounterpart = case action of
        PlannedTransfer cpId -> find ((== cpId) . (.id)) accounts
        _                    -> Nothing
  amt <- genPositiveCents
  cadence <- elements [ForecastOnce, ForecastMonthly, ForecastQuarterly, ForecastAnnual]
  startDate <- arbitrary
  hasEnd <- arbitrary
  endOffset <- choose (0, 3650)
  let endDate = if hasEnd then Just (addDays endOffset startDate) else Nothing
  expectedDayInt <- choose (1, 28)
  case mkDayOfMonth expectedDayInt of
    Right expectedDay ->
      case mkForecastEvent (ForecastEventId (fromIntegral n)) scenarioId acc mCounterpart
             ForecastEventDraft
               { name = Text.pack ("Event " ++ show n)
               , action = action
               , amount = positiveCentsToCents amt
               , cadence = cadence
               , startDate = startDate
               , endDate = endDate
               , expectedDay = expectedDay
               } of
        Right ev -> pure ev
        Left _   -> genForecastEvent n scenarioId accounts catIds -- unreachable: action/dates/amount are all already valid by construction
    Left _ -> genForecastEvent n scenarioId accounts catIds -- unreachable: expectedDayInt is always in [1,28]

genScenario :: Int -> [Account] -> [CategoryId] -> [RecurringRuleId] -> Gen ForecastScenario
genScenario n accounts catIds ruleIds = do
  isBaseline <- arbitrary
  excludeDiscretionary <- arbitrary
  nEvents <- choose (0, 3)
  events <- mapM (\i -> genForecastEvent (n * 100 + i) (ScenarioId (fromIntegral n)) accounts catIds) [1 .. nEvents]
  overrideRuleIds <- sublistOf ruleIds
  overrides <- traverse (\rid -> (,) rid <$> genOverride) overrideRuleIds
  rateAccIds <- sublistOf (map (.id) accounts)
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
  group <- genGroup 1
  let accounts = mmw.mmwAccounts
      categories = mmw.mmwCategories
      catIds = map (.id) categories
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
  rawScenarios <- mapM (\i -> genScenario i accounts catIds ruleIds) [1 .. nScenarios]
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
      , categoryGroups = [group]
      , categories = categories
      , categoryGoals = goals
      , assignments = mmw.mmwAssignments
      , transactions = mmw.mmwTransactions
      , recurringRules = rules
      , payeeRules = payeeRules
      , forecastScenarios = scenarios
      }

-- * Fixed fixtures for the negative cases

fixedGroup :: CategoryGroup
fixedGroup = fromRight fixedGroup (mkCategoryGroup (CategoryGroupId 1) "Group")

fixedAccountA, fixedAccountB :: Account
fixedAccountA = fromRight fixedAccountA (mkAccount (AccountId 1) "Checking" CheckingAccount "")
fixedAccountB = fromRight fixedAccountB (mkAccount (AccountId 2) "Savings" SavingsAccount "")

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

isNonPositiveId :: ArchiveError -> Bool
isNonPositiveId (ArchiveNonPositiveId _ _) = True
isNonPositiveId _                          = False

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

isForecastEventEndBeforeStart :: ArchiveError -> Bool
isForecastEventEndBeforeStart (ArchiveForecastEventEndBeforeStart _) = True
isForecastEventEndBeforeStart _                                      = False

isForecastEventTransferInvalid :: ArchiveError -> Bool
isForecastEventTransferInvalid (ArchiveForecastEventTransferInvalid _ _) = True
isForecastEventTransferInvalid _                                         = False

isForecastEventRequiresOnBudgetAccount :: ArchiveError -> Bool
isForecastEventRequiresOnBudgetAccount (ArchiveForecastEventRequiresOnBudgetAccount _) = True
isForecastEventRequiresOnBudgetAccount _                                               = False

isNonPositiveTransferId :: ArchiveError -> Bool
isNonPositiveTransferId (ArchiveNonPositiveTransferId _) = True
isNonPositiveTransferId _                                = False

isDateOutOfRange :: ArchiveError -> Bool
isDateOutOfRange (ArchiveDateOutOfRange _ _) = True
isDateOutOfRange _                           = False

isDuplicateIban :: ArchiveError -> Bool
isDuplicateIban (ArchiveDuplicateIban _) = True
isDuplicateIban _                        = False

isDuplicateScenarioName :: ArchiveError -> Bool
isDuplicateScenarioName (ArchiveDuplicateScenarioName _) = True
isDuplicateScenarioName _                                = False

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
    checking' = fromRight checking' (mkAccount (AccountId 1) "Checking" CheckingAccount "")
    groceries' = fromRight groceries' (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")
    payment' = fromRight payment' (mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment")
    m1 = fromRight m1 (mkYearMonth 2026 6)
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
    (checkingLeg', cardLeg') = legs'
    legs' =
      fromRight legs' (mkTransferPair (TransferId 1) (TransactionId 2, checking'.id) (TransactionId 3, card'.id) (fromGregorian 2026 7 5) Cleared (cents 3000))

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

-- * AUDIT-41: close all 7 archive verifier/codec holes (§1.2, §4.2)

-- | A minimal, otherwise-valid 'ForecastEvent' on @aid@ — every field
-- but @action@\/@startDate@\/@endDate@ is a fixed, irrelevant filler,
-- so each negative case below only ever varies the one thing it's
-- actually testing. Built via 'unsafeReconstructForecastEvent' (not
-- 'Domain.Projection.mkForecastEvent') precisely because these cases
-- exist to prove 'Domain.Archive.Verify.validateAndVerifyArchive'
-- itself (not the smart constructor) catches a bad event once it's
-- already inside a decoded archive — exactly what
-- "Domain.Archive.Codec"'s own @forecastEventFromJSON@ must now also
-- reject, since it has no 'Domain.Account.Account' list of its own to
-- validate against.
rawForecastEvent :: AccountId -> ForecastAction -> Day -> Maybe Day -> ForecastEvent
rawForecastEvent aid action startDate endDate =
  unsafeReconstructForecastEvent
    ForecastEventFields
      { id = ForecastEventId 1
      , scenarioId = ScenarioId 1
      , name = eventName
      , accountId = aid
      , action = action
      , amount = eventAmount
      , cadence = ForecastMonthly
      , startDate = startDate
      , endDate = endDate
      , expectedDay = firstOfMonth
      }
  where
    eventName = fromRight eventName (mkNonEmptyName "forecast event" "Event")
    eventAmount = fromMaybe eventAmount (mkPositiveCents (cents 1000))
    firstOfMonth = fromRight firstOfMonth (mkDayOfMonth 1)

scenarioWith :: [ForecastEvent] -> ForecastScenario
scenarioWith evs = ForecastScenario (ScenarioId 1) "S" True False evs Map.empty Map.empty Nothing

fixedTrackingAccount :: Account
fixedTrackingAccount = fromRight fixedTrackingAccount (mkAccount (AccountId 3) "Investments" TrackingAccount "")

fixedCategoryA :: Category
fixedCategoryA = fromRight fixedCategoryA (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")

archiveHolesSpec :: Spec
archiveHolesSpec = describe "AUDIT-41: validateAndVerifyArchive closes all 7 verifier/codec holes" $ do
  it "(1) rejects a ForecastEvent whose endDate is before its startDate" $ do
    let ev = rawForecastEvent fixedAccountA.id PlannedInflow (fromGregorian 2026 6 1) (Just (fromGregorian 2026 1 1))
        ledger = emptyLedger {accounts = [fixedAccountA], forecastScenarios = [scenarioWith [ev]]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isForecastEventEndBeforeStart
      Right _   -> expectationFailure "expected an endDate before startDate to be rejected"

  it "(2) rejects a PlannedTransfer ForecastEvent whose counterpart is its own account" $ do
    let ev = rawForecastEvent fixedAccountA.id (PlannedTransfer fixedAccountA.id) (fromGregorian 2026 1 1) Nothing
        ledger = emptyLedger {accounts = [fixedAccountA], forecastScenarios = [scenarioWith [ev]]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isForecastEventTransferInvalid
      Right _   -> expectationFailure "expected a self-transfer forecast event to be rejected"

  it "(3) rejects a PlannedTransfer ForecastEvent between an on-budget and a tracking account" $ do
    let ev = rawForecastEvent fixedAccountA.id (PlannedTransfer fixedTrackingAccount.id) (fromGregorian 2026 1 1) Nothing
        ledger = emptyLedger {accounts = [fixedAccountA, fixedTrackingAccount], forecastScenarios = [scenarioWith [ev]]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isForecastEventTransferInvalid
      Right _   -> expectationFailure "expected a mismatched-budget-status transfer forecast event to be rejected"

  it "(4) rejects a PlannedExpense ForecastEvent on a Tracking account" $ do
    let ev = rawForecastEvent fixedTrackingAccount.id (PlannedExpense fixedCategoryA.id) (fromGregorian 2026 1 1) Nothing
        ledger =
          emptyLedger
            { accounts = [fixedTrackingAccount]
            , categoryGroups = [fixedGroup]
            , categories = [fixedCategoryA]
            , forecastScenarios = [scenarioWith [ev]]
            }
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isForecastEventRequiresOnBudgetAccount
      Right _   -> expectationFailure "expected a PlannedExpense event on a tracking account to be rejected"

  it "(5) rejects an otherwise-valid 2-leg transfer pair sharing TransferId 0" $ do
    let (legA, legB) = legs
        legs =
          fromRight legs (mkTransferPair (TransferId 0) (TransactionId 1, fixedAccountA.id) (TransactionId 2, fixedAccountB.id) (fromGregorian 2026 1 1) Cleared (cents 500))
        ledger = emptyLedger {accounts = [fixedAccountA, fixedAccountB], transactions = [legA, legB]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isNonPositiveTransferId
      Right _   -> expectationFailure "expected TransferId 0 to be rejected"

  it "(5) rejects an account whose own id is non-positive (AUDIT-46 item 4: ArchiveNonPositiveId, not ArchiveUnknownReference)" $ do
    let acc =
          unsafeReconstructAccount
            AccountFields {id = AccountId (-1), name = "Checking", kind = CheckingAccount, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
        ledger = emptyLedger {accounts = [acc]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isNonPositiveId
      Right _   -> expectationFailure "expected a non-positive account id to be rejected"

  it "(6) rejects a transaction dated in year 1899, before the [1900,2200] bound" $ do
    let tx =
          unsafeReconstructTransaction
            TransactionFields
              { id = TransactionId 1
              , accountId = fixedAccountA.id
              , date = fromGregorian 1899 12 31
              , payee = "x"
              , status = Uncleared
              , categorization = Inflow (cents 100)
              , importHash = Nothing
              }
        ledger = emptyLedger {accounts = [fixedAccountA], transactions = [tx]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isDateOutOfRange
      Right _   -> expectationFailure "expected a transaction dated in 1899 to be rejected"

  it "(6) rejects a ForecastEvent startDate in year 2201, after the [1900,2200] bound" $ do
    let ev = rawForecastEvent fixedAccountA.id PlannedInflow (fromGregorian 2201 1 1) Nothing
        ledger = emptyLedger {accounts = [fixedAccountA], forecastScenarios = [scenarioWith [ev]]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isDateOutOfRange
      Right _   -> expectationFailure "expected a forecast event starting in 2201 to be rejected"

  it "(7) rejects two accounts sharing the same normalized IBAN" $ do
    let accA =
          unsafeReconstructAccount
            AccountFields {id = AccountId 1, name = "Checking", kind = CheckingAccount, archivedAt = Nothing, iban = mkIban "NL91ABNA0417164300", lastReconciledAt = Nothing}
        accB =
          unsafeReconstructAccount
            AccountFields {id = AccountId 2, name = "Savings", kind = SavingsAccount, archivedAt = Nothing, iban = mkIban "NL91 ABNA 0417 1643 00", lastReconciledAt = Nothing}
        ledger = emptyLedger {accounts = [accA, accB]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isDuplicateIban
      Right _   -> expectationFailure "expected two accounts sharing the same normalized IBAN to be rejected"

  it "(7) rejects two forecast scenarios sharing the same name" $ do
    let s1 = ForecastScenario (ScenarioId 1) "Same Name" True False [] Map.empty Map.empty Nothing
        s2 = ForecastScenario (ScenarioId 2) "Same Name" False False [] Map.empty Map.empty Nothing
        ledger = emptyLedger {forecastScenarios = [s1, s2]}
    case validateAndVerifyArchive ledger of
      Left errs -> NE.toList errs `shouldSatisfy` any isDuplicateScenarioName
      Right _   -> expectationFailure "expected two forecast scenarios sharing the same name to be rejected"

spec :: Spec
spec = describe "Domain.Archive" $ do
  archiveHolesSpec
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
      let danglingCat = fromRight danglingCat (mkCategory (CategoryId 1) (CategoryGroupId 99) "Cat")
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
          accOther = fromRight accOther (mkAccount (AccountId 3) "Other" CheckingAccount "")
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
      let groceries = fromRight groceries (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")
          month1 = fromRight month1 (mkYearMonth 2026 6)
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

    -- | AUDIT-46: a pre-AUDIT-46 archive never had an @isSavingsGroup@
    -- key at all — 'Domain.Archive.Codec.categoryGroupFromJSON' must
    -- still restore it cleanly, falling back to the same
    -- case-insensitive @"Savings Goals"@ name match a freshly created
    -- group would get from 'Domain.Category.inferGroupRoleFromName'.
    it "defaults a missing isSavingsGroup key via a case-insensitive name match (pre-AUDIT-46 archive)" $ do
      let json =
            "{\"settings\":null,\"accounts\":[],\
            \\"categoryGroups\":[{\"id\":1,\"name\":\"savings GOALS\",\"archivedAt\":null,\"sortOrder\":0}],\
            \\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      case Aeson.eitherDecode json :: Either String LedgerArchiveV1 of
        Left err -> expectationFailure err
        Right ledger -> map (.role) ledger.categoryGroups `shouldBe` [SavingsGoalsGroup]

    -- | An explicit @isSavingsGroup@ key (AUDIT-46) always wins over the
    -- name match, in both directions — the persisted flag, once set, is
    -- independent of the group's current name (DECISIONS.md §18.3).
    it "honors an explicit isSavingsGroup over a non-matching name" $ do
      let json =
            "{\"settings\":null,\"accounts\":[],\
            \\"categoryGroups\":[{\"id\":1,\"name\":\"Travel Fund\",\"archivedAt\":null,\"sortOrder\":0,\"isSavingsGroup\":true}],\
            \\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      case Aeson.eitherDecode json :: Either String LedgerArchiveV1 of
        Left err -> expectationFailure err
        Right ledger -> map (.role) ledger.categoryGroups `shouldBe` [SavingsGoalsGroup]

    it "honors an explicit false isSavingsGroup over a matching name" $ do
      let json =
            "{\"settings\":null,\"accounts\":[],\
            \\"categoryGroups\":[{\"id\":1,\"name\":\"Savings Goals\",\"archivedAt\":null,\"sortOrder\":0,\"isSavingsGroup\":false}],\
            \\"categories\":[],\"categoryGoals\":[],\"assignments\":[],\
            \\"transactions\":[],\"recurringRules\":[],\"payeeRules\":[],\"forecastScenarios\":[]}"
      case Aeson.eitherDecode json :: Either String LedgerArchiveV1 of
        Left err -> expectationFailure err
        Right ledger -> map (.role) ledger.categoryGroups `shouldBe` [StandardGroup]
  where
    isRightArchive = either (const False) (const True)
