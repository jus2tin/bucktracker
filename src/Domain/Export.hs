{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Track G Step G-4's Ledger Export Center: the CSV formula-injection
-- defense and flattened-row shape 'GET \/export\/ledger.csv' renders,
-- and the plain, 'Generic'-derived JSON DTOs 'GET \/export\/ledger.json'
-- serializes — both pure, 'IO'-free (CLAUDE.md "Architecture"), reading
-- only from a 'Db.Export.ExportSnapshot' "Api.Export" has already
-- loaded on one consistent read-only snapshot. Every DTO here is a
-- brand-new, non-invariant view record of its own (never one of
-- "Domain.*"'s own invariant-bearing types reused directly), so its
-- fields are plain and unprefixed under 'DuplicateRecordFields'\/
-- 'NoFieldSelectors' (CLAUDE.md "Invariant Encapsulation"), and every
-- 'Data.Aeson.ToJSON' instance below is 'Generic'-derived, never
-- hand-written — CLAUDE.md's QuickCheck-lawfulness rule for
-- 'Data.Aeson.ToJSON' only binds a *non-derived* instance.
module Domain.Export
  ( -- * CSV formula-injection defense (§5.2)
    sanitizeCsvCell
  , csvField
  , renderCsvRow
  , renderCsvDocument

    -- * Ledger CSV rows
  , LedgerCsvRow (..)
  , ledgerCsvHeader
  , ledgerRowToFields
  , transactionsToLedgerRows

    -- * Budget CSV rows
  , BudgetCsvRow (..)
  , budgetCsvHeader
  , budgetRowToFields
  , buildBudgetCsvRows

    -- * Ledger JSON export
  , exportVersion
  , AccountDto (..)
  , CategoryGroupDto (..)
  , CategoryDto (..)
  , AssignmentDto (..)
  , TransactionLineDto (..)
  , TransactionDto (..)
  , RecurringRuleDto (..)
  , PayeeRuleDto (..)
  , ForecastScenarioDto (..)
  , LedgerExport (..)
  , buildLedgerExport
  ) where

import Data.Aeson (ToJSON)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import GHC.Generics (Generic)

import Domain.Account (Account)
import Domain.Budget
  ( Assignment (..)
  , CategoryMonth (..)
  , MonthlyBudget (..)
  , available
  , defaultCategoryRolloverPolicy
  , effectivePolicy
  , monthsThrough
  , rolloverMonthsWith
  )
import Domain.Category (Category, CategoryGroup)
import Domain.Id (IdKey, IdMap, idKeyInt, lookupId)
import Domain.Import.Rules (PayeeRule, PayeeRuleAction (..), payeeMatchModeToText)
import Domain.Money (centsToEuroText)
import Domain.Projection (ForecastScenario (..))
import Domain.Recurring (RecurringRule, scheduleAnchorMonth, scheduleCadence)
import Domain.Settings (UserSettings)
import Domain.Transaction (Categorization (..), Transaction, TransactionLine (..), transactionAmount)
import Domain.Types
  ( AccountId
  , CategoryId
  , ImportHash (ImportHash)
  , accountTypeToText
  , cadenceToText
  , dayOfMonthToInt
  , dayToYearMonth
  , ibanToText
  , monthOfYearToInt
  , positiveCentsToCents
  , transactionStatusToText
  , yearMonthToText
  )

-- * CSV formula-injection defense

-- | Prefixes a cell's text with a leading @'@ (single quote) whenever
-- it begins with a character a spreadsheet application (Excel,
-- LibreOffice, Google Sheets on open/import) would interpret as a
-- formula\/macro trigger, or that could smuggle a raw-tab\/raw-CR CSV
-- injection — the exact security invariant named in
-- @docs\/phases\/track-g-daily-driver-polish-spec.md@ §5.2. The leading
-- @'@ itself is not a CSV-special character, so it survives
-- 'csvField''s own quoting untouched and simply renders as a leading
-- apostrophe a spreadsheet treats as "force text", neutralizing the
-- formula without otherwise altering the cell's visible content.
sanitizeCsvCell :: Text -> Text
sanitizeCsvCell cell = case Text.uncons cell of
  Just (c, _) | c `elem` ("=+-@\t\r" :: String) -> "'" <> cell
  _ -> cell

-- | Minimal RFC 4180 field quoting: quotes (doubling every internal
-- @\"@) exactly when the raw text contains the delimiter, a quote, or
-- a line break — never unconditionally, so a plain payee like
-- @"Albert Heijn"@ round-trips byte-for-byte identical to how every
-- other @.csv@ export in the wild renders it.
csvField :: Text -> Text
csvField raw
  | Text.any (`elem` (",\"\r\n" :: String)) raw = "\"" <> Text.replace "\"" "\"\"" raw <> "\""
  | otherwise = raw

renderCsvRow :: [Text] -> Text
renderCsvRow fields = Text.intercalate "," (map csvField fields)

-- | @\\r\\n@ row endings (RFC 4180's own canonical line break), with a
-- trailing one after the last row too — Excel\/LibreOffice both expect
-- that trailing terminator on a well-formed @.csv@.
renderCsvDocument :: [[Text]] -> Text
renderCsvDocument rows = Text.concat [renderCsvRow row <> "\r\n" | row <- rows]

-- * Ledger CSV rows

-- | One flattened, denormalized ledger row (§5.2): a split
-- 'Domain.Transaction.Categorized' transaction's several category
-- lines join into one @category@ cell (@"; "@-separated) rather than
-- fanning out into several CSV rows, so @amount_eur@ always stays this
-- row's one, single transaction total.
data LedgerCsvRow = LedgerCsvRow
  { date       :: Day
  , account    :: Text
  , status     :: Text
  , kind       :: Text
  , category   :: Text
  , payee      :: Text
  , amountEur  :: Text
  , transferId :: Text
  , importHash :: Text
  } deriving stock (Eq, Show)

ledgerCsvHeader :: [Text]
ledgerCsvHeader = ["date", "account", "status", "kind", "category", "payee", "amount_eur", "transfer_id", "import_hash"]

-- | Every cell goes through 'sanitizeCsvCell' except @amount_eur@
-- (§5.2: it's always 'Domain.Money.centsToEuroText''s own fixed
-- @-?[0-9]+\\.[0-9]{2}@ shape, never attacker-controlled free text —
-- sanitizing it would corrupt a legitimate negative amount instead of
-- defending anything) — including @date@, which is likewise never
-- free text, purely for uniformity with "every exported text cell"
-- per the spec's own wording.
ledgerRowToFields :: LedgerCsvRow -> [Text]
ledgerRowToFields row =
  [ sanitizeCsvCell (Text.pack (show row.date))
  , sanitizeCsvCell row.account
  , sanitizeCsvCell row.status
  , sanitizeCsvCell row.kind
  , sanitizeCsvCell row.category
  , sanitizeCsvCell row.payee
  , row.amountEur
  , sanitizeCsvCell row.transferId
  , sanitizeCsvCell row.importHash
  ]

transactionsToLedgerRows :: IdMap AccountId Text -> IdMap CategoryId Text -> [Transaction] -> [LedgerCsvRow]
transactionsToLedgerRows accountNames categoryNames = map (transactionToRow accountNames categoryNames)

transactionToRow :: IdMap AccountId Text -> IdMap CategoryId Text -> Transaction -> LedgerCsvRow
transactionToRow accountNames categoryNames tx =
  LedgerCsvRow
    { date = tx.date
    , account = nameOf accountNames tx.accountId
    , status = transactionStatusToText tx.status
    , kind = kindOf tx.categorization
    , category = categoryOf tx.categorization
    , payee = tx.payee
    , amountEur = centsToEuroText (transactionAmount tx)
    , transferId = transferIdOf tx.categorization
    , importHash = maybe "" (\(ImportHash h) -> h) tx.importHash
    }
  where
    kindOf (Categorized _) = "categorized"
    kindOf (Inflow _) = "inflow"
    kindOf (TransferLeg {}) = "transfer"

    categoryOf (Categorized ls) = Text.intercalate "; " [nameOf categoryNames l.categoryId | l <- toList ls]
    categoryOf _ = ""

    transferIdOf (TransferLeg tid _ _) = Text.pack (show (idKeyInt tid))
    transferIdOf _ = ""

nameOf :: IdKey id => IdMap id Text -> id -> Text
nameOf names anId = fromMaybe "" (lookupId anId names)

-- * Budget CSV rows

-- | One category's figures for one month (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §3.1's @\/export\/budget.csv@): assigned\/activity\/available in
-- euros, read straight off 'Domain.Budget.CategoryMonth' — the exact
-- same rollover fold the @\/budget@ page itself renders from (see
-- 'buildBudgetCsvRows'), so this export can never show a different
-- available balance than the live UI for the same month.
data BudgetCsvRow = BudgetCsvRow
  { month        :: Text
  , groupName    :: Text
  , categoryName :: Text
  , assignedEur  :: Text
  , activityEur  :: Text
  , availableEur :: Text
  } deriving stock (Eq, Show)

budgetCsvHeader :: [Text]
budgetCsvHeader = ["month", "group", "category", "assigned_eur", "activity_eur", "available_eur"]

-- | Every cell goes through 'sanitizeCsvCell' except the three euro
-- amounts — same reasoning as 'ledgerRowToFields': those are always
-- 'Domain.Money.centsToEuroText''s own fixed numeric shape, never
-- attacker-controlled free text.
budgetRowToFields :: BudgetCsvRow -> [Text]
budgetRowToFields row =
  [ sanitizeCsvCell row.month
  , sanitizeCsvCell row.groupName
  , sanitizeCsvCell row.categoryName
  , row.assignedEur
  , row.activityEur
  , row.availableEur
  ]

-- | Every category's figures for every month that has ever seen an
-- assignment or a transaction ('Domain.Budget.monthsThrough', the exact
-- fold the @\/budget@ page's own history view uses), resolving each
-- category's rollover policy through @settings@ exactly like @\/budget@
-- does ('Domain.Budget.effectivePolicy') — never
-- 'Domain.Budget.defaultCategoryRolloverPolicy' unconditionally, which
-- would silently ignore a per-category override. A category whose own
-- id isn't found in @categories@ (unreachable: every 'CategoryMonth'
-- here was built from @categories@' own id list in the first place)
-- is simply skipped rather than fabricating a placeholder group\/name.
buildBudgetCsvRows :: UserSettings -> [Account] -> [CategoryGroup] -> [Category] -> [Assignment] -> [Transaction] -> [BudgetCsvRow]
buildBudgetCsvRows settings accounts groups categories assignments txs
  | null allMonths = []
  | otherwise =
      [ rowFor mb.month cm cat
      | mb <- budgets
      , cm <- mb.categoryMonths
      , Just cat <- [Map.lookup cm.categoryId categoriesById]
      ]
  where
    categoriesById = Map.fromList [(c.id, c) | c <- categories]
    groupNamesById = Map.fromList [(g.id, g.name) | g <- groups]
    policyFor cid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (Map.lookup cid categoriesById)

    categoryIdList = map (.id) categories
    activityMonths = map (.month) assignments ++ map (dayToYearMonth . (.date)) txs
    allMonths = case activityMonths of
      [] -> []
      (m0 : ms) -> monthsThrough (foldl' max m0 ms) assignments txs

    budgets = rolloverMonthsWith policyFor accounts categoryIdList allMonths assignments txs

    rowFor month cm cat =
      BudgetCsvRow
        { month = yearMonthToText month
        , groupName = fromMaybe "" (Map.lookup cat.groupId groupNamesById)
        , categoryName = cat.name
        , assignedEur = centsToEuroText cm.assigned
        , activityEur = centsToEuroText cm.activity
        , availableEur = centsToEuroText (available cm)
        }

-- * Ledger JSON export

-- | Bumped whenever this shape changes in a way an external consumer
-- would need to branch on — never silently reused for a breaking
-- change.
exportVersion :: Int
exportVersion = 1

data AccountDto = AccountDto
  { id          :: Int
  , name        :: Text
  , accountType :: Text
  , archived    :: Bool
  , iban        :: Maybe Text
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data CategoryGroupDto = CategoryGroupDto
  { id        :: Int
  , name      :: Text
  , archived  :: Bool
  , sortOrder :: Int
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data CategoryDto = CategoryDto
  { id        :: Int
  , groupId   :: Int
  , name      :: Text
  , archived  :: Bool
  , sortOrder :: Int
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data AssignmentDto = AssignmentDto
  { categoryId :: Int
  , month      :: Text
  , amountEur  :: Text
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data TransactionLineDto = TransactionLineDto
  { categoryId :: Int
  , amountEur  :: Text
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

-- | @lines@ is empty for 'Domain.Transaction.Inflow'\/
-- 'Domain.Transaction.TransferLeg' (never a 1-element placeholder);
-- @counterAccountId@\/@transferId@ are 'Nothing' for anything other
-- than a transfer leg.
data TransactionDto = TransactionDto
  { id               :: Int
  , accountId        :: Int
  , date             :: Text
  , payee            :: Text
  , status           :: Text
  , kind             :: Text
  , lines            :: [TransactionLineDto]
  , amountEur        :: Text
  , transferId        :: Maybe Int
  , counterAccountId :: Maybe Int
  , importHash       :: Maybe Text
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data RecurringRuleDto = RecurringRuleDto
  { id                :: Int
  , name              :: Text
  , payeeMatch        :: Text
  , categoryId        :: Int
  , amountEur         :: Text
  , cadence           :: Text
  , anchorMonth       :: Maybe Int
  , expectedDay       :: Int
  , isFixedObligation :: Bool
  , archived          :: Bool
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data PayeeRuleDto = PayeeRuleDto
  { id               :: Int
  , rulePattern      :: Text
  , matchMode        :: Text
  , actionKind       :: Text
  , targetCategoryId :: Maybe Int
  , targetAccountId  :: Maybe Int
  , priority         :: Int
  , archived         :: Bool
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

-- | A deliberately shallow summary of one 'Domain.Projection.ForecastScenario'
-- (just its own counts, not every nested event\/override\/rate) — the
-- spec names "forecast scenarios" as one of the collections this
-- export must carry, not a requirement to re-serialize Track F's own
-- full projection inputs; a future export version can deepen this
-- without touching @exportVersion 1@'s other collections.
data ForecastScenarioDto = ForecastScenarioDto
  { id                   :: Int
  , name                 :: Text
  , isBaseline           :: Bool
  , excludeDiscretionary :: Bool
  , eventCount           :: Int
  , ruleOverrideCount    :: Int
  , accountRateCount     :: Int
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data LedgerExport = LedgerExport
  { exportVersion     :: Int
  , accounts          :: [AccountDto]
  , categoryGroups    :: [CategoryGroupDto]
  , categories        :: [CategoryDto]
  , assignments       :: [AssignmentDto]
  , transactions      :: [TransactionDto]
  , recurringRules    :: [RecurringRuleDto]
  , payeeRules        :: [PayeeRuleDto]
  , forecastScenarios :: [ForecastScenarioDto]
  } deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

accountToDto :: Account -> AccountDto
accountToDto acc =
  AccountDto
    { id = idKeyInt acc.id
    , name = acc.name
    , accountType = accountTypeToText acc.accountType
    , archived = isJust acc.archivedAt
    , iban = ibanToText <$> acc.iban
    }

categoryGroupToDto :: CategoryGroup -> CategoryGroupDto
categoryGroupToDto grp =
  CategoryGroupDto
    { id = idKeyInt grp.id
    , name = grp.name
    , archived = isJust grp.archivedAt
    , sortOrder = grp.sortOrder
    }

categoryToDto :: Category -> CategoryDto
categoryToDto cat =
  CategoryDto
    { id = idKeyInt cat.id
    , groupId = idKeyInt cat.groupId
    , name = cat.name
    , archived = isJust cat.archivedAt
    , sortOrder = cat.sortOrder
    }

assignmentToDto :: Assignment -> AssignmentDto
assignmentToDto a =
  AssignmentDto
    { categoryId = idKeyInt a.categoryId
    , month = yearMonthToText a.month
    , amountEur = centsToEuroText a.amount
    }

transactionToDto :: Transaction -> TransactionDto
transactionToDto tx =
  TransactionDto
    { id = idKeyInt tx.id
    , accountId = idKeyInt tx.accountId
    , date = Text.pack (show tx.date)
    , payee = tx.payee
    , status = transactionStatusToText tx.status
    , kind = kindOf tx.categorization
    , lines = linesOf tx.categorization
    , amountEur = centsToEuroText (transactionAmount tx)
    , transferId = transferIdOf tx.categorization
    , counterAccountId = counterAccountIdOf tx.categorization
    , importHash = (\(ImportHash h) -> h) <$> tx.importHash
    }
  where
    kindOf (Categorized _) = "categorized"
    kindOf (Inflow _) = "inflow"
    kindOf (TransferLeg {}) = "transfer"

    linesOf (Categorized ls) = [TransactionLineDto (idKeyInt l.categoryId) (centsToEuroText l.amount) | l <- toList ls]
    linesOf _ = []

    transferIdOf (TransferLeg tid _ _) = Just (idKeyInt tid)
    transferIdOf _ = Nothing

    counterAccountIdOf (TransferLeg _ otherAcc _) = Just (idKeyInt otherAcc)
    counterAccountIdOf _ = Nothing

recurringRuleToDto :: RecurringRule -> RecurringRuleDto
recurringRuleToDto rule =
  RecurringRuleDto
    { id = idKeyInt rule.id
    , name = rule.name
    , payeeMatch = rule.payeeMatch
    , categoryId = idKeyInt rule.categoryId
    , amountEur = centsToEuroText (positiveCentsToCents rule.amount)
    , cadence = cadenceToText (scheduleCadence rule.schedule)
    , anchorMonth = monthOfYearToInt <$> scheduleAnchorMonth rule.schedule
    , expectedDay = dayOfMonthToInt rule.expectedDay
    , isFixedObligation = rule.isFixedObligation
    , archived = isJust rule.archivedAt
    }

payeeRuleToDto :: PayeeRule -> PayeeRuleDto
payeeRuleToDto rule =
  PayeeRuleDto
    { id = idKeyInt rule.id
    , rulePattern = rule.rulePattern
    , matchMode = payeeMatchModeToText rule.matchMode
    , actionKind = actionKindText rule.action
    , targetCategoryId = actionTargetCategoryId rule.action
    , targetAccountId = actionTargetAccountId rule.action
    , priority = rule.priority
    , archived = isJust rule.archivedAt
    }
  where
    actionKindText (ActionCategory _) = "category"
    actionKindText ActionInflow = "inflow"
    actionKindText (ActionTransfer _) = "transfer"
    actionTargetCategoryId (ActionCategory cid) = Just (idKeyInt cid)
    actionTargetCategoryId _ = Nothing
    actionTargetAccountId (ActionTransfer aid) = Just (idKeyInt aid)
    actionTargetAccountId _ = Nothing

forecastScenarioToDto :: ForecastScenario -> ForecastScenarioDto
forecastScenarioToDto scenario =
  ForecastScenarioDto
    { id = idKeyInt scenario.id
    , name = scenario.name
    , isBaseline = scenario.isBaseline
    , excludeDiscretionary = scenario.excludeDiscretionary
    , eventCount = length scenario.events
    , ruleOverrideCount = Map.size scenario.ruleOverrides
    , accountRateCount = Map.size scenario.accountRates
    }

-- | Assembles the full @\/export\/ledger.json@ body from whatever
-- "Db.Export.loadExportSnapshot" read on one consistent snapshot —
-- purely a @map accountToDto@-shaped fold over each collection, no
-- cross-collection joins (every id a DTO carries is the plain 'Int'
-- an external consumer looks up against another collection's own
-- @id@ field itself, rather than this module pre-joining names in).
buildLedgerExport
  :: [Account]
  -> [CategoryGroup]
  -> [Category]
  -> [Assignment]
  -> [Transaction]
  -> [RecurringRule]
  -> [PayeeRule]
  -> [ForecastScenario]
  -> LedgerExport
buildLedgerExport accounts groups categories assignments txs rules payeeRulesList scenarios =
  LedgerExport
    { exportVersion = exportVersion
    , accounts = map accountToDto accounts
    , categoryGroups = map categoryGroupToDto groups
    , categories = map categoryToDto categories
    , assignments = map assignmentToDto assignments
    , transactions = map transactionToDto txs
    , recurringRules = map recurringRuleToDto rules
    , payeeRules = map payeeRuleToDto payeeRulesList
    , forecastScenarios = map forecastScenarioToDto scenarios
    }
