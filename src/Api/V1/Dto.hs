-- | Track 9 Step API-2: every @\/api\/v1\/*@ wire DTO, each with one
-- 'Autodocodec.HasCodec' definition that simultaneously derives its
-- 'Data.Aeson.ToJSON'\/'Data.Aeson.FromJSON' instances (via @deriving
-- ... via ('Autodocodec.Autodocodec' ...)@) and its own
-- @\/api\/v1\/openapi.json@ schema (via
-- 'Autodocodec.OpenAPI.declareNamedSchemaViaCodec', used from "Api.V1")
-- — zero drift between the three, and zero TemplateHaskell
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §1).
--
-- Plain, non-invariant records (CLAUDE.md "Record Access &
-- Encapsulation"): every field here is already a validated Domain
-- value (or, for a request DTO, raw caller input still to be
-- validated by "Api.V1" itself) by the time a DTO is built, so there
-- is nothing left for a smart constructor to guard — hence
-- 'DuplicateRecordFields'\/'NoFieldSelectors' with plain, unprefixed
-- field names, reached via 'OverloadedRecordDot', instead of the
-- @HasField@ ceremony an invariant-bearing 'Domain.*' type needs.
module Api.V1.Dto
  ( -- * Accounts
    AccountDto (..)
  , AccountsResponseDto (..)

    -- * Categories
  , CategoryGroupDto (..)
  , CategoryDto (..)
  , CategoriesResponseDto (..)

    -- * Budget
  , GoalDto (..)
  , CategoryBudgetDto (..)
  , MonthlyBudgetDto (..)

    -- * Transactions
  , TransactionLineDto (..)
  , TransactionDto (..)
  , TransactionsPageDto (..)
  , NewTransactionLineDto (..)
  , CreateTransactionRequest (..)

    -- * Budget moves
  , MoveMoneyRequest (..)
  , AckDto (..)

    -- * Import sync
  , ExternalBankTxDto (..)
  , ImportSyncResponse (..)

    -- * Reports
  , NetWorthPointDto (..)
  , CashFlowMonthDto (..)
  , CategorySpendingDto (..)
  , ReportsSummaryDto (..)

    -- * Pure Domain -> DTO conversions (Track 9 Step API-1: shared by
    -- "Api.V1" and every content-negotiated @PageResponse a@ payload
    -- under "Api.Budget"\/"Api.Transactions"\/"Api.Reports"\/"Api.Accounts",
    -- so the @\/api\/v1\/*@ JSON shape and a page's own JSON shape for
    -- the exact same data can never drift apart.
  , toAccountDto
  , toCategoryGroupDto
  , toCategoryDto
  , toTransactionDto
  , toTransactionsPageDto
  , toCategoryBudgetDto
  , toGoalDto
  , toMonthlyBudgetDto
  , toNetWorthPointDto
  , toCashFlowMonthDto
  , toCategorySpendingDto
  ) where

import Autodocodec
  ( Autodocodec (..)
  , HasCodec (..)
  , object
  , optionalField
  , optionalField'
  , requiredField
  , requiredField'
  , (.=)
  )
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (Day, UTCTime)

import Domain.Account (AccountStripItem (..), isArchived)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available)
import Domain.Category (Category, CategoryGroup, isArchivedCategory, isArchivedGroup)
import Domain.Goal (CategoryGoal, goalKind, goalKindToText, goalTarget, goalTargetMonth, goalUnderfunded)
import Domain.Id (CategoryId, IdKey (idKeyInt64), IdMap, lookupId)
import Domain.Percentage (basisPointsValue)
import Domain.Report (CashFlowMonth (..), CategorySpending (..), NetWorthPoint (..))
import Domain.Settings (overspendPolicyToText, surplusPolicyCap, surplusPolicyTag)
import Domain.Transaction (Categorization (Categorized, Inflow), Transaction, TransactionLine (..), pattern TransferLeg, transactionAmount)
import Domain.Transaction.Filter (FilteredPage (..))
import Domain.Types
  ( YearMonth
  , accountTypeToText
  , centsValue
  , positiveCentsToCents
  , transactionStatusToText
  , yearMonthToText
  )

-- * Accounts (@GET \/api\/v1\/accounts@)

data AccountDto = AccountDto
  { id               :: Int64
  , name             :: Text
  , accountType      :: Text
  , balanceCents     :: Int64
  , clearedCents     :: Int64
  , unclearedCount   :: Int64
  , lastReconciledAt :: Maybe UTCTime
  , archived         :: Bool
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec AccountDto)

instance HasCodec AccountDto where
  codec =
    object "Account" $
      AccountDto
        <$> requiredField' "id" .= (.id)
        <*> requiredField' "name" .= (.name)
        <*> requiredField' "accountType" .= (.accountType)
        <*> requiredField' "balanceCents" .= (.balanceCents)
        <*> requiredField' "clearedCents" .= (.clearedCents)
        <*> requiredField' "unclearedCount" .= (.unclearedCount)
        <*> optionalField' "lastReconciledAt" .= (.lastReconciledAt)
        <*> requiredField' "archived" .= (.archived)

newtype AccountsResponseDto = AccountsResponseDto
  { accounts :: [AccountDto]
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec AccountsResponseDto)

instance HasCodec AccountsResponseDto where
  codec = object "AccountsResponse" $ AccountsResponseDto <$> requiredField' "accounts" .= (.accounts)

-- * Categories (@GET \/api\/v1\/categories@, AUDIT-45)

data CategoryGroupDto = CategoryGroupDto
  { id        :: Int64
  , name      :: Text
  , sortOrder :: Int
  , archived  :: Bool
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CategoryGroupDto)

instance HasCodec CategoryGroupDto where
  codec =
    object "CategoryGroup" $
      CategoryGroupDto
        <$> requiredField' "id" .= (.id)
        <*> requiredField' "name" .= (.name)
        <*> requiredField' "sortOrder" .= (.sortOrder)
        <*> requiredField' "archived" .= (.archived)

-- | @overspendOverride@\/@surplusOverrideTag@\/@surplusOverrideCapCents@
-- mirror 'Db.Category.RawCategoryRow''s own column shape: 'Nothing'
-- means "no per-category override, falls back to @\/settings@'s own
-- default" (the same tag\/cap-pair coupling 'Domain.Settings.mkSurplusPolicy'
-- enforces on the way in).
data CategoryDto = CategoryDto
  { id                      :: Int64
  , groupId                 :: Int64
  , name                    :: Text
  , sortOrder               :: Int
  , archived                :: Bool
  , overspendOverride       :: Maybe Text
  , surplusOverrideTag      :: Maybe Text
  , surplusOverrideCapCents :: Maybe Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CategoryDto)

instance HasCodec CategoryDto where
  codec =
    object "Category" $
      CategoryDto
        <$> requiredField' "id" .= (.id)
        <*> requiredField' "groupId" .= (.groupId)
        <*> requiredField' "name" .= (.name)
        <*> requiredField' "sortOrder" .= (.sortOrder)
        <*> requiredField' "archived" .= (.archived)
        <*> optionalField' "overspendOverride" .= (.overspendOverride)
        <*> optionalField' "surplusOverrideTag" .= (.surplusOverrideTag)
        <*> optionalField' "surplusOverrideCapCents" .= (.surplusOverrideCapCents)

data CategoriesResponseDto = CategoriesResponseDto
  { groups     :: [CategoryGroupDto]
  , categories :: [CategoryDto]
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CategoriesResponseDto)

instance HasCodec CategoriesResponseDto where
  codec =
    object "CategoriesResponse" $
      CategoriesResponseDto
        <$> requiredField' "groups" .= (.groups)
        <*> requiredField' "categories" .= (.categories)

-- * Budget (@GET \/api\/v1\/budget\/:month@)

data GoalDto = GoalDto
  { kind             :: Text
  , targetCents      :: Int64
  , targetMonth      :: Maybe Text
  , underfundedCents :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec GoalDto)

instance HasCodec GoalDto where
  codec =
    object "Goal" $
      GoalDto
        <$> requiredField' "kind" .= (.kind)
        <*> requiredField' "targetCents" .= (.targetCents)
        <*> optionalField' "targetMonth" .= (.targetMonth)
        <*> requiredField' "underfundedCents" .= (.underfundedCents)

data CategoryBudgetDto = CategoryBudgetDto
  { categoryId     :: Int64
  , categoryName   :: Text
  , groupId        :: Int64
  , carriedInCents :: Int64
  , assignedCents  :: Int64
  , activityCents  :: Int64
  , availableCents :: Int64
  , goal           :: Maybe GoalDto
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CategoryBudgetDto)

instance HasCodec CategoryBudgetDto where
  codec =
    object "CategoryBudget" $
      CategoryBudgetDto
        <$> requiredField' "categoryId" .= (.categoryId)
        <*> requiredField' "categoryName" .= (.categoryName)
        <*> requiredField' "groupId" .= (.groupId)
        <*> requiredField' "carriedInCents" .= (.carriedInCents)
        <*> requiredField' "assignedCents" .= (.assignedCents)
        <*> requiredField' "activityCents" .= (.activityCents)
        <*> requiredField' "availableCents" .= (.availableCents)
        <*> optionalField' "goal" .= (.goal)

data MonthlyBudgetDto = MonthlyBudgetDto
  { month              :: Text
  , readyToAssignCents :: Int64
  , categories         :: [CategoryBudgetDto]
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec MonthlyBudgetDto)

instance HasCodec MonthlyBudgetDto where
  codec =
    object "MonthlyBudget" $
      MonthlyBudgetDto
        <$> requiredField' "month" .= (.month)
        <*> requiredField' "readyToAssignCents" .= (.readyToAssignCents)
        <*> requiredField' "categories" .= (.categories)

-- * Transactions (@GET\/POST \/api\/v1\/transactions@)

data TransactionLineDto = TransactionLineDto
  { categoryId   :: Int64
  , amountCents  :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec TransactionLineDto)

instance HasCodec TransactionLineDto where
  codec =
    object "TransactionLine" $
      TransactionLineDto
        <$> requiredField' "categoryId" .= (.categoryId)
        <*> requiredField "amountCents" "Signed, in whole cents: negative is an expense, positive a refund into the category." .= (.amountCents)

data TransactionDto = TransactionDto
  { id                :: Int64
  , accountId         :: Int64
  , date              :: Day
  , payee             :: Text
  , status            :: Text
  , kind              :: Text
  , amountCents       :: Int64
  , lines             :: [TransactionLineDto]
  , transferAccountId :: Maybe Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec TransactionDto)

instance HasCodec TransactionDto where
  codec =
    object "Transaction" $
      TransactionDto
        <$> requiredField' "id" .= (.id)
        <*> requiredField' "accountId" .= (.accountId)
        <*> requiredField' "date" .= (.date)
        <*> requiredField' "payee" .= (.payee)
        <*> requiredField' "status" .= (.status)
        <*> requiredField' "kind" .= (.kind)
        <*> requiredField "amountCents" "Signed change to the account's balance, in whole cents. For spending, the sum of its lines." .= (.amountCents)
        <*> requiredField' "lines" .= (.lines)
        <*> optionalField' "transferAccountId" .= (.transferAccountId)

data TransactionsPageDto = TransactionsPageDto
  { items        :: [TransactionDto]
  , totalMatches :: Int64
  , page         :: Int64
  , totalPages   :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec TransactionsPageDto)

instance HasCodec TransactionsPageDto where
  codec =
    object "TransactionsPage" $
      TransactionsPageDto
        <$> requiredField' "items" .= (.items)
        <*> requiredField' "totalMatches" .= (.totalMatches)
        <*> requiredField' "page" .= (.page)
        <*> requiredField' "totalPages" .= (.totalPages)

data NewTransactionLineDto = NewTransactionLineDto
  { categoryId  :: Int64
  , amountCents :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec NewTransactionLineDto)

instance HasCodec NewTransactionLineDto where
  codec =
    object "NewTransactionLine" $
      NewTransactionLineDto
        <$> requiredField "categoryId" "An active category." .= (.categoryId)
        <*> requiredField "amountCents" "Signed and never zero, in whole cents: negative is an expense, positive a refund into the category." .= (.amountCents)

-- | @POST \/api\/v1\/transactions@'s request body — a tagged union
-- flattened into one record (@kind@ picks which of
-- @amountCents@\/@lines@\/@toAccountId@ are actually read; see
-- "Api.V1"'s own validation) rather than a real sum-typed codec: every
-- field here is still raw, unvalidated caller input, so there is no
-- invariant yet for a sum type to protect.
data CreateTransactionRequest = CreateTransactionRequest
  { accountId      :: Int64
  , date           :: Day
  , payee          :: Text
  , kind           :: Text
  , status         :: Maybe Text
  , amountCents    :: Maybe Int64
  , lines          :: Maybe [NewTransactionLineDto]
  , toAccountId    :: Maybe Int64
  , idempotencyKey :: Maybe Text
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CreateTransactionRequest)

instance HasCodec CreateTransactionRequest where
  codec =
    object "CreateTransactionRequest" $
      CreateTransactionRequest
        <$> requiredField "accountId" "The account to post to. For a transfer, the one the money leaves." .= (.accountId)
        <*> requiredField "date" "YYYY-MM-DD, with a year from 1900 through 2200." .= (.date)
        <*> requiredField "payee" "Free text of at most 160 characters." .= (.payee)
        <*> requiredField "kind" "\"spending\" (needs lines), \"inflow\" (needs amountCents) or \"transfer\" (needs amountCents and toAccountId)." .= (.kind)
        <*> optionalField "status" "\"uncleared\" (the default) or \"cleared\"." .= (.status)
        <*> optionalField "amountCents" "In whole cents, never zero. For an inflow: positive is money coming in, negative corrects an earlier inflow. For a transfer: always positive. Ignored for spending, whose amounts are on its lines." .= (.amountCents)
        <*> optionalField "lines" "One line per category, for spending only." .= (.lines)
        <*> optionalField "toAccountId" "The account the money arrives in, for a transfer only." .= (.toAccountId)
        <*> optionalField "idempotencyKey" "Any text unique to this transaction. Repeating a request with the same key returns the transaction already created instead of adding another." .= (.idempotencyKey)

-- * Budget moves (@POST \/api\/v1\/budget\/:month\/move@)

data MoveMoneyRequest = MoveMoneyRequest
  { from        :: Text
  , toCategoryId :: Int64
  , amountCents  :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec MoveMoneyRequest)

instance HasCodec MoveMoneyRequest where
  codec =
    object "MoveMoneyRequest" $
      MoveMoneyRequest
        <$> requiredField "from" "Where the money comes from: \"rta\" for Ready to Assign, or \"category:<id>\". A bare category id is accepted as well." .= (.from)
        <*> requiredField "toCategoryId" "The category that receives the money." .= (.toCategoryId)
        <*> requiredField "amountCents" "In whole cents, always positive." .= (.amountCents)

newtype AckDto = AckDto
  { ok :: Bool
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec AckDto)

instance HasCodec AckDto where
  codec = object "Ack" $ AckDto <$> requiredField' "ok" .= (.ok)

-- * Import sync (@POST \/api\/v1\/import\/sync@)

data ExternalBankTxDto = ExternalBankTxDto
  { iban        :: Maybe Text
  , accountId   :: Maybe Int64
  , bookingDate :: Day
  , amountCents :: Int64
  , payee       :: Text
  , remittance  :: Maybe Text
  , bankRef     :: Maybe Text
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec ExternalBankTxDto)

instance HasCodec ExternalBankTxDto where
  codec =
    object "ExternalBankTx" $
      ExternalBankTxDto
        <$> optionalField "iban" "IBAN of your own account. Used when accountId is absent." .= (.iban)
        <*> optionalField "accountId" "The account to post to. Takes precedence over iban." .= (.accountId)
        <*> requiredField "bookingDate" "YYYY-MM-DD, with a year from 1900 through 2200." .= (.bookingDate)
        <*> requiredField "amountCents" "Signed and never zero, in whole cents: negative left the account, positive arrived in it." .= (.amountCents)
        <*> requiredField "payee" "Matched against the payee rules to choose a category." .= (.payee)
        <*> optionalField "remittance" "The bank's description. Part of how duplicates are recognized." .= (.remittance)
        <*> optionalField "bankRef" "The bank's own reference. Part of how duplicates are recognized." .= (.bankRef)

data ImportSyncResponse = ImportSyncResponse
  { imported           :: Int64
  , skippedDuplicates   :: Int64
  , unmatchedForReview  :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec ImportSyncResponse)

instance HasCodec ImportSyncResponse where
  codec =
    object "ImportSyncResponse" $
      ImportSyncResponse
        <$> requiredField' "imported" .= (.imported)
        <*> requiredField' "skippedDuplicates" .= (.skippedDuplicates)
        <*> requiredField' "unmatchedForReview" .= (.unmatchedForReview)

-- * Reports (@GET \/api\/v1\/reports\/summary@)

data NetWorthPointDto = NetWorthPointDto
  { month           :: Text
  , netWorthCents   :: Int64
  , totalAssetsCents :: Int64
  , totalDebtsCents :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec NetWorthPointDto)

instance HasCodec NetWorthPointDto where
  codec =
    object "NetWorthPoint" $
      NetWorthPointDto
        <$> requiredField' "month" .= (.month)
        <*> requiredField' "netWorthCents" .= (.netWorthCents)
        <*> requiredField' "totalAssetsCents" .= (.totalAssetsCents)
        <*> requiredField' "totalDebtsCents" .= (.totalDebtsCents)

data CashFlowMonthDto = CashFlowMonthDto
  { month               :: Text
  , inflowsCents        :: Int64
  , netCategorizedCents :: Int64
  , netCashFlowCents    :: Int64
  , savingsRateBp       :: Maybe Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CashFlowMonthDto)

instance HasCodec CashFlowMonthDto where
  codec =
    object "CashFlowMonth" $
      CashFlowMonthDto
        <$> requiredField' "month" .= (.month)
        <*> requiredField' "inflowsCents" .= (.inflowsCents)
        <*> requiredField' "netCategorizedCents" .= (.netCategorizedCents)
        <*> requiredField' "netCashFlowCents" .= (.netCashFlowCents)
        <*> optionalField' "savingsRateBp" .= (.savingsRateBp)

data CategorySpendingDto = CategorySpendingDto
  { categoryId   :: Int64
  , netSpentCents :: Int64
  , shareBp       :: Int64
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec CategorySpendingDto)

instance HasCodec CategorySpendingDto where
  codec =
    object "CategorySpending" $
      CategorySpendingDto
        <$> requiredField' "categoryId" .= (.categoryId)
        <*> requiredField' "netSpentCents" .= (.netSpentCents)
        <*> requiredField' "shareBp" .= (.shareBp)

data ReportsSummaryDto = ReportsSummaryDto
  { netWorth           :: [NetWorthPointDto]
  , cashFlow           :: [CashFlowMonthDto]
  , spendingByCategory :: [CategorySpendingDto]
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON) via (Autodocodec ReportsSummaryDto)

instance HasCodec ReportsSummaryDto where
  codec =
    object "ReportsSummary" $
      ReportsSummaryDto
        <$> requiredField' "netWorth" .= (.netWorth)
        <*> requiredField' "cashFlow" .= (.cashFlow)
        <*> requiredField' "spendingByCategory" .= (.spendingByCategory)

-- * Pure Domain -> DTO conversions

-- | Reuses the exact same 'Domain.Account.buildAccountsStrip' fold the
-- accounts-strip UI and @GET \/api\/v1\/accounts@ both already read
-- off of, so an archived account sitting at a zero balance is omitted
-- the same way everywhere this is called from.
toAccountDto :: AccountStripItem -> AccountDto
toAccountDto item =
  AccountDto
    { id = idKeyInt64 item.account.id
    , name = item.account.name
    , accountType = accountTypeToText item.account.accountType
    , balanceCents = centsValue item.balance
    , clearedCents = centsValue item.clearedBalance
    , unclearedCount = fromIntegral item.unclearedCount
    , lastReconciledAt = item.account.lastReconciledAt
    , archived = isArchived item.account
    }

toCategoryGroupDto :: CategoryGroup -> CategoryGroupDto
toCategoryGroupDto g =
  CategoryGroupDto
    { id = idKeyInt64 g.id
    , name = g.name
    , sortOrder = g.sortOrder
    , archived = isArchivedGroup g
    }

toCategoryDto :: Category -> CategoryDto
toCategoryDto c =
  CategoryDto
    { id = idKeyInt64 c.id
    , groupId = idKeyInt64 c.groupId
    , name = c.name
    , sortOrder = c.sortOrder
    , archived = isArchivedCategory c
    , overspendOverride = overspendPolicyToText <$> c.overspendOverride
    , surplusOverrideTag = surplusPolicyTag <$> c.surplusOverride
    , surplusOverrideCapCents = centsValue <$> (c.surplusOverride >>= surplusPolicyCap)
    }

toTransactionDto :: Transaction -> TransactionDto
toTransactionDto tx =
  TransactionDto
    { id = idKeyInt64 tx.id
    , accountId = idKeyInt64 tx.accountId
    , date = tx.date
    , payee = tx.payee
    , status = transactionStatusToText tx.status
    , kind = kindText
    , amountCents = centsValue (transactionAmount tx)
    , lines = linesDto
    , transferAccountId = transferAcc
    }
  where
    (kindText, linesDto, transferAcc) = case tx.categorization of
      Categorized ls -> ("spending", [TransactionLineDto (idKeyInt64 l.categoryId) (centsValue l.amount) | l <- NonEmpty.toList ls], Nothing)
      Inflow _ -> ("inflow", [], Nothing)
      TransferLeg _ otherAcc _ -> ("transfer", [], Just (idKeyInt64 otherAcc))

-- | One page of the register, for every surface that answers in JSON.
toTransactionsPageDto :: FilteredPage Transaction -> TransactionsPageDto
toTransactionsPageDto paged =
  TransactionsPageDto
    { items = map toTransactionDto paged.items
    , totalMatches = fromIntegral paged.totalMatches
    , page = fromIntegral paged.currentPage
    , totalPages = fromIntegral paged.totalPages
    }

-- | 'Nothing' for a 'CategoryMonth' whose own category id no longer
-- resolves in @catIndex@ (a category deleted from under historical
-- activity) — the same silent-drop 'Data.Maybe.mapMaybe' 'toMonthlyBudgetDto'
-- applies, rather than a lookup crash.
toCategoryBudgetDto :: YearMonth -> Map.Map CategoryId CategoryGoal -> IdMap CategoryId Category -> CategoryMonth -> Maybe CategoryBudgetDto
toCategoryBudgetDto ym goals catIndex cm = do
  cat <- lookupId cm.categoryId catIndex
  pure
    CategoryBudgetDto
      { categoryId = idKeyInt64 cm.categoryId
      , categoryName = cat.name
      , groupId = idKeyInt64 cat.groupId
      , carriedInCents = centsValue cm.carriedIn
      , assignedCents = centsValue cm.assigned
      , activityCents = centsValue cm.activity
      , availableCents = centsValue (available cm)
      , goal = toGoalDto ym goals cm
      }

toGoalDto :: YearMonth -> Map.Map CategoryId CategoryGoal -> CategoryMonth -> Maybe GoalDto
toGoalDto ym goals cm = do
  goal <- Map.lookup cm.categoryId goals
  pure
    GoalDto
      { kind = goalKindToText (goalKind goal)
      , targetCents = centsValue (positiveCentsToCents (goalTarget goal))
      , targetMonth = yearMonthToText <$> goalTargetMonth goal
      , underfundedCents = centsValue (goalUnderfunded ym cm goal)
      }

toMonthlyBudgetDto :: YearMonth -> Map.Map CategoryId CategoryGoal -> IdMap CategoryId Category -> MonthlyBudget -> MonthlyBudgetDto
toMonthlyBudgetDto ym goals catIndex mb =
  MonthlyBudgetDto
    { month = yearMonthToText ym
    , readyToAssignCents = centsValue mb.readyToAssign
    , categories = mapMaybe (toCategoryBudgetDto ym goals catIndex) mb.categoryMonths
    }

toNetWorthPointDto :: NetWorthPoint -> NetWorthPointDto
toNetWorthPointDto p =
  NetWorthPointDto
    { month = yearMonthToText p.month
    , netWorthCents = centsValue p.netWorth
    , totalAssetsCents = centsValue p.totalAssets
    , totalDebtsCents = centsValue p.totalDebts
    }

toCashFlowMonthDto :: CashFlowMonth -> CashFlowMonthDto
toCashFlowMonthDto m =
  CashFlowMonthDto
    { month = yearMonthToText m.month
    , inflowsCents = centsValue m.inflows
    , netCategorizedCents = centsValue m.netCategorized
    , netCashFlowCents = centsValue m.netCashFlow
    , savingsRateBp = basisPointsValue <$> m.savingsRateBp
    }

toCategorySpendingDto :: CategorySpending -> CategorySpendingDto
toCategorySpendingDto c =
  CategorySpendingDto
    { categoryId = idKeyInt64 c.categoryId
    , netSpentCents = centsValue c.netSpent
    , shareBp = basisPointsValue c.shareBp
    }
