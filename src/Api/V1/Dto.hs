{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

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
  ) where

import Autodocodec
  ( Autodocodec (..)
  , HasCodec (..)
  , object
  , optionalField'
  , requiredField'
  , (.=)
  )
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (Day, UTCTime)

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
        <*> requiredField' "amountCents" .= (.amountCents)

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
        <*> requiredField' "amountCents" .= (.amountCents)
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
        <$> requiredField' "categoryId" .= (.categoryId)
        <*> requiredField' "amountCents" .= (.amountCents)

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
        <$> requiredField' "accountId" .= (.accountId)
        <*> requiredField' "date" .= (.date)
        <*> requiredField' "payee" .= (.payee)
        <*> requiredField' "kind" .= (.kind)
        <*> optionalField' "status" .= (.status)
        <*> optionalField' "amountCents" .= (.amountCents)
        <*> optionalField' "lines" .= (.lines)
        <*> optionalField' "toAccountId" .= (.toAccountId)
        <*> optionalField' "idempotencyKey" .= (.idempotencyKey)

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
        <$> requiredField' "from" .= (.from)
        <*> requiredField' "toCategoryId" .= (.toCategoryId)
        <*> requiredField' "amountCents" .= (.amountCents)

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
        <$> optionalField' "iban" .= (.iban)
        <*> optionalField' "accountId" .= (.accountId)
        <*> requiredField' "bookingDate" .= (.bookingDate)
        <*> requiredField' "amountCents" .= (.amountCents)
        <*> requiredField' "payee" .= (.payee)
        <*> optionalField' "remittance" .= (.remittance)
        <*> optionalField' "bankRef" .= (.bankRef)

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
