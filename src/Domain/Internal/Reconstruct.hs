-- | The one place "already-valid data" (a row read back from storage,
-- a trusted portable archive, or a QuickCheck generator) is turned
-- back into a sealed @Domain.*@ entity without re-running that
-- entity's own smart constructor (AUDIT-48) — collecting every
-- @*Fields@ record and @unsafeReconstruct*@ function that used to live
-- scattered across @Domain.Account@\/@Domain.Category@\/
-- @Domain.Transaction@\/@Domain.Recurring@\/@Domain.Import.Rules@\/
-- @Domain.Projection@\/@Domain.ApiToken@\/@Domain.Webhook@ into one
-- module, so the capability itself ("rebuild a sealed type while
-- skipping its own validation") is confined to one place instead of
-- exported from every entity module individually.
--
-- Architect Handoff Flag for the merge gate: restrict this module's
-- import to @Db.*@, @Domain.Archive.Codec@ and @Domain.Gen@ via an
-- @.hlint.yaml@ @modules:@ rule (mirroring the existing
-- @Db.Account.Internal@\/@Db.Category.Internal@ firewall) — every
-- caller here already is one of those three.
module Domain.Internal.Reconstruct
  ( -- * Account
    AccountFields (..)
  , unsafeReconstructAccount

    -- * CategoryGroup / Category
  , CategoryGroupFields (..)
  , unsafeReconstructCategoryGroup
  , CategoryFields (..)
  , unsafeReconstructCategory

    -- * Transaction / Categorization
  , TransactionFields (..)
  , unsafeReconstructTransaction
  , unsafeMkTransferLeg

    -- * ApiToken
  , ApiTokenFields (..)
  , unsafeReconstructApiToken

    -- * Webhook
  , WebhookFields (..)
  , unsafeReconstructWebhook

    -- * RecurringRule
  , RecurringRuleFields (..)
  , unsafeReconstructRecurringRule

    -- * PayeeRule
  , PayeeRuleFields (..)
  , unsafeReconstructPayeeRule

    -- * ForecastEvent / AccountGrowthRate
  , ForecastEventFields (..)
  , unsafeReconstructForecastEvent
  , unsafeReconstructAccountGrowthRate
  ) where

import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day, UTCTime)

import Domain.Account (Account, AccountKind, unsafeAccountCtor)
import Domain.ApiToken (ApiToken, TokenScope, unsafeApiTokenCtor)
import Domain.Category (Category, CategoryGroup, GroupRole, unsafeCategoryCtor, unsafeCategoryGroupCtor)
import Domain.Id (AccountId, ApiTokenId, CategoryGroupId, CategoryId, ForecastEventId, PayeeRuleId, RecurringRuleId, ScenarioId, TransactionId, TransferId, WebhookId)
import Domain.Import.Rules (PayeeMatchMode, PayeeRule, PayeeRuleAction, unsafePayeeRuleCtor)
import Domain.Percentage (BasisPoints)
import Domain.Projection (AccountGrowthRate, ForecastAction, ForecastCadence, ForecastEvent, unsafeAccountGrowthRateCtor, unsafeForecastEventCtor)
import Domain.Recurring (RecurringRule, RecurringSchedule, unsafeRecurringRuleCtor)
import Domain.Settings (OverspendPolicy, SurplusPolicy)
import Domain.Transaction (Categorization (TransferLegReal), Transaction, unsafeTransactionCtor)
import Domain.Types (Cents, DayOfMonth, ImportHash, Iban, PositiveCents, TransactionStatus)
import Domain.Validation (NonEmptyName)
import Domain.Webhook (Webhook, WebhookEventType, unsafeWebhookCtor)

-- ** Account

-- | Rebuilds an 'Account' from data that's already valid. Named
-- (AUDIT-40), not positional: 'Account' carries two adjacent 'Maybe'
-- 'UTCTime' fields ('archivedAt' and 'lastReconciledAt') that a
-- positional call could silently transpose.
data AccountFields = AccountFields
  { id               :: AccountId
  , name             :: Text
  , kind             :: AccountKind
  , archivedAt       :: Maybe UTCTime
  , iban             :: Maybe Iban
  , lastReconciledAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

unsafeReconstructAccount :: AccountFields -> Account
unsafeReconstructAccount f =
  unsafeAccountCtor f.id f.name f.kind f.archivedAt f.iban f.lastReconciledAt

-- ** CategoryGroup

data CategoryGroupFields = CategoryGroupFields
  { id         :: CategoryGroupId
  , name       :: Text
  , archivedAt :: Maybe UTCTime
  , sortOrder  :: Int
  , role       :: GroupRole
  } deriving stock (Eq, Show)

unsafeReconstructCategoryGroup :: CategoryGroupFields -> CategoryGroup
unsafeReconstructCategoryGroup f =
  unsafeCategoryGroupCtor f.id f.name f.archivedAt f.sortOrder f.role

-- ** Category

data CategoryFields = CategoryFields
  { id                :: CategoryId
  , groupId           :: CategoryGroupId
  , name              :: Text
  , archivedAt        :: Maybe UTCTime
  , sortOrder         :: Int
  , overspendOverride :: Maybe OverspendPolicy
  , surplusOverride   :: Maybe SurplusPolicy
  } deriving stock (Eq, Show)

unsafeReconstructCategory :: CategoryFields -> Category
unsafeReconstructCategory f =
  unsafeCategoryCtor f.id f.groupId f.name f.archivedAt f.sortOrder f.overspendOverride f.surplusOverride

-- ** Transaction / Categorization

-- | Rebuilds a 'Transaction' from data that's already valid. Named
-- (AUDIT-40), not positional.
data TransactionFields = TransactionFields
  { id             :: TransactionId
  , accountId      :: AccountId
  , date           :: Day
  , payee          :: Text
  , status         :: TransactionStatus
  , categorization :: Categorization
  , importHash     :: Maybe ImportHash
  } deriving stock (Eq, Show)

unsafeReconstructTransaction :: TransactionFields -> Transaction
unsafeReconstructTransaction f =
  unsafeTransactionCtor f.id f.accountId f.date f.payee f.status f.categorization f.importHash

-- | Rebuilds the 'Domain.Transaction.TransferLeg' side of a
-- 'Categorization' from data that's already valid (a stored row, a
-- trusted archive, or a QuickCheck generator's own paired transfer
-- legs) — every other caller only ever gets one through the read-only
-- @pattern TransferLeg@, or builds a fresh pair via
-- 'Domain.Transaction.mkTransferPair'.
unsafeMkTransferLeg :: TransferId -> AccountId -> Cents -> Categorization
unsafeMkTransferLeg = TransferLegReal

-- ** ApiToken

-- | Named (AUDIT-40 style): 'ApiToken' carries three adjacent
-- 'UTCTime'-shaped fields that a positional call could silently
-- transpose.
data ApiTokenFields = ApiTokenFields
  { id         :: ApiTokenId
  , name       :: Text
  , scopes     :: Set TokenScope
  , createdAt  :: UTCTime
  , lastUsedAt :: Maybe UTCTime
  , revokedAt  :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

unsafeReconstructApiToken :: ApiTokenFields -> ApiToken
unsafeReconstructApiToken f =
  unsafeApiTokenCtor f.id f.name f.scopes f.createdAt f.lastUsedAt f.revokedAt

-- ** Webhook

data WebhookFields = WebhookFields
  { id :: WebhookId
  , name :: Text
  , targetUrl :: Text
  , secretHex :: Text
  , eventTypes :: Set WebhookEventType
  , isEnabled :: Bool
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Show)

unsafeReconstructWebhook :: WebhookFields -> Webhook
unsafeReconstructWebhook f =
  unsafeWebhookCtor f.id f.name f.targetUrl f.secretHex f.eventTypes f.isEnabled f.createdAt

-- ** RecurringRule

data RecurringRuleFields = RecurringRuleFields
  { id                :: RecurringRuleId
  , name              :: Text
  , payeeMatch        :: Text
  , categoryId        :: CategoryId
  , amount            :: PositiveCents
  , schedule          :: RecurringSchedule
  , expectedDay       :: DayOfMonth
  , isFixedObligation :: Bool
  , archivedAt        :: Maybe UTCTime
  } deriving stock (Eq, Show)

unsafeReconstructRecurringRule :: RecurringRuleFields -> RecurringRule
unsafeReconstructRecurringRule f =
  unsafeRecurringRuleCtor f.id f.name f.payeeMatch f.categoryId f.amount f.schedule f.expectedDay f.isFixedObligation f.archivedAt

-- ** PayeeRule

data PayeeRuleFields = PayeeRuleFields
  { id :: PayeeRuleId
  , rulePattern :: Text
  , matchMode :: PayeeMatchMode
  , action :: PayeeRuleAction
  , priority :: Int
  , archivedAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

unsafeReconstructPayeeRule :: PayeeRuleFields -> PayeeRule
unsafeReconstructPayeeRule f =
  unsafePayeeRuleCtor f.id f.rulePattern f.matchMode f.action f.priority f.archivedAt

-- ** ForecastEvent / AccountGrowthRate

-- | Named (AUDIT-40), not positional: with 10 fields, a positional
-- call is especially easy to transpose (e.g. 'startDate'\/'endDate',
-- both 'Day').
data ForecastEventFields = ForecastEventFields
  { id          :: ForecastEventId
  , scenarioId  :: ScenarioId
  , name        :: NonEmptyName
  , accountId   :: AccountId
  , action      :: ForecastAction
  , amount      :: PositiveCents
  , cadence     :: ForecastCadence
  , startDate   :: Day
  , endDate     :: Maybe Day
  , expectedDay :: DayOfMonth
  } deriving stock (Eq, Show)

unsafeReconstructForecastEvent :: ForecastEventFields -> ForecastEvent
unsafeReconstructForecastEvent f =
  unsafeForecastEventCtor f.id f.scenarioId f.name f.accountId f.action f.amount f.cadence f.startDate f.endDate f.expectedDay

unsafeReconstructAccountGrowthRate :: AccountId -> BasisPoints -> AccountGrowthRate
unsafeReconstructAccountGrowthRate = unsafeAccountGrowthRateCtor
