-- | Single, exhaustive translation of every 'Domain.Error.DomainError' constructor
-- into the message shown to the user (AUDIT-26) — centralizes what
-- used to be duplicated ad-hoc across 'Api.Accounts'\/'Api.Budget'\/
-- 'Api.Categories'\/'Api.Recurring'\/'Api.Transactions'. Deliberately
-- has no wildcard @_ ->@ case: adding a 'Domain.Error.DomainError' constructor
-- without also adding its wording here is a compile error under
-- @-Werror@ ('-Wincomplete-patterns'), not a silently generic message
-- at runtime.
module Api.Error
  ( domainErrorText
  , appErrorText
  , filterRangeErrorText
  , moveSourceErrorText
  , ErrorStatus (..)
  , domainErrorStatus
  ) where

import Data.Text (Text)
import qualified Data.Text as Text

import Api.Monad (AppError (..))
import Domain.Error (DomainError (..))
import Domain.Money (centsToEuroText)
import Domain.Transaction.Filter (InvalidFilterRange (..))

-- | Renders any 'AppError' for display (AUDIT-40): an 'ErrForm'
-- message is already user-facing text, an 'ErrDomain' one defers to
-- 'domainErrorText'. The one place every page-agnostic error reaches
-- the user; a page-specific wording override (e.g.
-- 'Api.Transactions.reconciledErrorText') pattern-matches the
-- underlying 'AppError' itself first and falls through to this only
-- otherwise.
appErrorText :: AppError -> Text
appErrorText (ErrForm msg) = msg
appErrorText (ErrDomain err) = domainErrorText err

-- | Shared by the two programmatic search surfaces
-- (@\/api\/v1\/transactions@ and @--mcp@'s @query_transactions@).
filterRangeErrorText :: InvalidFilterRange -> Text
filterRangeErrorText DateRangeReversed = "dateFrom must not be after dateTo."
filterRangeErrorText AmountRangeReversed = "minCents must not be greater than maxCents."

-- | Shared by the two surfaces that take a move's source as JSON
-- (@\/api\/v1\/budget\/{month}\/move@ and @cover_overspent_envelope@).
moveSourceErrorText :: Text
moveSourceErrorText = "Invalid \"from\": expected \"rta\" or \"category:<id>\"."

-- | See the module header.
domainErrorText :: DomainError -> Text
domainErrorText (EmptyName kind) = kind <> " must not be empty."
domainErrorText (InvalidMonth _) = "Month must be between 1 and 12."
domainErrorText (InvalidYear _) = "Year must be between 1900 and 2200."
domainErrorText TransferRequiresDistinctAccounts = "A transfer needs two different accounts."
domainErrorText TransferRequiresDistinctTransactionIds =
  "A transfer's two sides must not share the same transaction id."
domainErrorText TransferRequiresMatchingBudgetStatus =
  "Cannot transfer between an on-budget and a tracking account."
domainErrorText CategorizedTransactionRequiresOnBudgetAccount =
  "Categorized transactions are not allowed on tracking accounts."
domainErrorText CannotModifyReconciledTransaction = "Cannot modify a reconciled transaction."
domainErrorText ArchivedCategoryGroup = "Cannot add a category to an archived group."
domainErrorText TransactionKindMismatch =
  "This is no longer that kind of transaction; refresh and try again."
domainErrorText (InvalidCharacters kind) = kind <> " contains invalid characters."
domainErrorText (NameTooLong kind maxLen) =
  kind <> " is longer than " <> Text.pack (show maxLen) <> " characters."
domainErrorText TransferAmountMustBePositive = "Transfer amount must be a positive euro value."
domainErrorText AmountMustBePositive = "Amount must be a positive euro value."
domainErrorText (InvalidExpectedDay _) = "Expected day must be between 1 and 31."
domainErrorText (InvalidAnchorMonth _) =
  "Anchor month must be between 1 and 12 for a quarterly or annual rule, and absent for a monthly one."
domainErrorText ArchivedTargetCategory = "Cannot target an archived category."
domainErrorText (UnknownAccountId _) = "Unknown account."
domainErrorText ArchivedAccount = "This account is archived."
domainErrorText ArchivedCategory = "This category is archived."
domainErrorText AccountHasNonZeroBalance = "Cannot archive an account with a non-zero balance."
domainErrorText AccountHasUnreconciledTransactions =
  "Cannot archive an account with unreconciled transactions."
domainErrorText CategoryGroupHasActiveCategories =
  "Cannot archive a group that still has active categories."
domainErrorText CategoryHasActiveRecurringRules =
  "Cannot archive a category that an active recurring rule still targets."
domainErrorText CategoryHasNonZeroBalance =
  "Cannot archive a category with a non-zero balance now or in a later month."
domainErrorText MoveRequiresDistinctCategories = "Choose a different category to move money from."
domainErrorText (InvalidGrowthRateBp _) = "Growth rate must be between -50.00% and 50.00%."
domainErrorText ForecastEventEndBeforeStart = "End date must be on or after the start date."
domainErrorText CannotDeleteBaselineScenario = "Cannot delete the Baseline scenario."
domainErrorText DuplicateScenarioName = "A scenario with this name already exists."
domainErrorText (UnknownScenarioId _) = "Unknown scenario."
domainErrorText (UnknownRecurringRuleId _) = "Unknown recurring rule."
domainErrorText InvalidPayeeRuleAction = "Invalid payee rule action."
domainErrorText ArchivedTargetAccount = "Cannot target an archived account."
domainErrorText InvalidSurplusPolicy = "Invalid surplus handling choice."
domainErrorText SurplusCapMustBeNonNegative = "Surplus cap must not be negative."
domainErrorText GoalTargetMustBePositive = "Goal target must be a positive euro value."
domainErrorText InvalidGoalTargetMonth =
  "Target month must be set for a target-by-month goal, and absent for any other goal kind."
domainErrorText (UnknownCategoryGroupId _) = "Unknown category group."
domainErrorText (UnknownCategoryId _) = "Unknown category."
domainErrorText MovesOntoArchivedAccount = "Cannot move a transaction onto an archived account."
domainErrorText MovesOntoArchivedCategory = "Cannot categorize a transaction against a newly chosen archived category."
domainErrorText MovesOntoArchivedTransferAccount = "Cannot move a transfer onto an archived account."
domainErrorText InvalidWebhookUrl =
  "Webhook URL must be https://, or http://127.0.0.1/http://localhost (optionally with a port), and at most 500 characters."
domainErrorText WebhookRequiresAtLeastOneEventType = "Select at least one event type."
domainErrorText InvalidWebhookSecret = "Invalid webhook secret."
domainErrorText InvalidIban = "Invalid IBAN."
domainErrorText (DuplicateIban _) = "Another account is already linked to this IBAN."
domainErrorText (DateOutOfRange _) = "Date must be between 1900-01-01 and 2200-12-31."
domainErrorText (ReconcileBalanceMismatch cleared stmt) =
  "Doesn't match: your cleared transactions add up to " <> centsToEuroText cleared
    <> ", not " <> centsToEuroText stmt
    <> ". Nothing was changed — check for a missing, duplicate, or uncleared transaction."
domainErrorText ApiTokenRequiresAtLeastOneScope = "Select at least one scope."
domainErrorText InvalidApiTokenHash = "Invalid token hash."

-- | AUDIT-45: the three honest HTTP status tiers every 'Domain.Error.DomainError'
-- maps onto for @\/api\/v1\/*@ ('Api.Auth.Token.hoistDomainError') — an
-- unknown id is a 404, a state conflict (reconciled, archived-target,
-- duplicate) is a 409, and every other rejection is a 422 validation
-- failure. Deliberately no wildcard @_ ->@ case on 'Domain.Error.DomainError' here
-- either (see the module header): a newly added constructor must pick
-- a tier explicitly, not fall through to whichever tier happens to be
-- last.
data ErrorStatus = StatusNotFound | StatusConflict | StatusValidation
  deriving stock (Eq, Show)

-- | Pairs the chosen 'ErrorStatus' with the exact 'domainErrorText'
-- wording, so a caller never re-derives the message separately from
-- the status.
domainErrorStatus :: DomainError -> (ErrorStatus, Text)
domainErrorStatus err@(EmptyName _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@(InvalidMonth _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@(InvalidYear _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@TransferRequiresDistinctAccounts = (StatusValidation, domainErrorText err)
domainErrorStatus err@TransferRequiresDistinctTransactionIds = (StatusValidation, domainErrorText err)
domainErrorStatus err@TransferRequiresMatchingBudgetStatus = (StatusValidation, domainErrorText err)
domainErrorStatus err@CategorizedTransactionRequiresOnBudgetAccount = (StatusValidation, domainErrorText err)
domainErrorStatus err@CannotModifyReconciledTransaction = (StatusConflict, domainErrorText err)
domainErrorStatus err@ArchivedCategoryGroup = (StatusConflict, domainErrorText err)
domainErrorStatus err@TransactionKindMismatch = (StatusConflict, domainErrorText err)
domainErrorStatus err@(InvalidCharacters _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@(NameTooLong _ _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@TransferAmountMustBePositive = (StatusValidation, domainErrorText err)
domainErrorStatus err@AmountMustBePositive = (StatusValidation, domainErrorText err)
domainErrorStatus err@(InvalidExpectedDay _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@(InvalidAnchorMonth _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@ArchivedTargetCategory = (StatusConflict, domainErrorText err)
domainErrorStatus err@(UnknownAccountId _) = (StatusNotFound, domainErrorText err)
domainErrorStatus err@ArchivedAccount = (StatusConflict, domainErrorText err)
domainErrorStatus err@ArchivedCategory = (StatusConflict, domainErrorText err)
domainErrorStatus err@AccountHasNonZeroBalance = (StatusConflict, domainErrorText err)
domainErrorStatus err@AccountHasUnreconciledTransactions = (StatusConflict, domainErrorText err)
domainErrorStatus err@CategoryGroupHasActiveCategories = (StatusConflict, domainErrorText err)
domainErrorStatus err@CategoryHasActiveRecurringRules = (StatusConflict, domainErrorText err)
domainErrorStatus err@CategoryHasNonZeroBalance = (StatusConflict, domainErrorText err)
domainErrorStatus err@MoveRequiresDistinctCategories = (StatusValidation, domainErrorText err)
domainErrorStatus err@(InvalidGrowthRateBp _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@ForecastEventEndBeforeStart = (StatusValidation, domainErrorText err)
domainErrorStatus err@CannotDeleteBaselineScenario = (StatusConflict, domainErrorText err)
domainErrorStatus err@DuplicateScenarioName = (StatusConflict, domainErrorText err)
domainErrorStatus err@(UnknownScenarioId _) = (StatusNotFound, domainErrorText err)
domainErrorStatus err@(UnknownRecurringRuleId _) = (StatusNotFound, domainErrorText err)
domainErrorStatus err@InvalidPayeeRuleAction = (StatusValidation, domainErrorText err)
domainErrorStatus err@ArchivedTargetAccount = (StatusConflict, domainErrorText err)
domainErrorStatus err@InvalidSurplusPolicy = (StatusValidation, domainErrorText err)
domainErrorStatus err@SurplusCapMustBeNonNegative = (StatusValidation, domainErrorText err)
domainErrorStatus err@GoalTargetMustBePositive = (StatusValidation, domainErrorText err)
domainErrorStatus err@InvalidGoalTargetMonth = (StatusValidation, domainErrorText err)
domainErrorStatus err@(UnknownCategoryGroupId _) = (StatusNotFound, domainErrorText err)
domainErrorStatus err@(UnknownCategoryId _) = (StatusNotFound, domainErrorText err)
domainErrorStatus err@MovesOntoArchivedAccount = (StatusConflict, domainErrorText err)
domainErrorStatus err@MovesOntoArchivedCategory = (StatusConflict, domainErrorText err)
domainErrorStatus err@MovesOntoArchivedTransferAccount = (StatusConflict, domainErrorText err)
domainErrorStatus err@InvalidWebhookUrl = (StatusValidation, domainErrorText err)
domainErrorStatus err@WebhookRequiresAtLeastOneEventType = (StatusValidation, domainErrorText err)
domainErrorStatus err@InvalidWebhookSecret = (StatusValidation, domainErrorText err)
domainErrorStatus err@InvalidIban = (StatusValidation, domainErrorText err)
domainErrorStatus err@(DuplicateIban _) = (StatusConflict, domainErrorText err)
domainErrorStatus err@(DateOutOfRange _) = (StatusValidation, domainErrorText err)
domainErrorStatus err@(ReconcileBalanceMismatch _ _) = (StatusConflict, domainErrorText err)
domainErrorStatus err@ApiTokenRequiresAtLeastOneScope = (StatusValidation, domainErrorText err)
domainErrorStatus err@InvalidApiTokenHash = (StatusValidation, domainErrorText err)
