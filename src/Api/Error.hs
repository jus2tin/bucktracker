-- | Single, exhaustive translation of every 'DomainError' constructor
-- into the message shown to the user (AUDIT-26) — centralizes what
-- used to be duplicated ad-hoc across 'Api.Accounts'\/'Api.Budget'\/
-- 'Api.Categories'\/'Api.Recurring'\/'Api.Transactions'. Deliberately
-- has no wildcard @_ ->@ case: adding a 'DomainError' constructor
-- without also adding its wording here is a compile error under
-- @-Werror@ ('-Wincomplete-patterns'), not a silently generic message
-- at runtime.
module Api.Error
  ( domainErrorText
  , appErrorText
  , filterRangeErrorText
  , moveSourceErrorText
  ) where

import Data.Text (Text)
import qualified Data.Text as Text

import Api.Monad (AppError (..))
import Domain.Error (DomainError (..))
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
domainErrorText RecurringAmountMustBePositive = "Amount must be a positive euro value."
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
