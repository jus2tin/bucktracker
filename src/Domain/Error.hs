-- | Every way a pure domain operation can fail.
--
-- Plain, structural constructors (no free-form error text): the Api layer
-- translates this itself into an HTTP status and a message in the user's
-- language. See DECISIONS.md §3 for the reasoning behind each case.
--
-- 'UnknownAccountId' carries a typed 'Domain.Id.AccountId' (MOD-1, not
-- a raw 'Data.Int.Int64' any more): 'Domain.Id' is a leaf module with no
-- dependency on this one (unlike the old 'Domain.Types', which this
-- module's 'Either' return types still need), so importing it here
-- creates no cycle. 'DuplicateIban' relies on 'Domain.Iban' being a leaf
-- the same way.
module Domain.Error
  ( DomainError (..)
  ) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (Day)
import Domain.Algebra (Cents)
import Domain.Iban (Iban)
import Domain.Id (AccountId, CategoryGroupId, CategoryId, RecurringRuleId, ScenarioId)

-- Note: 'PayeeRuleId' is deliberately not imported here — no
-- 'Domain.Error.DomainError' constructor below needs to carry one (an unknown\/
-- archived payee rule id never arises on a Track G Step G-2 write path:
-- 'Db.PayeeRule' only ever archives\/unarchives\/deletes by an id a
-- caller already fetched, so there is nothing analogous to
-- 'UnknownScenarioId'\/'UnknownRecurringRuleId' to report here).

data DomainError
  = -- | An account/category(group) name was empty or whitespace-only.
    -- The field names the kind of entity, for a decent error message.
    EmptyName Text
  | -- | 'Domain.Types.mkYearMonth' got a month number outside [1,12].
    InvalidMonth Int
  | -- | 'Domain.Types.mkYearMonth' got a year outside [1900,2200]
    -- (AUDIT-01): unbounded years let 'Domain.Budget.monthsThrough' fold
    -- over billions of months (OOM) or, at @maxBound :: Int@, loop
    -- forever on 'Int' wraparound — this closes both off at the smart
    -- constructor, the one place every @YearMonth@ is built.
    InvalidYear Int
  | -- | A transfer got the same account on both sides.
    TransferRequiresDistinctAccounts
  | -- | A transfer's two legs were given the same 'Domain.Id.TransactionId'
    -- (AUDIT-36): invariant 2 requires two distinct rows that sum to
    -- zero, so a shared id here would make one leg silently overwrite
    -- the other in storage instead of ever becoming a genuine pair.
    TransferRequiresDistinctTransactionIds
  | -- | A transfer connected an on-budget account with a tracking
    -- account. That would break invariant 1 (see DECISIONS.md §3/§7):
    -- from Phase 2 onward this is enforced by
    -- 'Db.Transaction.insertTransfer', which looks up the two accounts
    -- and checks 'Domain.Account.sameBudgetStatus'.
    TransferRequiresMatchingBudgetStatus
  | -- | A 'Domain.Transaction.Categorized' transaction was attempted on
    -- a tracking account. Would also break invariant 1 (a tracking
    -- account's balance is excluded from 'Domain.Budget.onBudgetBalanceTotal',
    -- but its categorized activity would still count toward
    -- 'Domain.Budget.categoryActivity'/'Domain.Budget.available'). Enforced by
    -- 'Db.Transaction.insertSpending'.
    CategorizedTransactionRequiresOnBudgetAccount
  | -- | A delete or edit targeted a transaction whose status is
    -- 'Domain.Types.Reconciled'. Reconciling is meant to be a lock: once
    -- an account's balance has been confirmed against a bank statement,
    -- changing what it was reconciled from would silently invalidate
    -- that confirmation. Enforced by 'Db.Transaction.deleteTransaction'
    -- and the @update*@ family.
    CannotModifyReconciledTransaction
  | -- | 'Db.Category.insertCategory' targeted a 'Domain.Category.CategoryGroup'
    -- that's already archived (Track A Step 6, DECISIONS.md §11): an
    -- archived group is meant to be a dead end for new children, not
    -- just a label — otherwise a group archived to get it out of the
    -- "add category" picker could still silently grow new categories
    -- through this route.
    ArchivedCategoryGroup
  | -- | An @update*@ targeted a transaction whose stored
    -- 'Domain.Transaction.Categorization' doesn't match the kind of
    -- edit being attempted (AUDIT-03.2): e.g. posting to
    -- @edit-inflow@ for an id that's actually a split or a transfer
    -- leg. Without this check, 'Db.Transaction.withReplaceable' would
    -- delete whatever that row actually was (both legs, for a
    -- transfer!) and silently replace it with the wrong kind.
    TransactionKindMismatch
  | -- | A name (account, category, category group) contained a
    -- control character after trimming (AUDIT-08).
    InvalidCharacters Text
  | -- | A name or payee exceeded its maximum length (AUDIT-08). The
    -- 'Int' is that maximum.
    NameTooLong Text Int
  | -- | A transfer's amount was zero or negative. 'Domain.Money.parsePositiveEuros'
    -- already rejects this at the edge, but 'Domain.Transaction.mkTransferPair'
    -- and 'Db.Transaction.insertTransfer'/'Db.Transaction.updateTransfer' enforce it
    -- again as defense in depth (AUDIT-08) — the sign of a transfer is
    -- decided entirely by which account is "from" and which is "to",
    -- never by the amount itself.
    TransferAmountMustBePositive
  | -- | AUDIT-45: a 'Domain.Algebra.PositiveCents' amount was zero or
    -- negative — the one error 'Domain.Algebra.mkPositiveCents' itself
    -- raises, shared by every one of its callers (a recurring rule's
    -- amount, a forecast event's amount, a move-money amount, ...).
    -- Previously hardcoded as a recurring-rule-specific error even for
    -- a forecast event or a move-money amount; a caller that needs its
    -- own more specific wording (e.g. 'Domain.Goal.mkCategoryGoal'’s
    -- own 'GoalTargetMustBePositive') maps this to that wording itself.
    AmountMustBePositive
  | -- | A 'Domain.Recurring.RecurringRule'’s expected billing day was
    -- outside [1,31]. The 'Int' is the rejected day.
    InvalidExpectedDay Int
  | -- | A 'Domain.Recurring.RecurringRule'’s anchor month didn't match
    -- its cadence: present (and outside [1,12]) for a monthly rule, or
    -- missing (or outside [1,12]) for a quarterly/annual one. The
    -- 'Maybe' 'Int' is the rejected value, as submitted.
    InvalidAnchorMonth (Maybe Int)
  | -- | A 'Domain.Recurring.RecurringRule' targeted a category that
    -- doesn't exist, or that's already archived — mirrors
    -- 'ArchivedCategoryGroup': an archived category is a dead end for
    -- new recurring rules too.
    ArchivedTargetCategory
  | -- | A write (a transfer leg, a categorized line, a spending
    -- transaction) named an 'Domain.Id.AccountId' that doesn't
    -- exist at all (AUDIT-22) — replaces the uncaught @UnknownAccount@
    -- IO exception 'Db.Transaction.requireAccount' used to throw
    -- (an unhandled @500@) with an ordinary, catchable 'Domain.Error.DomainError'.
    UnknownAccountId AccountId
  | -- | A write targeted an account that exists but is already
    -- archived (AUDIT-22) — e.g. a transfer whose "to"\/"from" account
    -- was archived between the create form being rendered and this
    -- request landing.
    ArchivedAccount
  | -- | A write targeted a category that exists but is already
    -- archived (AUDIT-22) — same idea as 'ArchivedAccount', for a
    -- categorized transaction's target.
    ArchivedCategory
  | -- | 'Db.Account.archiveAccountIfClean' rejected archiving an
    -- account whose balance isn't zero (AUDIT-22, atomic form of the
    -- check 'Api.Accounts.archiveAccountHandler' used to run as two
    -- separate, unlocked pool checkouts — DECISIONS.md §11).
    AccountHasNonZeroBalance
  | -- | 'Db.Account.archiveAccountIfClean' rejected archiving an
    -- account that still has a not-yet-'Domain.Types.Reconciled'
    -- transaction, even at a zero balance (AUDIT-22, same reasoning as
    -- 'AccountHasNonZeroBalance').
    AccountHasUnreconciledTransactions
  | -- | 'Db.Category.archiveCategoryGroupIfEmpty' rejected archiving a
    -- group that still has active (non-archived) categories in it
    -- (AUDIT-22, atomic form of the check
    -- 'Api.Categories.archiveCategoryGroupHandler' used to run as two
    -- separate, unlocked pool checkouts — DECISIONS.md §11).
    CategoryGroupHasActiveCategories
  | -- | 'Db.Budget.archiveCategoryIfClean' rejected archiving a category
    -- that an active (unarchived)
    -- 'Domain.Recurring.RecurringRule' still targets (AUDIT-34) — same
    -- reasoning as 'CategoryGroupHasActiveCategories': without this,
    -- 'Domain.Recurring.computeFundingPlan' already excludes such a
    -- rule from "Fund All Recurring" (it only ever pools active
    -- categories), so letting the category archive anyway would leave
    -- @\/recurring@ still counting the rule as 'Domain.Recurring.StatusDue'
    -- while the one-click funding button silently skips it.
    CategoryHasActiveRecurringRules
  | -- | 'Db.Budget.archiveCategoryIfClean' rejected archiving a category
    -- whose 'Domain.Budget.available' balance isn't zero in today's
    -- local month or any later one already on the books (Wave 3 audit
    -- follow-up, atomic form of the check
    -- 'Api.Categories.archiveCategoryHandler' used to run as two
    -- separate, unlocked pool checkouts — DECISIONS.md §11, AUDIT-04;
    -- same reasoning as 'AccountHasNonZeroBalance').
    CategoryHasNonZeroBalance
  | -- | 'Domain.Budget.planMoveMoney' rejected a
    -- 'Domain.Budget.MoveFromCategory' whose source category is the
    -- same as its target (Track UX Step UX-4's move-money loop) —
    -- moving money from a category to itself is a no-op at best and a
    -- confusing way to lose track of an assignment at worst.
    MoveRequiresDistinctCategories
  | -- | Track F's 'Domain.Projection.mkAccountGrowthRate' rejected an
    -- annual rate outside @[-5000, 5000]@ basis points (@+/-50.00%@) —
    -- the 'Data.Int.Int64' is the rejected rate, as submitted.
    InvalidGrowthRateBp Int64
  | -- | Track F's 'Domain.Projection.mkForecastEvent' rejected an
    -- @endDate@ strictly before its own @startDate@ — an event can
    -- never end before it begins.
    ForecastEventEndBeforeStart
  | -- | 'Db.Forecast.deleteScenario' rejected deleting the one scenario
    -- with @is_baseline = 1@ (Track F §4): every fresh database always
    -- has exactly one, and @\/forecast@ always needs it to resolve a
    -- missing or invalid @?scenario=@ to something that renders.
    CannotDeleteBaselineScenario
  | -- | 'Db.Forecast.insertScenario'\/'Db.Forecast.cloneScenario'
    -- targeted a scenario name that's already in use — @forecast_scenarios.name@
    -- is @UNIQUE@ (Track F §4), so two scenarios called e.g. "Buy a Car"
    -- would otherwise be indistinguishable in the scenario switcher.
    DuplicateScenarioName
  | -- | A write (an event insert, an account-rate or rule-override
    -- upsert) named a 'Domain.Id.ScenarioId' that doesn't exist, or
    -- that's already archived (TF1-03) — replaces an uncaught SQLite
    -- @FOREIGN KEY constraint failed@ error (an unhandled @500@ in
    -- Step F-2) with an ordinary, catchable 'Domain.Error.DomainError'.
    UnknownScenarioId ScenarioId
  | -- | 'Db.Forecast.upsertRuleOverride' targeted a
    -- 'Domain.Id.RecurringRuleId' that doesn't exist at all (TF1-03) —
    -- same reasoning as 'UnknownScenarioId'.
    UnknownRecurringRuleId RecurringRuleId
  | -- | Track G Step G-2's 'Domain.Import.Rules.mkPayeeRuleAction'
    -- rejected an @(action_kind, target_category_id, target_account_id)@
    -- combination that doesn't match migration @0008_payee_rules.sql@'s
    -- own @CHECK@ constraint (§3.1) — e.g. a @"category"@ action with no
    -- target category, or a target set for an @"inflow"@ action. Mirrors
    -- 'InvalidAnchorMonth': re-validated on the way back out of storage
    -- (defense in depth), even though the schema's own @CHECK@ should
    -- make this unreachable for a row this application wrote.
    InvalidPayeeRuleAction
  | -- | 'Db.PayeeRule.insertPayeeRule'\/'Db.PayeeRule.upsertPayeeRuleForPayeeTx'
    -- targeted a 'Domain.Import.Rules.ActionTransfer' account that
    -- doesn't exist, or that's already archived — the
    -- 'Domain.Id.AccountId' counterpart to 'ArchivedTargetCategory', for
    -- a payee rule's transfer target instead of a recurring rule's
    -- category target.
    ArchivedTargetAccount
  | -- | Track Settings SET-1's 'Domain.Settings.mkSurplusPolicy' got a
    -- @(tag, cap)@ pair migration @0009_user_settings.sql@'s own
    -- @CHECK@ already rules out — an unknown tag, a @cap_carry_at@ tag
    -- with no cap, or a non-@cap_carry_at@ tag carrying a stray one.
    InvalidSurplusPolicy
  | -- | 'Domain.Settings.mkSurplusPolicy' rejected a @cap_carry_at@
    -- cap below 'Domain.Types.zeroCents' (the spec's §3.1 "cap >=
    -- zeroCents" guard, enforced here so Step SET-2's rollover algebra
    -- never has to clamp a negative cap itself).
    SurplusCapMustBeNonNegative
  | -- | Track Settings SET-3's 'Domain.Goal.mkCategoryGoal' rejected a
    -- @target_cents@ that wasn't strictly positive — mirrors
    -- 'AmountMustBePositive' for a 'Domain.Goal.CategoryGoal'’s own
    -- target amount.
    GoalTargetMustBePositive
  | -- | Track Settings SET-3's 'Domain.Goal.mkCategoryGoal' got a
    -- @(goal_kind, target_year, target_month)@ combination
    -- migration @0011_category_goals.sql@'s own @CHECK@ already rules
    -- out — @target_year@\/@target_month@ present for anything other
    -- than @@target_by_month@@, or missing for it. Mirrors
    -- 'InvalidAnchorMonth': re-validated on the way back out of
    -- storage (defense in depth), even though the schema's own @CHECK@
    -- should make this unreachable for a row this application wrote.
    InvalidGoalTargetMonth
  | -- | AUDIT-39: 'Db.Category.insertCategory' targeted a
    -- 'Domain.Id.CategoryGroupId' that doesn't exist at all — distinct
    -- from 'ArchivedCategoryGroup' (which the group *does* exist but is
    -- archived), so the Api layer no longer needs its own unlocked
    -- pre-check against a separately-fetched group list just to tell
    -- the two apart for the user-facing message.
    UnknownCategoryGroupId CategoryGroupId
  | -- | AUDIT-39: 'Db.Assignment.setAssignmentIfActive'\/
    -- 'Db.Assignment.setAssignmentsBatchIfActive' targeted a 'Domain.Id.CategoryId'
    -- that doesn't exist at all — distinct from 'Domain.Error.ArchivedCategory'
    -- (which the category *does* exist but is archived), same
    -- reasoning as 'UnknownCategoryGroupId'.
    UnknownCategoryId CategoryId
  | -- | AUDIT-39: 'Db.Transaction.Edit.updateInflow'\/'Db.Transaction.updateSpending'
    -- moved a transaction onto a *different*, newly chosen account
    -- that's already archived (AUDIT-03.3's rule, now enforced inside
    -- the Db layer's own write transaction instead of an unlocked
    -- pre-check in "Api.Transactions") — an edit may keep an existing
    -- archived account, but never move onto a different one.
    MovesOntoArchivedAccount
  | -- | AUDIT-39: 'Db.Transaction.Edit.updateSpending' categorized a
    -- transaction against a *different*, newly chosen category that's
    -- already archived — the split-line counterpart to
    -- 'MovesOntoArchivedAccount'.
    MovesOntoArchivedCategory
  | -- | AUDIT-39: 'Db.Transaction.Edit.updateTransfer' moved either leg
    -- of a transfer onto a *different*, newly chosen account that's
    -- already archived — the transfer counterpart to
    -- 'MovesOntoArchivedAccount'.
    MovesOntoArchivedTransferAccount
  | -- | Track 9 Step API-3's 'Domain.Webhook.validateWebhookUrl' rejected
    -- a @target_url@ that wasn't @https://...@ or a loopback
    -- @http://127.0.0.1[:port]/...@\/@http://localhost[:port]/...@ — the
    -- one gate standing between an outbound webhook and SSRF against an
    -- arbitrary internal/cloud-metadata address (e.g.
    -- @http://169.254.169.254/...@), a blank/control-character/
    -- over-500-character URL, or a non-@http(s)@ scheme such as
    -- @file://@.
    InvalidWebhookUrl
  | -- | 'Db.Webhook.insertWebhook' rejected an empty @event_types@ set —
    -- a webhook that never fires for anything is never a legitimate one
    -- to create.
    WebhookRequiresAtLeastOneEventType
  | -- | 'Db.Webhook.insertWebhook' rejected a secret that wasn't exactly
    -- 64 lowercase hex characters (migration
    -- @0002_api_tokens_and_webhooks.sql@'s own @CHECK (length(secret_hex) = 64)@)
    -- — defense in depth: every secret this application itself
    -- generates already satisfies this, by construction.
    InvalidWebhookSecret
  | -- | AUDIT-42: an account's IBAN field was filled in but isn't a
    -- usable IBAN ('Domain.Iban.mkIban') — rejected rather than
    -- silently stored as "no IBAN", which would quietly disable
    -- statement auto-matching over a typo.
    InvalidIban
  | -- | AUDIT-42: another account (archived ones included, exactly like
    -- the @idx_accounts_iban@ unique index) already owns this IBAN —
    -- replaces that index's uncaught 'Database.SQLite.Simple.SQLError'
    -- (an unhandled @500@).
    DuplicateIban Iban
  | -- | AUDIT-42: a raw 'Day' from outside (@\/api\/v1@, @--mcp@, an
    -- archive) fell outside @[1900, 2200]@, the range every
    -- 'Domain.Calendar.YearMonth' is already confined to.
    DateOutOfRange Day
  | -- | AUDIT-45: 'Db.Transaction.Edit.reconcileAccountIfMatches' found
    -- the account's own 'Domain.Budget.clearedBalance' doesn't match
    -- the statement balance the caller asserted — the first 'Cents' is
    -- that actual cleared balance, the second is the statement balance
    -- the caller entered, so "doesn't match" can name both. Replaces
    -- the former nested @Either DomainError (Either Cents ())@ return
    -- shape with one flat 'Either'.
    ReconcileBalanceMismatch Cents Cents
  | -- | AUDIT-47: 'Db.ApiToken.insertApiToken' rejected an empty
    -- @scopes@ set — a token that can do nothing is never a legitimate
    -- one to create (mirrors 'WebhookRequiresAtLeastOneEventType').
    ApiTokenRequiresAtLeastOneScope
  | -- | AUDIT-47: 'Db.ApiToken.insertApiToken' rejected a token hash
    -- that wasn't exactly 64 hex characters (migration
    -- @0002_api_tokens_and_webhooks.sql@'s own
    -- @CHECK (length(token_sha256) = 64)@) — defense in depth: every
    -- hash this application itself computes ('Domain.ApiToken.hashToken')
    -- already satisfies this, by construction (mirrors 'InvalidWebhookSecret').
    InvalidApiTokenHash
  deriving stock (Eq, Show)
