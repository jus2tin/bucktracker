-- | The Contextual Overspending Nudge's shared computation (Track UX
-- Step UX-4), extracted out of 'Api.Transactions'\/'Api.Import' (Wave
-- MOD-3): both pages used to carry their own copy of "which of these
-- touched categories are still active and now overspent, worst
-- shortfall first" — 'Domain.Budget.overspentAmong' is the one place
-- that logic lives now (shared with the webhooks since AUDIT-44), and
-- 'overspendingBannerFor' is the one place a batch's result gets
-- rendered straight into 'Api.View.Nudge.overspendingNudgeBanner'.
module Api.Nudge
  ( overspendingBannerFor
  ) where

import Lucid (Html)

import Api.Middleware (CsrfToken)
import Api.View.Common (ReturnTarget)
import Api.View.Nudge (overspendingNudgeBanner)
import Domain.Budget (MonthlyBudget, budgetFor, overspentAmong)
import Domain.Category (Category)
import Domain.Settings (NumberLocale)
import Domain.Types (CategoryId, YearMonth)

-- | 'overspentAmong' for @ym@'s own 'MonthlyBudget' out of an
-- already-folded history ('Db.Budget.loadBudgetHistory'), rendered
-- straight into 'Api.View.Nudge.overspendingNudgeBanner'.
overspendingBannerFor :: NumberLocale -> CsrfToken -> ReturnTarget -> [CategoryId] -> [Category] -> [MonthlyBudget] -> YearMonth -> Html ()
overspendingBannerFor locale csrf returnTarget cids categories budgets ym =
  overspendingNudgeBanner locale csrf ym returnTarget categories viewedBudget (overspentAmong cids categories viewedBudget)
  where
    viewedBudget = budgetFor ym budgets
