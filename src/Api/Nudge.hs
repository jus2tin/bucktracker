-- | The Contextual Overspending Nudge's shared computation (Track UX
-- Step UX-4), extracted out of 'Api.Transactions'\/'Api.Import' (Wave
-- MOD-3): both pages used to carry their own copy of "which of these
-- touched categories are still active and now overspent, worst
-- shortfall first" — 'overspentAmong' is the one place that logic
-- lives now, and 'overspendingBannerFor' is the one place it gets
-- rendered straight into 'Api.View.Nudge.overspendingNudgeBanner'.
module Api.Nudge
  ( overspentAmong
  , overspendingBannerFor
  ) where

import Data.List (nub, sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Lucid (Html)

import Api.Middleware (CsrfToken)
import Api.View.Nudge (overspendingNudgeBanner)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Types (Cents, CategoryId, YearMonth, zeroCents)

-- | Which of @cids@ are still active and now have a negative
-- 'Domain.Budget.available' balance in @budget@ — worst shortfall
-- first (a plain ascending 'sortOn' over 'available' already puts the
-- most negative, i.e. the largest overspend, first). 'nub' guards
-- against a split that categorizes the same category twice in one
-- submission, or a batch import touching it on more than one row.
overspentAmong :: [CategoryId] -> [Category] -> MonthlyBudget -> [(Category, Cents)]
overspentAmong cids categories budget =
  sortOn
    snd
    [ (cat, available cm)
    | cid <- nub cids
    , cat <- mapMaybe (\c -> if c.id == cid then Just c else Nothing) categories
    , not (isArchivedCategory cat)
    , cm <- mapMaybe (\m -> if m.categoryId == cid then Just m else Nothing) budget.categoryMonths
    , available cm < zeroCents
    ]

-- | 'overspentAmong' for @ym@'s own 'MonthlyBudget' out of an
-- already-folded history ('Db.Budget.loadBudgetHistory'), rendered
-- straight into 'Api.View.Nudge.overspendingNudgeBanner' — the one
-- call both 'Api.Transactions.overspendingNudgeFor' and
-- 'Api.Import.nudgeBannerForTouchedMonth' now make.
overspendingBannerFor :: CsrfToken -> Text -> [CategoryId] -> [Category] -> [MonthlyBudget] -> YearMonth -> Html ()
overspendingBannerFor csrf returnTo cids categories budgets ym =
  overspendingNudgeBanner csrf ym returnTo categories viewedBudget (overspentAmong cids categories viewedBudget)
  where
    viewedBudget = budgetFor ym budgets
