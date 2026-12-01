-- | Routes and handlers for the monthly budget page: keep thin, HTTP
-- translation only (CLAUDE.md "Architecture") — the real logic already
-- lives in 'Db.Assignment'/'Domain.Budget', and all Lucid rendering
-- lives in 'Api.View.Budget' (AUDIT-28).
--
-- Shows whichever month @?month=YYYY-MM@ names (defaulting to today's
-- *local* calendar month, not UTC — see 'Api.Monad.localToday', Track A
-- Step 5, S-4), with its carry-in (both per-category and Ready to
-- Assign) folded forward from every earlier month with any activity via
-- 'Db.Budget.loadBudgetHistory'\/'Domain.Budget.rolloverMonths', instead
-- of always starting at 'zeroCents' (DECISIONS.md §8, H-5).
module Api.Budget
  ( BudgetApi
  , budgetServer
  ) where

import Data.List (find)
import Data.Text (Text)
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistMaybe)
import Api.Monad (AppM, ConnM, askCsrfToken, db, dbE, resolveViewedMonth, runConnMutation, withConnEnv)
import Api.Money (parseSignedEuros)
import Api.View.Budget (budgetContent)
import Api.View.Common (pageOrFragmentWithStrip)
import qualified Db.Assignment as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Domain.Budget (MonthlyBudget (..), budgetFor)
import Domain.Category (isArchivedCategory)
import Domain.Types (CategoryId (CategoryId), YearMonth)
import Domain.Parse (parseStrictInt64)
import Web.FormUrlEncoded (FromForm)

type BudgetApi =
  "budget" :> QueryParam "month" Text :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "assign" :> ReqBody '[FormUrlEncoded] NewAssignmentForm :> Post '[HTML] (Html ())

-- | Field names must match the @name@ attributes of
-- 'Api.View.Budget.assignedCell' — 'FromForm' parses by field name.
-- @assignMonth@ (a hidden field) carries whichever month is currently
-- being viewed, so assigning while browsing a past or future month
-- doesn't silently jump the page back to the current one.
data NewAssignmentForm = NewAssignmentForm
  { assignCategoryId :: Text
  , assignAmount     :: Text
  , assignMonth      :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

budgetServer :: ServerT BudgetApi AppM
budgetServer = listBudgetHandler :<|> assignHandler

-- | Exactly one pool checkout per request (Track B §1.4): every read
-- this handler needs — resolving @?month=@ touches no database at all,
-- and 'renderFragment' folds its own several reads into one
-- 'Db.Budget.loadBudgetHistory' — happens on the single 'Db.Handle.DbConn'
-- 'withConnEnv' borrows here, never a second checkout partway through.
listBudgetHandler :: Maybe Text -> AppM (Html ())
listBudgetHandler monthParam = do
  ym <- resolveViewedMonth monthParam
  withConnEnv (renderFragment Nothing ym Nothing)

-- | Every mutating handler's single entry point (AUDIT-28) — same
-- shape as 'Api.Accounts.renderOutcome', parameterized over the
-- already-resolved @ym@ so an error re-render still shows whichever
-- month the form was actually submitted against.
renderOutcome :: Maybe Text -> YearMonth -> Either Text () -> ConnM (Html ())
renderOutcome hx ym (Left msg) = renderFragment hx ym (Just msg)
renderOutcome hx ym (Right ()) = renderFragment hx ym Nothing

-- | Assigning is signed on purpose (DECISIONS.md §12, Architect review
-- S-2): once money has rolled over into a category from a previous
-- month, the only way to move it back to Ready to Assign is setting
-- this month's assigned amount *negative* (e.g. @-50.00@ against a
-- carried-in €50) — 'Domain.Budget.available' already handles that
-- arithmetic correctly, the old unsigned-only parser was the only
-- thing stopping it from ever being reachable.
assignHandler :: Maybe Text -> NewAssignmentForm -> AppM (Html ())
assignHandler hx form = do
  ym <- resolveViewedMonth (Just (assignMonth form))
  runConnMutation (renderOutcome hx ym) $ do
    cid <- hoistMaybe "Unknown category." (parseCategoryId (assignCategoryId form))
    amt <- hoistMaybe "Invalid amount." (parseSignedEuros (assignAmount form))
    categories <- db Db.listCategories
    cat <- hoistMaybe "Unknown category." (find ((== cid) . (.id)) categories)
    ensure "Cannot assign money to an archived category." (not (isArchivedCategory cat))
    dbE domainErrorText (\conn -> Db.setAssignmentIfActive conn cid ym amt)

-- | Every handler renders back through this, on the one checked-out
-- 'Db.Handle.DbConn'. A plain (non-HTMX) request gets a full page
-- back — the progressive-enhancement fallback for when HTMX didn't
-- load — an HTMX request gets just the @#budget-content@ fragment
-- it's about to swap in (hx-swap="outerHTML"); see
-- 'Api.View.Common.pageOrFragmentWithStrip'. 'Db.Budget.loadBudgetHistory'
-- wraps its several reads in one read snapshot (Track B §1.4) so they
-- all see the same point-in-time view of the ledger, instead of each
-- potentially racing a write landing on a different connection in
-- between; the Accounts Strip's own snapshot is a second, separate
-- read against that same checked-out connection.
renderFragment :: Maybe Text -> YearMonth -> Maybe Text -> ConnM (Html ())
renderFragment hx ym err = do
  csrf <- askCsrfToken
  (_accounts, groups, categories, budgets, _txs) <- db (`Db.loadBudgetHistory` ym)
  stripItems <- db Db.loadAccountsStripSnapshot
  let viewedBudget = budgetFor ym budgets
  pure
    ( pageOrFragmentWithStrip
        csrf
        hx
        "Budget"
        stripItems
        (budgetContent csrf err ym groups categories viewedBudget.categoryMonths viewedBudget.readyToAssign)
    )

-- | Parses a decimal id out of an HTML @\<select\>@'s value, total and
-- without 'Prelude.read' (CLAUDE.md "Total functions only").
parseCategoryId :: Text -> Maybe CategoryId
parseCategoryId t = CategoryId <$> parseStrictInt64 1 maxBound t
