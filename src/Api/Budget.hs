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
--
-- Track UX Step UX-3 folds category\/group management directly into
-- this page (@budget\/groups@\/@budget\/categories@ and friends,
-- mirroring 'Db.Category''s own rename\/reorder\/archive\/unarchive —
-- 'Api.Categories' stays mounted separately for compatibility, see its
-- own module header) and the payday allocation loop ("Copy Last
-- Month"\/"Fund Recurring", 'Api.View.Budget.rtaBar'). Every mutation
-- here carries its own hidden @returnMonth@-shaped field (the exact
-- name varies per form — see each form's own Haddock) so acting on a
-- past\/future viewed month never silently jumps the page back to the
-- current one, the same convention 'NewAssignmentForm' already used.
module Api.Budget
  ( BudgetApi
  , budgetServer
  ) where

import qualified Data.Map.Strict as Map
import Data.Bifunctor (first)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistMaybe)
import Api.Monad (AppM, ConnM, askCsrfToken, db, dbE, localToday, resolveViewedMonth, runConnMutation, withConnEnv)
import Api.Money (parsePositiveEuros, parseSignedEuros)
import Api.View.Budget (budgetContent)
import Api.View.Common (pageOrFragmentWithStrip)
import qualified Db.Assignment as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Recurring as Db
import qualified Db.Transaction as Db
import Domain.Budget (MonthlyBudget (..), MoveSource (..), budgetFor, copyAssignmentsFromPreviousMonth)
import Domain.Category (ReorderDirection (MoveDown, MoveUp), isArchivedCategory)
import Domain.Error (DomainError (EmptyName))
import Domain.Recurring (FundMode (FundAll))
import Domain.Types (CategoryGroupId (CategoryGroupId), CategoryId (CategoryId), PositiveCents, YearMonth, dayToYearMonth, mkPositiveCents)
import Domain.Parse (parseStrictInt64)
import Web.FormUrlEncoded (FromForm)

type BudgetApi =
  "budget" :> QueryParam "month" Text :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "assign" :> ReqBody '[FormUrlEncoded] NewAssignmentForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "groups" :> ReqBody '[FormUrlEncoded] NewCategoryGroupForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "groups" :> Capture "id" CategoryGroupId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "groups" :> Capture "id" CategoryGroupId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "groups" :> Capture "id" CategoryGroupId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "groups" :> Capture "id" CategoryGroupId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "categories" :> ReqBody '[FormUrlEncoded] NewBudgetCategoryForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "categories" :> Capture "id" CategoryId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "categories" :> Capture "id" CategoryId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "categories" :> Capture "id" CategoryId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "categories" :> Capture "id" CategoryId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "copy-previous" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "fund-recurring" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "budget" :> "move" :> ReqBody '[FormUrlEncoded] MoveMoneyForm :> Post '[HTML] (Html ())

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

-- | Field names must match 'Api.View.Budget.newGroupForm' — every
-- form type below has its own, uniquely-prefixed @*ReturnMonth@ field
-- (no 'DuplicateRecordFields' in this module, see
-- 'Api.Transactions'\'s own module header for the same reasoning).
data NewCategoryGroupForm = NewCategoryGroupForm
  { groupName        :: Text
  , groupReturnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Budget.newCategoryForm'.
data NewBudgetCategoryForm = NewBudgetCategoryForm
  { newCategoryName        :: Text
  , newCategoryGroupId     :: Text
  , newCategoryReturnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Shared by both @budget\/groups\/:id\/rename@ and
-- @budget\/categories\/:id\/rename@ — field names must match
-- 'Api.View.Budget.renameToggle'.
data RenameForm = RenameForm
  { renameName       :: Text
  , renameReturnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Shared by both @budget\/groups\/:id\/reorder@ and
-- @budget\/categories\/:id\/reorder@ — field names must match
-- 'Api.View.Budget.reorderForm'. @reorderDirection@ is @"up"@\/@"down"@,
-- parsed by 'parseReorderDirection'.
data ReorderForm = ReorderForm
  { reorderDirection   :: Text
  , reorderReturnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Shared by every mutation here that needs no field of its own
-- besides the viewed month to preserve: group\/category archive\/
-- unarchive, "Copy Last Month", "Fund Recurring".
newtype MonthContextForm = MonthContextForm
  { returnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Budget.coverDrawer' (Track UX
-- Step UX-4). @moveFrom@ is @"rta"@ or @"category:<id>"@, parsed by
-- 'parseMoveSource'. @moveReturnTo@ is optional and allowlisted by
-- 'moveMoneyHandler': only @Just "/transactions"@ triggers a redirect
-- back there, anything else (including 'Nothing', the \/budget inline
-- trigger's own case) just re-renders @#budget-content@ in place.
data MoveMoneyForm = MoveMoneyForm
  { moveMonth        :: Text
  , moveFrom         :: Text
  , moveToCategoryId :: Text
  , moveAmount       :: Text
  , moveReturnTo     :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

budgetServer :: ServerT BudgetApi AppM
budgetServer =
  listBudgetHandler
    :<|> assignHandler
    :<|> createCategoryGroupHandler
    :<|> renameCategoryGroupHandler
    :<|> reorderCategoryGroupHandler
    :<|> archiveCategoryGroupHandler
    :<|> unarchiveCategoryGroupHandler
    :<|> createBudgetCategoryHandler
    :<|> renameBudgetCategoryHandler
    :<|> reorderBudgetCategoryHandler
    :<|> archiveBudgetCategoryHandler
    :<|> unarchiveBudgetCategoryHandler
    :<|> copyPreviousHandler
    :<|> fundRecurringHandler
    :<|> moveMoneyHandler

-- | Exactly one pool checkout per request (Track B §1.4): every read
-- this handler needs — resolving @?month=@ touches no database at all,
-- and 'renderFragment' folds its own several reads into one
-- 'Db.Budget.loadBudgetHistory' — happens on the single 'Db.Handle.DbConn'
-- 'withConnEnv' borrows here, never a second checkout partway through.
listBudgetHandler :: Maybe Text -> AppM (Html ())
listBudgetHandler monthParam = do
  ym <- resolveViewedMonth monthParam
  withConnEnv (renderFragment Nothing ym Nothing Nothing)

-- | Every mutating handler's single entry point (AUDIT-28) — same
-- shape as 'Api.Accounts.renderOutcome', parameterized over the
-- already-resolved @ym@ so an error re-render still shows whichever
-- month the form was actually submitted against. @Right@ carries an
-- optional success message ('Api.Accounts.renderOutcome'\'s own
-- shape) — 'Nothing' for an ordinary mutation, @Just "Funded N..."@
-- for 'copyPreviousHandler'\/'fundRecurringHandler'.
renderOutcome :: Maybe Text -> YearMonth -> Either Text (Maybe Text) -> ConnM (Html ())
renderOutcome hx ym (Left msg) = renderFragment hx ym (Just msg) Nothing
renderOutcome hx ym (Right successMsg) = renderFragment hx ym Nothing successMsg

-- | "Name must not be empty." — see 'Api.Accounts.accountErrorText'\/
-- 'Api.Categories.categoryErrorText' (same reasoning: every
-- constructor's @kind@ argument is lower-case and meant for
-- mid-sentence use, not as this message's subject).
categoryErrorText :: DomainError -> Text
categoryErrorText (EmptyName kind) = kind <> " must not be empty."
categoryErrorText err = domainErrorText err

-- | @"up"@\/@"down"@ — see 'ReorderForm'.
parseReorderDirection :: Text -> Maybe ReorderDirection
parseReorderDirection "up"   = Just MoveUp
parseReorderDirection "down" = Just MoveDown
parseReorderDirection _      = Nothing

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
    _ <- dbE domainErrorText (\conn -> Db.setAssignmentIfActive conn cid ym amt)
    pure Nothing

createCategoryGroupHandler :: Maybe Text -> NewCategoryGroupForm -> AppM (Html ())
createCategoryGroupHandler hx form = do
  ym <- resolveViewedMonth (Just form.groupReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE categoryErrorText (\conn -> Db.insertCategoryGroup conn form.groupName)
    pure Nothing

renameCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> RenameForm -> AppM (Html ())
renameCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.renameReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE categoryErrorText (\conn -> Db.renameCategoryGroup conn gid form.renameName)
    pure Nothing

reorderCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> ReorderForm -> AppM (Html ())
reorderCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.reorderReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    dir <- hoistMaybe "Invalid reorder direction." (parseReorderDirection form.reorderDirection)
    db (\conn -> Db.reorderCategoryGroup conn gid dir)
    pure Nothing

-- | Blocks archiving a group that still has active (non-archived)
-- categories in it — see 'Api.Categories.archiveCategoryGroupHandler'
-- for the full reasoning; this is the same guard, just reachable from
-- @\/budget@ too now.
archiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> MonthContextForm -> AppM (Html ())
archiveCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE categoryErrorText (`Db.archiveCategoryGroupIfEmpty` gid)
    pure Nothing

unarchiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> MonthContextForm -> AppM (Html ())
unarchiveCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    db (`Db.unarchiveCategoryGroup` gid)
    pure Nothing

createBudgetCategoryHandler :: Maybe Text -> NewBudgetCategoryForm -> AppM (Html ())
createBudgetCategoryHandler hx form = do
  ym <- resolveViewedMonth (Just form.newCategoryReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    gid <- hoistMaybe "Unknown category group." (parseCategoryGroupId form.newCategoryGroupId)
    groups <- db Db.listCategoryGroups
    ensure "Unknown category group." (any ((== gid) . (.id)) groups)
    _ <- dbE categoryErrorText (\conn -> Db.insertCategory conn gid form.newCategoryName)
    pure Nothing

renameBudgetCategoryHandler :: Maybe Text -> CategoryId -> RenameForm -> AppM (Html ())
renameBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.renameReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE categoryErrorText (\conn -> Db.renameCategory conn cid form.renameName)
    pure Nothing

reorderBudgetCategoryHandler :: Maybe Text -> CategoryId -> ReorderForm -> AppM (Html ())
reorderBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.reorderReturnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    dir <- hoistMaybe "Invalid reorder direction." (parseReorderDirection form.reorderDirection)
    db (\conn -> Db.reorderCategory conn cid dir)
    pure Nothing

-- | Blocks archiving a category with a non-zero balance now or in a
-- later month, or one an active recurring rule still targets — see
-- 'Api.Categories.archiveCategoryHandler' for the full reasoning; same
-- guard, now also reachable from @\/budget@ directly.
archiveBudgetCategoryHandler :: Maybe Text -> CategoryId -> MonthContextForm -> AppM (Html ())
archiveBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    today <- localToday
    _ <- dbE categoryErrorText (\conn -> Db.archiveCategoryIfClean conn (dayToYearMonth today) cid)
    pure Nothing

unarchiveBudgetCategoryHandler :: Maybe Text -> CategoryId -> MonthContextForm -> AppM (Html ())
unarchiveBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    db (`Db.unarchiveCategory` cid)
    pure Nothing

-- | "Copy Last Month" (Track UX Step UX-3): 'Domain.Budget.copyAssignmentsFromPreviousMonth'
-- picks which categories qualify (purely), 'Db.Assignment.setAssignmentsBatchIfActive'
-- writes all of them in one atomic batch.
copyPreviousHandler :: Maybe Text -> MonthContextForm -> AppM (Html ())
copyPreviousHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    categories <- db Db.listCategories
    assignments <- db Db.listAllAssignments
    let toCopy = Map.toList (copyAssignmentsFromPreviousMonth ym categories assignments)
    n <- dbE domainErrorText (\conn -> Db.setAssignmentsBatchIfActive conn ym toCopy)
    pure (Just ("Copied " <> Text.pack (show n) <> " categories from last month."))

-- | "Fund Recurring" (Track UX Step UX-3): one click funds every
-- recurring rule's full required amount this month, fixed or not
-- ('Domain.Recurring.FundAll') — 'Api.Recurring' already offers the
-- same action from its own page; this is the same
-- 'Db.Recurring.applyFundingPlan' write, reachable from @\/budget@ too.
fundRecurringHandler :: Maybe Text -> MonthContextForm -> AppM (Html ())
fundRecurringHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    n <- db (\conn -> Db.applyFundingPlan conn ym FundAll)
    pure (Just ("Funded " <> Text.pack (show n) <> " recurring categories."))

-- | @"rta"@ -> straight out of Ready to Assign; @"category:<id>"@ ->
-- out of that category's own current-month assignment — see
-- 'Domain.Budget.MoveSource'.
parseMoveSource :: Text -> Maybe MoveSource
parseMoveSource "rta" = Just MoveFromReadyToAssign
parseMoveSource t = MoveFromCategory <$> (Text.stripPrefix "category:" t >>= parseCategoryId)

-- | Parses\/validates every field of a 'MoveMoneyForm' in one place
-- (Track UX Step UX-4) — a plain 'Either' chain, same shape as
-- 'Api.Recurring.parseRecurringForm', since 'moveMoneyHandler' needs
-- this *before* deciding whether to redirect, not inside an 'ActionM'
-- that always re-renders @#budget-content@ on error.
validateMoveForm :: MoveMoneyForm -> Either Text (MoveSource, CategoryId, PositiveCents)
validateMoveForm form = do
  source <- maybe (Left "Invalid move source.") Right (parseMoveSource form.moveFrom)
  targetCid <- maybe (Left "Unknown category.") Right (parseCategoryId form.moveToCategoryId)
  amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros form.moveAmount)
  posAmt <- first domainErrorText (mkPositiveCents amt)
  pure (source, targetCid, posAmt)

-- | A plain HTTP redirect — see 'Api.Recurring.redirectTo' (duplicated
-- here rather than shared, same reasoning 'Api.Recurring''s own module
-- header gives for a small, self-contained helper).
redirectTo :: Text -> ServerError
redirectTo location = err303 {errHeaders = [("Location", TextEncoding.encodeUtf8 location)]}

-- | "Cover from another category" \/ "Move to category"
-- (Track UX Step UX-4, 'Domain.Budget.planMoveMoney'\/
-- 'Db.Assignment.moveAssignment'). Unlike every other mutation on this
-- page, a successful move's re-render depends on @moveReturnTo@
-- (allowlisted to exactly @Just "/transactions"@, the one other page
-- this drawer can be opened from — anything else, including
-- 'Nothing', falls back to @#budget-content@): a bare
-- 'Api.Monad.ConnM' has no 'Control.Monad.Except.MonadError' instance
-- to redirect from, so 'runMove' decides *within* the one
-- 'withConnEnv' checkout (Track B §1.4 — one pool checkout per
-- request) whether a redirect is even called for, returning
-- @Right Nothing@ when it is (handled by 'throwError'\/'redirectTo'
-- back in 'AppM', the only layer that can actually redirect) or
-- @Right (Just html)@ with the already-rendered @#budget-content@
-- fragment — rendered on that *same* connection — otherwise. An error
-- always renders @#budget-content@ in place, never a redirect.
moveMoneyHandler :: Maybe Text -> MoveMoneyForm -> AppM (Html ())
moveMoneyHandler hx form = do
  ym <- resolveViewedMonth (Just form.moveMonth)
  outcome <- withConnEnv (runMove ym)
  case outcome of
    Left html -> pure html
    Right Nothing -> throwError (redirectTo "/transactions")
    Right (Just html) -> pure html
  where
    runMove ym = case validateMoveForm form of
      Left msg -> Left <$> renderFragment hx ym (Just msg) Nothing
      Right (source, targetCid, posAmt) -> do
        result <- db (\conn -> Db.moveAssignment conn ym source targetCid posAmt)
        case result of
          Left domainErr -> Left <$> renderFragment hx ym (Just (domainErrorText domainErr)) Nothing
          Right ()
            | form.moveReturnTo == Just "/transactions" -> pure (Right Nothing)
            | otherwise -> Right . Just <$> renderFragment hx ym Nothing Nothing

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
renderFragment :: Maybe Text -> YearMonth -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx ym err successMsg = do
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
        (budgetContent csrf err successMsg ym groups categories viewedBudget.categoryMonths viewedBudget.readyToAssign)
    )

-- | Parses a decimal id out of an HTML @\<select\>@'s value, total and
-- without 'Prelude.read' (CLAUDE.md "Total functions only").
parseCategoryId :: Text -> Maybe CategoryId
parseCategoryId t = CategoryId <$> parseStrictInt64 1 maxBound t

parseCategoryGroupId :: Text -> Maybe CategoryGroupId
parseCategoryGroupId t = CategoryGroupId <$> parseStrictInt64 1 maxBound t
