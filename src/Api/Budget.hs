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
-- here carries its own hidden @returnMonth@ field (MOD-3b: one shared
-- name across every form via 'DuplicateRecordFields', not a
-- per-form-prefixed synonym) so acting on a past\/future viewed month
-- never silently jumps the page back to the current one.
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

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
import Api.Form (ensure, hoistEither, hoistMaybe, parsePositiveCategoryGroupId, parsePositiveCategoryId, parseSurplusPolicyFields)
import Api.Monad (AppM, ConnM, askAssetManifest, askCsrfToken, db, dbE, localToday, resolveViewedMonth, runConnMutation, withConnEnv)
import Domain.Money (centsToEuroText, parsePositiveEuros, parseSignedEuros)
import Api.View.Budget (BudgetPageView (..), budgetContent)
import Api.View.Common (pageOrFragmentWithStrip)
import qualified Db.Assignment as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Goal as Db
import qualified Db.Recurring as Db
import qualified Db.Settings as Db
import Domain.Account (buildAccountsStrip)
import Domain.Budget
  ( CategoryMonth (..)
  , CopyAssignmentMode (FillEmptyOnly, OverwriteAllActive)
  , CoverOverspentPlan (..)
  , MonthlyBudget (..)
  , MoveSource (..)
  , budgetFor
  , carriedDebtTotal
  , copyAssignmentsFromPreviousMonth
  , coverOverspentPlan
  , savingsGroupParity
  )
import Domain.Category (ReorderDirection (MoveDown, MoveUp), isArchivedCategory, isArchivedGroup)
import Domain.Goal (CategoryGoal, GoalKind (TargetByMonth), fundUnderfundedGoals, goalKindFromText, mkCategoryGoal)
import Domain.Parse (parseStrictInt)
import Domain.Recurring (FundMode (FundAll))
import Domain.Settings
  ( OverspendPolicy
  , SurplusPolicy
  , UserSettings (..)
  , overspendPolicyFromText
  )
import Domain.Types (CategoryGroupId, CategoryId, PositiveCents, YearMonth, dayToYearMonth, mkPositiveCents, negateCents, zeroCents)
import Web.FormUrlEncoded (FromForm)

-- | @NamedRoutes@ (MOD-3b): every branch below used to repeat
-- @"budget" :>@ for itself; here it's written once, at 'BudgetApi'
-- itself, and every field name below both documents what the branch
-- is for and derives a safe internal route link via
-- 'Servant.API.Generic.fieldLink' (unused today, but no longer blocked
-- by 15 anonymous @:\<|>@ branches).
data BudgetRoutes mode = BudgetRoutes
  { list :: mode :- QueryParam "month" Text :> Get '[HTML] (Html ())
  , assign :: mode :- Header "HX-Request" Text :> "assign" :> ReqBody '[FormUrlEncoded] NewAssignmentForm :> Post '[HTML] (Html ())
  , createGroup :: mode :- Header "HX-Request" Text :> "groups" :> ReqBody '[FormUrlEncoded] NewCategoryGroupForm :> Post '[HTML] (Html ())
  , renameGroup :: mode :- Header "HX-Request" Text :> "groups" :> Capture "id" CategoryGroupId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())
  , reorderGroup :: mode :- Header "HX-Request" Text :> "groups" :> Capture "id" CategoryGroupId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())
  , archiveGroup :: mode :- Header "HX-Request" Text :> "groups" :> Capture "id" CategoryGroupId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , unarchiveGroup :: mode :- Header "HX-Request" Text :> "groups" :> Capture "id" CategoryGroupId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , createCategory :: mode :- Header "HX-Request" Text :> "categories" :> ReqBody '[FormUrlEncoded] NewBudgetCategoryForm :> Post '[HTML] (Html ())
  , renameCategory :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())
  , reorderCategory :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())
  , archiveCategory :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , unarchiveCategory :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , categoryPolicy :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "policy" :> ReqBody '[FormUrlEncoded] CategoryPolicyForm :> Post '[HTML] (Html ())
  , categoryGoal :: mode :- Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "goal" :> ReqBody '[FormUrlEncoded] CategoryGoalForm :> Post '[HTML] (Html ())
  , copyPrevious :: mode :- Header "HX-Request" Text :> "copy-previous" :> ReqBody '[FormUrlEncoded] CopyPreviousForm :> Post '[HTML] (Html ())
  , coverOverspent :: mode :- Header "HX-Request" Text :> "cover-overspent" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , fundRecurring :: mode :- Header "HX-Request" Text :> "fund-recurring" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , fundUnderfunded :: mode :- Header "HX-Request" Text :> "fund-underfunded" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())
  , moveMoney :: mode :- Header "HX-Request" Text :> "move" :> ReqBody '[FormUrlEncoded] MoveMoneyForm :> Post '[HTML] (Html ())
  }
  deriving stock (Generic)

type BudgetApi = "budget" :> NamedRoutes BudgetRoutes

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

-- | Field names must match 'Api.View.Budget.newGroupForm'. @returnMonth@
-- (MOD-3b: shared, via 'DuplicateRecordFields', by every form below
-- that needs one) carries whichever month the page was viewing when
-- submitted.
data NewCategoryGroupForm = NewCategoryGroupForm
  { groupName  :: Text
  , returnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Budget.newCategoryForm'.
data NewBudgetCategoryForm = NewBudgetCategoryForm
  { newCategoryName    :: Text
  , newCategoryGroupId :: Text
  , returnMonth         :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Shared by both @budget\/groups\/:id\/rename@ and
-- @budget\/categories\/:id\/rename@ — field names must match
-- 'Api.View.Budget.renameToggle'.
data RenameForm = RenameForm
  { renameName  :: Text
  , returnMonth :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Shared by both @budget\/groups\/:id\/reorder@ and
-- @budget\/categories\/:id\/reorder@ — field names must match
-- 'Api.View.Budget.reorderForm'. @reorderDirection@ is @"up"@\/@"down"@,
-- parsed by 'parseReorderDirection'.
data ReorderForm = ReorderForm
  { reorderDirection :: Text
  , returnMonth       :: Text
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

-- | Field names must match 'Api.View.Budget.categoryPolicyToggle'
-- (Step SET-2). @policyOverspend@\/@policySurplus@ are each either
-- @""@ (no override — fall back to the user's own
-- 'Domain.Settings.UserSettings' default) or one of
-- 'Domain.Settings.overspendPolicyFromText'\/'Domain.Settings.mkSurplusPolicy''s
-- own tags; @policySurplusCap@ is only read back when @policySurplus@
-- is exactly @"cap_carry_at"@ — see 'parseCategoryPolicyForm'.
data CategoryPolicyForm = CategoryPolicyForm
  { policyOverspend  :: Text
  , policySurplus    :: Text
  , policySurplusCap :: Text
  , returnMonth      :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Budget.goalToggle' (Step SET-3).
-- @formGoalKind@ is @""@ (clear any existing goal) or one of
-- 'Domain.Goal.goalKindFromText''s own tags; @formGoalYear@\/
-- @formGoalMonth@ are only read back when @formGoalKind@ is exactly
-- @"target_by_month"@ — see 'parseCategoryGoalForm'. Field names are
-- prefixed (unlike most forms on this page) specifically so they never
-- collide with 'Domain.Goal''s own top-level @goalKind@\/@goalTarget@\/
-- @goalTargetMonth@ accessors, which this module also imports.
data CategoryGoalForm = CategoryGoalForm
  { formGoalKind  :: Text
  , formGoalTarget :: Text
  , formGoalYear  :: Maybe Text
  , formGoalMonth :: Maybe Text
  , returnMonth   :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Budget.copyPreviousForm'\/
-- 'Api.View.Budget.copyPreviousOverwriteForm' (Track G Step G-3).
-- @copyMode@ is @Nothing@ or anything other than @"overwrite"@ for
-- 'FillEmptyOnly' (the original Track UX Step UX-3 button, still the
-- default), and exactly @Just "overwrite"@ for 'OverwriteAllActive' —
-- see 'parseCopyAssignmentMode'.
data CopyPreviousForm = CopyPreviousForm
  { returnMonth :: Text
  , copyMode    :: Maybe Text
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

-- | @ServerT BudgetApi AppM@ reduces (via 'NamedRoutes''s own
-- 'HasServer' instance) directly to @BudgetRoutes (AsServerT AppM)@
-- (MOD-3b) — the record itself, not a flattened @:\<|>@ chain — so
-- this is just an ordinary record value; no 'Servant.API.Generic.toServant'
-- needed.
budgetServer :: ServerT BudgetApi AppM
budgetServer =
  BudgetRoutes
    { list = listBudgetHandler
    , assign = assignHandler
    , createGroup = createCategoryGroupHandler
    , renameGroup = renameCategoryGroupHandler
    , reorderGroup = reorderCategoryGroupHandler
    , archiveGroup = archiveCategoryGroupHandler
    , unarchiveGroup = unarchiveCategoryGroupHandler
    , createCategory = createBudgetCategoryHandler
    , renameCategory = renameBudgetCategoryHandler
    , reorderCategory = reorderBudgetCategoryHandler
    , archiveCategory = archiveBudgetCategoryHandler
    , unarchiveCategory = unarchiveBudgetCategoryHandler
    , categoryPolicy = categoryPolicyHandler
    , categoryGoal = categoryGoalHandler
    , copyPrevious = copyPreviousHandler
    , coverOverspent = coverOverspentHandler
    , fundRecurring = fundRecurringHandler
    , fundUnderfunded = fundUnderfundedHandler
    , moveMoney = moveMoneyHandler
    }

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
  ym <- resolveViewedMonth (Just form.assignMonth)
  runConnMutation (renderOutcome hx ym) $ do
    cid <- hoistMaybe "Unknown category." (parsePositiveCategoryId form.assignCategoryId)
    amt <- hoistMaybe "Invalid amount." (parseSignedEuros form.assignAmount)
    categories <- db Db.listCategories
    cat <- hoistMaybe "Unknown category." (find ((== cid) . (.id)) categories)
    ensure "Cannot assign money to an archived category." (not (isArchivedCategory cat))
    _ <- dbE domainErrorText (\conn -> Db.setAssignmentIfActive conn cid ym amt)
    pure Nothing

createCategoryGroupHandler :: Maybe Text -> NewCategoryGroupForm -> AppM (Html ())
createCategoryGroupHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE domainErrorText (\conn -> Db.insertCategoryGroup conn form.groupName)
    pure Nothing

renameCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> RenameForm -> AppM (Html ())
renameCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE domainErrorText (\conn -> Db.renameCategoryGroup conn gid form.renameName)
    pure Nothing

reorderCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> ReorderForm -> AppM (Html ())
reorderCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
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
    _ <- dbE domainErrorText (`Db.archiveCategoryGroupIfEmpty` gid)
    pure Nothing

unarchiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> MonthContextForm -> AppM (Html ())
unarchiveCategoryGroupHandler hx gid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    db (`Db.unarchiveCategoryGroup` gid)
    pure Nothing

createBudgetCategoryHandler :: Maybe Text -> NewBudgetCategoryForm -> AppM (Html ())
createBudgetCategoryHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    gid <- hoistMaybe "Unknown category group." (parsePositiveCategoryGroupId form.newCategoryGroupId)
    groups <- db Db.listCategoryGroups
    ensure "Unknown category group." (any ((== gid) . (.id)) groups)
    _ <- dbE domainErrorText (\conn -> Db.insertCategory conn gid form.newCategoryName)
    pure Nothing

renameBudgetCategoryHandler :: Maybe Text -> CategoryId -> RenameForm -> AppM (Html ())
renameBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    _ <- dbE domainErrorText (\conn -> Db.renameCategory conn cid form.renameName)
    pure Nothing

reorderBudgetCategoryHandler :: Maybe Text -> CategoryId -> ReorderForm -> AppM (Html ())
reorderBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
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
    _ <- dbE domainErrorText (\conn -> Db.archiveCategoryIfClean conn (dayToYearMonth today) cid)
    pure Nothing

unarchiveBudgetCategoryHandler :: Maybe Text -> CategoryId -> MonthContextForm -> AppM (Html ())
unarchiveBudgetCategoryHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    db (`Db.unarchiveCategory` cid)
    pure Nothing

-- | @""@ -> no override; otherwise one of 'overspendPolicyFromText''s
-- own tags — see 'CategoryPolicyForm'.
parseOverspendOverride :: Text -> Either Text (Maybe OverspendPolicy)
parseOverspendOverride "" = Right Nothing
parseOverspendOverride t = maybe (Left "Invalid overspend policy.") (Right . Just) (overspendPolicyFromText t)

-- | @""@ -> no override; otherwise validated via 'mkSurplusPolicy' —
-- the cap field is only read back when @tag@ is exactly @"cap_carry_at"@
-- (SET1-02's own lesson, see 'Api.Settings.updateSettingsHandler'): a
-- stale cap left over from a previous save must never block switching
-- to @"keep_in_category"@\/@"sweep_to_rta"@, both of which reject any
-- cap at all.
parseSurplusOverride :: Text -> Text -> Either Text (Maybe SurplusPolicy)
parseSurplusOverride "" _ = Right Nothing
parseSurplusOverride tag capRaw = Just <$> parseSurplusPolicyFields tag capRaw

-- | Sets or clears a category's own Step SET-2 rollover policy override
-- (@\/budget\/categories\/:id\/policy@, 'Api.View.Budget.categoryPolicyToggle')
-- — both fields are parsed\/validated here, in one place, before
-- 'Db.Category.setCategoryRolloverPolicy' ever writes anything, so an
-- invalid tag or a negative cap renders a friendly error banner instead
-- of either a generic @400@ or a silently-wrong write.
categoryPolicyHandler :: Maybe Text -> CategoryId -> CategoryPolicyForm -> AppM (Html ())
categoryPolicyHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    overspendOverride <- hoistEither (parseOverspendOverride form.policyOverspend)
    surplusOverride <- hoistEither (parseSurplusOverride form.policySurplus form.policySurplusCap)
    db (\conn -> Db.setCategoryRolloverPolicy conn cid overspendOverride surplusOverride)
    pure Nothing

-- | @""@ -> no target year\/month at all (blank field, or a goal kind
-- that doesn't take one); otherwise a plain @[1900,2200]@\/@[1,12]@-
-- bounded integer via 'Domain.Parse.parseStrictInt' — never
-- 'Prelude.read' (CLAUDE.md "Total functions only").
parseOptionalBoundedField :: Int -> Int -> Text -> Maybe Text -> Either Text (Maybe Int)
parseOptionalBoundedField lo hi errMsg mt = case Text.strip <$> mt of
  Nothing -> Right Nothing
  Just "" -> Right Nothing
  Just t -> maybe (Left errMsg) (Right . Just) (parseStrictInt lo hi t)

-- | Sets or clears a category's own Step SET-3 funding goal
-- (@\/budget\/categories\/:id\/goal@, 'Api.View.Budget.goalToggle') — a
-- blank @formGoalKind@ clears any existing goal outright
-- ('Db.Goal.deleteCategoryGoal'); otherwise every field is parsed and
-- sealed via 'Domain.Goal.mkCategoryGoal' here, in one place, before
-- 'Db.Goal.setCategoryGoal' ever writes anything, so an invalid kind or
-- amount renders a friendly error banner instead of either a generic
-- @400@ or a silently-wrong write.
--
-- @formGoalYear@\/@formGoalMonth@ are only parsed when @kind ==
-- 'TargetByMonth'@ (SET3-01, mirroring 'parseSurplusOverride''s own
-- SET1-02 lesson): the popover pre-fills both fields once a
-- @target_by_month@ goal has ever been saved, so switching the
-- @\<select\>@ to @monthly_funding@\/@target_balance@ without first
-- clearing them would otherwise still submit their stale, non-empty
-- values — 'mkCategoryGoal' rejects *any* year\/month on those two
-- kinds, which used to turn an ordinary kind switch into a spurious
-- @InvalidGoalTargetMonth@ error.
-- | The pure parse half of 'categoryGoalHandler' (AUDIT-38): @Right
-- Nothing@ clears any existing goal outright (blank @formGoalKind@),
-- @Right (Just goal)@ is a sealed, ready-to-write 'Domain.Goal.CategoryGoal'
-- — kept pure and total, so it is unit-testable without
-- 'Api.Monad.ConnM' (CLAUDE.md "Pure extractions").
parseCategoryGoalForm :: CategoryGoalForm -> Either Text (Maybe CategoryGoal)
parseCategoryGoalForm form = case Text.strip form.formGoalKind of
  "" -> Right Nothing
  kindText -> do
    kind <- maybe (Left "Invalid goal kind.") Right (goalKindFromText kindText)
    amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros form.formGoalTarget)
    (mYear, mMonth) <- case kind of
      TargetByMonth -> do
        y <- parseOptionalBoundedField 1900 2200 "Target year must be between 1900 and 2200." form.formGoalYear
        m <- parseOptionalBoundedField 1 12 "Target month must be between 1 and 12." form.formGoalMonth
        pure (y, m)
      _ -> pure (Nothing, Nothing)
    Just <$> first domainErrorText (mkCategoryGoal kind amt mYear mMonth)

categoryGoalHandler :: Maybe Text -> CategoryId -> CategoryGoalForm -> AppM (Html ())
categoryGoalHandler hx cid form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    mGoal <- hoistEither (parseCategoryGoalForm form)
    case mGoal of
      Nothing -> db (`Db.deleteCategoryGoal` cid)
      Just goal -> do
        _ <- dbE domainErrorText (\conn -> Db.setCategoryGoal conn cid goal)
        pure ()
    pure Nothing

-- | @Just "overwrite"@ -> 'OverwriteAllActive', anything else
-- (including 'Nothing') -> 'FillEmptyOnly' — see 'CopyPreviousForm'.
parseCopyAssignmentMode :: Maybe Text -> CopyAssignmentMode
parseCopyAssignmentMode (Just "overwrite") = OverwriteAllActive
parseCopyAssignmentMode _                  = FillEmptyOnly

-- | "Copy Last Month" (Track UX Step UX-3, extended by Track G Step
-- G-3's @copyMode@): 'Domain.Budget.copyAssignmentsFromPreviousMonth'
-- picks which categories qualify (purely), 'Db.Assignment.setAssignmentsBatchIfActive'
-- writes all of them in one atomic batch.
copyPreviousHandler :: Maybe Text -> CopyPreviousForm -> AppM (Html ())
copyPreviousHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    categories <- db Db.listCategories
    assignments <- db Db.listAllAssignments
    let mode = parseCopyAssignmentMode form.copyMode
        toCopy = Map.toList (copyAssignmentsFromPreviousMonth mode ym categories assignments)
    n <- dbE domainErrorText (\conn -> Db.setAssignmentsBatchIfActive conn ym toCopy)
    pure (Just ("Copied " <> Text.pack (show n) <> " categories from last month."))

-- | "Cover Overspent from Ready to Assign" (Track G Step G-3):
-- 'Domain.Budget.coverOverspentPlan' picks which active, currently
-- overspent categories qualify and how much each gets, bounded by
-- Ready to Assign (purely); 'Db.Assignment.setAssignmentsBatchIfActive'
-- writes all of them in one atomic batch, same as 'copyPreviousHandler'.
-- 'coverOverspentMessage' turns an insufficient 'Domain.Budget.uncovered'
-- shortfall into an explicit banner rather than silently hiding it.
coverOverspentHandler :: Maybe Text -> MonthContextForm -> AppM (Html ())
coverOverspentHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    (_, _, categories, budgets, _) <- db (`Db.loadBudgetHistory` ym)
    let plan = coverOverspentPlan categories (budgetFor ym budgets)
    _ <- dbE domainErrorText (\conn -> Db.setAssignmentsBatchIfActive conn ym (Map.toList plan.assignments))
    pure (Just (coverOverspentMessage plan))

-- | The success banner 'coverOverspentHandler' shows: how many
-- categories were covered, and — only when it's nonzero, so a fully
-- (or trivially) covered month never shows a spurious warning — how
-- much of the shortfall Ready to Assign couldn't reach.
coverOverspentMessage :: CoverOverspentPlan -> Text
coverOverspentMessage plan
  | Map.null plan.assignments && plan.uncovered == zeroCents = "Nothing to cover — no overspent categories."
  | plan.uncovered > zeroCents =
      "Covered " <> categoryCountText <> "; " <> centsToEuroText plan.uncovered
        <> " still needed — Ready to Assign was insufficient."
  | otherwise = "Covered " <> categoryCountText <> " from Ready to Assign."
  where
    n = Map.size plan.assignments
    categoryCountText = Text.pack (show n) <> " categor" <> (if n == 1 then "y" else "ies")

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

-- | "Fund Underfunded" (Track Settings Step SET-3, §4's UI
-- integration): 'Domain.Goal.fundUnderfundedGoals' picks which active
-- goal-carrying categories qualify and how much each gets (composed
-- with any active recurring rule sharing that category, via a plain
-- @max@ — never double-counted), 'Db.Assignment.setAssignmentsBatchIfActive'
-- writes all of them in one atomic batch, same shape as
-- 'copyPreviousHandler'\/'coverOverspentHandler'.
fundUnderfundedHandler :: Maybe Text -> MonthContextForm -> AppM (Html ())
fundUnderfundedHandler hx form = do
  ym <- resolveViewedMonth (Just form.returnMonth)
  runConnMutation (renderOutcome hx ym) $ do
    (_, _, categories, budgets, _) <- db (`Db.loadBudgetHistory` ym)
    goals <- db Db.loadCategoryGoals
    rules <- db Db.listRecurringRules
    let plan = fundUnderfundedGoals ym categories goals (budgetFor ym budgets).categoryMonths rules
    n <- dbE domainErrorText (\conn -> Db.setAssignmentsBatchIfActive conn ym (Map.toList plan))
    pure (Just ("Funded " <> Text.pack (show n) <> " underfunded goals."))

-- | @"rta"@ -> straight out of Ready to Assign; @"category:<id>"@ ->
-- out of that category's own current-month assignment — see
-- 'Domain.Budget.MoveSource'.
parseMoveSource :: Text -> Maybe MoveSource
parseMoveSource "rta" = Just MoveFromReadyToAssign
parseMoveSource t = MoveFromCategory <$> (Text.stripPrefix "category:" t >>= parsePositiveCategoryId)

-- | Parses\/validates every field of a 'MoveMoneyForm' in one place
-- (Track UX Step UX-4) — a plain 'Either' chain, same shape as
-- 'Api.Recurring.parseRecurringForm', since 'moveMoneyHandler' needs
-- this *before* deciding whether to redirect, not inside an 'ActionM'
-- that always re-renders @#budget-content@ on error.
validateMoveForm :: MoveMoneyForm -> Either Text (MoveSource, CategoryId, PositiveCents)
validateMoveForm form = do
  source <- maybe (Left "Invalid move source.") Right (parseMoveSource form.moveFrom)
  targetCid <- maybe (Left "Unknown category.") Right (parsePositiveCategoryId form.moveToCategoryId)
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
-- between; @stripItems@ (MOD-3) is computed purely from that same
-- @(accounts, txs)@ via 'Domain.Account.buildAccountsStrip' rather than
-- a second, redundant 'Db.Transaction.loadAccountsStripSnapshot' read.
renderFragment :: Maybe Text -> YearMonth -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx ym err successMsg = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  settings <- db Db.getUserSettings
  (accounts, groups, categories, budgets, txs) <- db (`Db.loadBudgetHistory` ym)
  goals <- db Db.loadCategoryGoals
  rules <- db Db.listRecurringRules
  let stripItems = buildAccountsStrip accounts txs
      viewedBudget = budgetFor ym budgets
      goalPlan = fundUnderfundedGoals ym categories goals viewedBudget.categoryMonths rules
      oldAssignedFor cid = maybe zeroCents (.assigned) (find ((== cid) . (.categoryId)) viewedBudget.categoryMonths)
      goalPlanTotal = mconcat [newAmt <> negateCents (oldAssignedFor cid) | (cid, newAmt) <- Map.toList goalPlan]
      savingsParity = do
        -- AUDIT SET4-03: an archived "Savings Goals" group must never
        -- match here — whether on its own (hiding the banner entirely)
        -- or ahead of a newer, active group sharing that same name.
        savingsGroup <- find ((== savingsGoalsGroupName) . (.name)) (filter (not . isArchivedGroup) groups)
        pure (savingsGroupParity accounts txs savingsGroup.id categories viewedBudget)
  pure
    ( pageOrFragmentWithStrip
        manifest
        csrf
        settings
        hx
        "Budget"
        stripItems
        ( budgetContent
            BudgetPageView
              { csrf
              , err
              , successMsg
              , ym
              , groups
              , categories
              , categoryMonths = viewedBudget.categoryMonths
              , rta = viewedBudget.readyToAssign
              , carriedDebt = carriedDebtTotal viewedBudget
              , locale = settings.numberLocale
              , goals
              , goalPlanTotal
              , savingsParity
              }
        )
    )

-- | Step SET-4 §5.2: the exact category group name 'renderFragment'
-- looks for to show the Dutch *Spaarpotjes* parity banner — matching
-- the spec's own example (@"Savings Goals"@, holding categories like
-- *Vakantie*\/*Auto*\/*Belasting*). No banner at all when the user
-- hasn't created a group with this exact name — see
-- 'Api.View.Budget.savingsParityBanner'.
savingsGoalsGroupName :: Text
savingsGoalsGroupName = "Savings Goals"
