-- | Pure transaction search, filtering and pagination (Track G Step
-- G-1, @docs\/phases\/track-g-daily-driver-polish-spec.md@ §2) over an
-- already-loaded transaction list — never a second database read of
-- its own: 'App.LedgerService.registerPage' runs 'matchesFilter'
-- and 'Domain.Transaction.Filter.paginateMatches' purely, in memory, over the one
-- 'Db.Budget.loadBudgetHistory' snapshot it already needs, so the
-- register's search facets can never drift from a parallel SQL
-- implementation of the same predicate. A pure, @Domain@-only module
-- (no 'IO', no @Api@\/@Db@ import) so both layers can share it, and so
-- its own laws are testable without a database.
module Domain.Transaction.Filter
  ( StatusFilter (..)
  , statusFilterToText
  , statusFilterFromText
  , TransactionFilter (..)
  , defaultTransactionFilter
  , hasCrossMonthFacet
  , resolveMonthScope
  , normalizeQueryText
  , InvalidFilterRange (..)
  , validateFilterRanges
  , FilteredPage (..)
  , matchesFilter
  , paginateMatches
  ) where

import Data.List.NonEmpty (toList)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Transaction
  ( Categorization (Categorized)
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  )
import Domain.Types
  ( AccountId
  , Cents
  , CategoryId
  , TransactionStatus (Cleared, Reconciled, Uncleared)
  , YearMonth
  , centsValue
  , dayToYearMonth
  , parseYearMonth
  )

-- | The register's status facet, pure @Domain@ sum type (distinct from
-- 'Domain.Types.TransactionStatus', which has no "any" case): a filter
-- is either scoped to one status or isn't scoped at all, rather than
-- 'Maybe' 'TransactionStatus' leaving "no filter" and "filter to a
-- fourth, nonexistent status" both expressible as @Nothing@\/an
-- unreachable pattern.
data StatusFilter = AnyStatus | OnlyUncleared | OnlyCleared | OnlyReconciled
  deriving stock (Eq, Show, Enum, Bounded)

instance TextEnum StatusFilter where
  textEnumToText = statusFilterToText

-- | The @?status=@ query-string spelling, also used to re-serialize an
-- active status filter into a link's query string (month-nav,
-- pagination, @[Clear filters]@) — the inverse of 'statusFilterFromText'.
statusFilterToText :: StatusFilter -> Text
statusFilterToText AnyStatus      = ""
statusFilterToText OnlyUncleared  = "uncleared"
statusFilterToText OnlyCleared    = "cleared"
statusFilterToText OnlyReconciled = "reconciled"

-- | Total: an unrecognized or blank @?status=@ degrades to 'AnyStatus'
-- (no filter) rather than rejecting the whole request — the same
-- leniency every other query-string facet here has.
statusFilterFromText :: Text -> StatusFilter
statusFilterFromText = fromMaybe AnyStatus . textEnumFromText

-- | Every active search\/filter\/pagination facet @\/transactions@
-- supports (Track G Step G-1) bundled into one value — so a mutation's
-- re-render, every month-nav\/pagination link, and
-- 'Api.Transactions.viewedContextFromCurrentUrl' all thread exactly one
-- thing through instead of an ever-growing argument list.
--
-- @monthScope@ is deliberately distinct from whichever 'YearMonth' is
-- merely *displayed* (month-nav, the triage bar): @Just ym@ narrows
-- 'matchesFilter' to that one month, @Nothing@ searches every
-- transaction ever recorded — see 'Domain.Transaction.Filter.hasCrossMonthFacet' and
-- @docs\/phases\/track-g-daily-driver-polish-spec.md@ §2.1's
-- month-scope-vs-global-search rule.
data TransactionFilter = TransactionFilter
  { queryText  :: Maybe Text        -- ^ Case-insensitive substring on trimmed payee (blank treated as 'Nothing')
  , accountId  :: Maybe AccountId
  , categoryId :: Maybe CategoryId  -- ^ Matches any 'TransactionLine' of a 'Categorized' transaction naming this category
  , status     :: StatusFilter
  , dateFrom   :: Maybe Day         -- ^ Inclusive lower bound
  , dateTo     :: Maybe Day         -- ^ Inclusive upper bound
  , minCents   :: Maybe Cents       -- ^ Inclusive lower bound on ABS magnitude (never negative — see 'Api.Transactions')
  , maxCents   :: Maybe Cents       -- ^ Inclusive upper bound on ABS magnitude
  , monthScope :: Maybe YearMonth   -- ^ 'Just' to scope to one month, 'Nothing' to search all history
  , page       :: Int               -- ^ 1-indexed; 'Domain.Transaction.Filter.paginateMatches' clamps it into range
  , pageSize   :: Int               -- ^ Clamped into @[1,200]@ by 'Domain.Transaction.Filter.paginateMatches'; this default is 100
  }
  deriving stock (Eq, Show)

-- | The plain, unscoped-to-anything-but-@ym@ \/transactions view: page
-- 1, the default page size, every other facet off — what a bare visit
-- (no @?q=@\/@?account=@\/... at all) resolves to.
defaultTransactionFilter :: YearMonth -> TransactionFilter
defaultTransactionFilter ym =
  TransactionFilter
    { queryText = Nothing
    , accountId = Nothing
    , categoryId = Nothing
    , status = AnyStatus
    , dateFrom = Nothing
    , dateTo = Nothing
    , minCents = Nothing
    , maxCents = Nothing
    , monthScope = Just ym
    , page = 1
    , pageSize = 100
    }

-- | True once any of the five facets that make sense searched across
-- /every/ month ('queryText', 'dateFrom', 'dateTo', 'minCents',
-- 'maxCents') is active — 'accountId'\/'categoryId'\/'status' stay
-- scoped to the viewed month either way, matching the pre-G-1 register's
-- own behaviour. 'Api.Transactions' uses this to decide whether an
-- implicit (no explicit @?month=@) view should default its own
-- 'monthScope' to the viewed month or to 'Nothing' (search all history)
-- — see @docs\/phases\/track-g-daily-driver-polish-spec.md@ §2.1.
hasCrossMonthFacet :: TransactionFilter -> Bool
hasCrossMonthFacet flt =
  isJust flt.queryText
    || isJust flt.dateFrom
    || isJust flt.dateTo
    || isJust flt.minCents
    || isJust flt.maxCents

-- | The month-scope-vs-global-search rule
-- (@docs\/phases\/track-g-daily-driver-polish-spec.md@ §2.1): an
-- explicit, valid @?month=@ always scopes to that month; absent that,
-- any cross-month facet ('Domain.Transaction.Filter.hasCrossMonthFacet') switches the search to
-- every month instead of defaulting to the viewed one. Lives here
-- rather than in "Api.Transactions" (AUDIT-42) so @\/transactions@,
-- @\/api\/v1\/transactions@ and @--mcp@'s @query_transactions@ can't
-- each grow their own idea of it.
resolveMonthScope :: Maybe Text -> YearMonth -> TransactionFilter -> Maybe YearMonth
resolveMonthScope monthParam ym flt
  | isJust (monthParam >>= parseYearMonth) = Just ym
  | hasCrossMonthFacet flt = Nothing
  | otherwise = Just ym

-- | A blank\/whitespace-only query is the same as none at all — see
-- 'matchesFilter'’s own blank handling; this just keeps a pointless
-- blank facet from counting as "active" in 'Domain.Transaction.Filter.hasCrossMonthFacet'.
normalizeQueryText :: Text -> Maybe Text
normalizeQueryText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = Just t

-- | Why 'validateFilterRanges' refused a filter.
data InvalidFilterRange = DateRangeReversed | AmountRangeReversed
  deriving stock (Eq, Show)

-- | Rejects a filter whose lower bound lies above its upper one
-- (AUDIT-42): it can never match anything, so a programmatic caller is
-- better told about the mistake than handed an empty page that reads
-- like "no such transactions".
validateFilterRanges :: TransactionFilter -> Either InvalidFilterRange TransactionFilter
validateFilterRanges flt
  | isReversed flt.dateFrom flt.dateTo = Left DateRangeReversed
  | isReversed flt.minCents flt.maxCents = Left AmountRangeReversed
  | otherwise = Right flt
  where
    isReversed :: Ord a => Maybe a -> Maybe a -> Bool
    isReversed lower upper = fromMaybe False ((>) <$> lower <*> upper)

-- | One page of already-filtered results, plus enough bookkeeping
-- ('totalMatches', 'totalPages') for a "Page X of Y (N matches)"
-- indicator and Previous\/Next links — see 'Domain.Transaction.Filter.paginateMatches'.
data FilteredPage a = FilteredPage
  { items        :: [a]
  , totalMatches :: Int
  , currentPage  :: Int             -- ^ Always within @[1, totalPages]@
  , totalPages   :: Int             -- ^ At least 1, even when 'totalMatches' is 0
  }
  deriving stock (Eq, Show)

-- | Whether @tx@ belongs in the register given every active facet of
-- @flt@ — the one predicate 'App.LedgerService.registerPage'
-- runs over the whole in-memory transaction snapshot instead of a
-- second, parallel SQL @WHERE@ clause (so the two can never drift,
-- @docs\/phases\/track-g-daily-driver-polish-spec.md@ §2.1).
--
-- Meant to be applied to @flt@ once and the result to every
-- transaction: 'matchesQuery' prepares the search text only once that
-- way, not again for each of a whole ledger's rows (AUDIT-43).
matchesFilter :: TransactionFilter -> Transaction -> Bool
matchesFilter flt =
  let payeeMatches = matchesQuery flt.queryText
   in \tx -> matchesFields flt tx && payeeMatches tx.payee

-- | Every criterion of 'matchesFilter' except the search text.
matchesFields :: TransactionFilter -> Transaction -> Bool
matchesFields flt tx =
  maybe True (== tx.accountId) flt.accountId
    && maybe True (hasCategoryLine tx) flt.categoryId
    && matchesStatus flt.status tx.status
    && maybe True (tx.date >=) flt.dateFrom
    && maybe True (tx.date <=) flt.dateTo
    && maybe True ((magnitude >=) . centsValue) flt.minCents
    && maybe True ((magnitude <=) . centsValue) flt.maxCents
    && maybe True (== dayToYearMonth tx.date) flt.monthScope
  where
    -- AUDIT-20-style: 'Prelude.abs' on 'Data.Int.Int64' wraps at
    -- 'minBound', the same long-documented edge case
    -- 'Domain.Money.centsToEuroText' already carries — never actually
    -- reachable here since every stored amount already passed through
    -- 'Domain.Money.parseSignedEuros'’s own bound.
    magnitude = abs (centsValue (transactionAmount tx))
    hasCategoryLine t cid = case t.categorization of
      Categorized ls -> any ((== cid) . (.categoryId)) (toList ls)
      _              -> False

matchesStatus :: StatusFilter -> TransactionStatus -> Bool
matchesStatus AnyStatus      _  = True
matchesStatus OnlyUncleared  st = st == Uncleared
matchesStatus OnlyCleared    st = st == Cleared
matchesStatus OnlyReconciled st = st == Reconciled

-- | 'Nothing', or a blank\/whitespace-only query, always matches —
-- otherwise a case-insensitive substring search against the trimmed
-- query text.
matchesQuery :: Maybe Text -> Text -> Bool
matchesQuery Nothing = const True
matchesQuery (Just q)
  | Text.null needle = const True
  | otherwise = Text.isInfixOf needle . Text.toLower
  where
    needle = Text.toLower (Text.strip q)

-- | Slices an already-filtered list into one page: @page@\/@pageSize@
-- are clamped first (never negative, @pageSize@ within @[1,200]@,
-- @page@ within @[1, totalPages]@) so a crafted or malformed
-- @?page=@\/@?pageSize=@ can only ever narrow or reorder what's shown,
-- never index out of range or divide by zero. @totalPages@ is always
-- at least 1, even for an empty @xs@, so a page indicator never shows
-- "page 1 of 0".
paginateMatches :: Int -> Int -> [a] -> FilteredPage a
paginateMatches pageParam pageSizeParam xs =
  FilteredPage
    { items = take clampedSize (drop sliceStart xs)
    , totalMatches = total
    , currentPage = clampedPage
    , totalPages = totalPages'
    }
  where
    total = length xs
    clampedSize = max 1 (min 200 pageSizeParam)
    totalPages' = max 1 (ceilingDiv total clampedSize)
    clampedPage = max 1 (min totalPages' pageParam)
    sliceStart = (clampedPage - 1) * clampedSize
    ceilingDiv a b = (a + b - 1) `div` b
