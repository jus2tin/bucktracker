-- | Track G Step G-2's payee auto-categorization rules: a pure
-- @payee pattern -> category\/inflow\/transfer@ matching engine (no
-- 'IO', no @Db@ — CLAUDE.md "Architecture"), sealed behind smart
-- constructors and read-only 'GHC.Records.HasField' instances the same
-- way 'Domain.Recurring.RecurringRule' is.
--
-- Deliberately orthogonal to a real transaction's own
-- 'Domain.Transaction.Categorization' (DECISIONS.md §10 style): a
-- 'PayeeRule' never writes anything itself — it only tells
-- @POST \/import\/preview@ which action to pre-select for a row, and
-- the user can always change that before @\/commit@ actually writes.
module Domain.Import.Rules
  ( -- * Match mode
    PayeeMatchMode (..)
  , payeeMatchModeToText
  , payeeMatchModeFromText
  , matchSpecificity
  , matchesPayee

    -- * Action (migration 0008_payee_rules.sql's own CHECK, sealed)
  , PayeeRuleAction (..)
  , mkPayeeRuleAction
  , payeeRuleActionParts

    -- * Rule & smart constructor
  , PayeeRule
  , validatePayeeRulePattern
  , PayeeRuleDraft (..)
  , mkPayeeRule
  , unsafePayeeRuleCtor
  , isArchivedPayeeRule

    -- * Sealed pattern scalar (AUDIT-48)
  , PayeePattern
  , mkPayeePattern
  , payeePatternToText

    -- * Matching engine
  , findMatchingRule
  ) where

import Data.Char (isControl)
import Data.List (sortOn)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (EmptyName, InvalidCharacters, InvalidPayeeRuleAction, NameTooLong))
import Domain.Id (IdSet, memberIdSet)
import Domain.Types (AccountId, CategoryId, PayeeRuleId)
import GHC.Records (HasField (getField))

-- | How a rule's 'pattern' is compared against a transaction's payee —
-- always case-insensitively (§3.2; matches 'Domain.Recurring.isPaidInMonth'’s
-- own 'Text.toCaseFold' convention for the same kind of free-form bank
-- payee text).
data PayeeMatchMode = MatchContains | MatchExact | MatchPrefix
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Canonical text representation (the @match_mode@ column, and this
-- type's 'Db.Field.TextEnum' instance) — mirrors
-- 'Domain.Types.cadenceToText'.
payeeMatchModeToText :: PayeeMatchMode -> Text
payeeMatchModeToText MatchContains = "contains"
payeeMatchModeToText MatchExact = "exact"
payeeMatchModeToText MatchPrefix = "prefix"

payeeMatchModeFromText :: Text -> Maybe PayeeMatchMode
payeeMatchModeFromText = textEnumFromText

instance TextEnum PayeeMatchMode where
  textEnumToText = payeeMatchModeToText

-- | @MatchExact > MatchPrefix > MatchContains@ (§3.2\/§6.1.2): the
-- @specificity DESC@ half of 'findMatchingRule'’s own sort key — a
-- higher number is more specific and therefore preferred.
matchSpecificity :: PayeeMatchMode -> Int
matchSpecificity MatchExact = 3
matchSpecificity MatchPrefix = 2
matchSpecificity MatchContains = 1

-- | Whether @pattern@ matches @payee@ under @mode@ — always
-- case-insensitive (see 'PayeeMatchMode'). @pattern@ is compared as
-- given: every sanctioned way to build a 'PayeeRule' already trims it
-- via 'Domain.Import.Rules.validatePayeeRulePattern', so trimming again here would only
-- ever be a no-op for a genuinely well-formed rule.
matchesPayee :: PayeeMatchMode -> Text -> Text -> Bool
matchesPayee mode pat payee = case mode of
  MatchContains -> needle `Text.isInfixOf` haystack
  MatchExact -> needle == haystack
  MatchPrefix -> needle `Text.isPrefixOf` haystack
  where
    needle = Text.toCaseFold pat
    haystack = Text.toCaseFold payee

-- | What a matched rule tells @\/import\/preview@ to pre-select — the
-- sealed form of migration @0008_payee_rules.sql@'s own
-- @(action_kind, target_category_id, target_account_id)@ triple and its
-- @CHECK@ constraint (§3.1), so an invalid combination (e.g. a
-- @"category"@ action with no target) is unrepresentable once built,
-- the same way 'Domain.Recurring.RecurringSchedule' seals
-- @(cadence, anchor_month)@.
data PayeeRuleAction
  = ActionCategory CategoryId
  | ActionInflow
  | ActionTransfer AccountId
  deriving stock (Eq, Show)

-- | The one place a stored\/submitted @(action_kind, target_category_id,
-- target_account_id)@ triple becomes a sealed 'PayeeRuleAction' —
-- rejects exactly the combinations migration @0008_payee_rules.sql@'s
-- own @CHECK@ constraint already rejects at the schema level, now also
-- unrepresentable in Haskell (AUDIT-29-style defense in depth, mirroring
-- 'Domain.Recurring.mkRecurringSchedule').
mkPayeeRuleAction :: Text -> Maybe CategoryId -> Maybe AccountId -> Either DomainError PayeeRuleAction
mkPayeeRuleAction "category" (Just cid) Nothing = Right (ActionCategory cid)
mkPayeeRuleAction "inflow" Nothing Nothing = Right ActionInflow
mkPayeeRuleAction "transfer" Nothing (Just aid) = Right (ActionTransfer aid)
mkPayeeRuleAction _ _ _ = Left InvalidPayeeRuleAction

-- | The inverse of 'mkPayeeRuleAction' — the @Db.PayeeRule@ storage-edge
-- representation of a sealed action, as the exact
-- @(action_kind, target_category_id, target_account_id)@ triple the
-- @payee_rules@ table stores.
payeeRuleActionParts :: PayeeRuleAction -> (Text, Maybe CategoryId, Maybe AccountId)
payeeRuleActionParts (ActionCategory cid) = ("category", Just cid, Nothing)
payeeRuleActionParts ActionInflow = ("inflow", Nothing, Nothing)
payeeRuleActionParts (ActionTransfer aid) = ("transfer", Nothing, Just aid)

-- | A persistent payee auto-categorization rule. The data constructor
-- and its @_pr*@ fields are deliberately unexported (no top-level
-- selector exists anyway, under @NoFieldSelectors@): the only public,
-- /read-only/ access is via the @HasField@ instances below
-- (@OverloadedRecordDot@, @rule.action@); the only ways to /build/ one
-- are 'mkPayeeRule' and 'Domain.Internal.Reconstruct.unsafeReconstructPayeeRule' — see
-- 'Domain.Recurring.RecurringRule' for the same convention.
data PayeeRule = PayeeRule
  { _prId :: PayeeRuleId
  , _prPattern :: Text
  , _prMatchMode :: PayeeMatchMode
  , _prAction :: PayeeRuleAction
  , _prPriority :: Int
  , _prArchivedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

instance HasField "id" PayeeRule PayeeRuleId where
  {-# INLINE getField #-}
  getField PayeeRule {_prId = x} = x

instance HasField "rulePattern" PayeeRule Text where
  {-# INLINE getField #-}
  getField PayeeRule {_prPattern = x} = x

instance HasField "matchMode" PayeeRule PayeeMatchMode where
  {-# INLINE getField #-}
  getField PayeeRule {_prMatchMode = x} = x

instance HasField "action" PayeeRule PayeeRuleAction where
  {-# INLINE getField #-}
  getField PayeeRule {_prAction = x} = x

instance HasField "priority" PayeeRule Int where
  {-# INLINE getField #-}
  getField PayeeRule {_prPriority = x} = x

instance HasField "archivedAt" PayeeRule (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField PayeeRule {_prArchivedAt = x} = x

-- | Maximum @pattern@ length (migration @0008_payee_rules.sql@'s own
-- @length(pattern) <= 120@ CHECK) — unlike 'Domain.Validation.nonEmptyName'\'s
-- fixed 80-character cap, a payee rule pattern gets its own validator
-- here instead of reusing that one, since the two caps genuinely
-- differ.
maxPatternLength :: Int
maxPatternLength = 120

-- | Rejects a blank\/whitespace-only pattern, one containing a control
-- character, or one longer than 'maxPatternLength' (mirrors
-- 'Domain.Validation.nonEmptyName') — otherwise returns the trimmed
-- pattern.
validatePayeeRulePattern :: Text -> Either DomainError Text
validatePayeeRulePattern = fmap payeePatternToText . mkPayeePattern

-- | A sealed, already-'Domain.Import.Rules.validatePayeeRulePattern'-checked pattern
-- (AUDIT-48) — the constructor is deliberately not exported, same
-- convention as 'Domain.Validation.NonEmptyName'.
newtype PayeePattern = PayeePattern Text
  deriving stock (Eq, Ord, Show)

mkPayeePattern :: Text -> Either DomainError PayeePattern
mkPayeePattern raw
  | Text.null stripped = Left (EmptyName "payee rule pattern")
  | Text.any isControl stripped = Left (InvalidCharacters "payee rule pattern")
  | Text.length stripped > maxPatternLength = Left (NameTooLong "payee rule pattern" maxPatternLength)
  | otherwise = Right (PayeePattern stripped)
  where
    stripped = Text.strip raw

payeePatternToText :: PayeePattern -> Text
payeePatternToText (PayeePattern t) = t

-- | A new-or-updated rule's input data, pre-'Domain.Import.Rules.validatePayeeRulePattern'
-- (mirrors 'Domain.Recurring.RecurringRuleDraft') — @action@ is already
-- sealed by the time a draft exists (only 'mkPayeeRuleAction' can
-- produce one), so there is nothing further to validate about it here.
data PayeeRuleDraft = PayeeRuleDraft
  { draftPattern :: Text
  , matchMode :: PayeeMatchMode
  , action :: PayeeRuleAction
  , priority :: Int
  }
  deriving stock (Eq, Show)

-- | A newly created rule is, by definition, not archived yet — the one
-- sanctioned way to build a genuinely new 'PayeeRule' from a
-- 'PayeeRuleDraft' (mirrors 'Domain.Recurring.mkRecurringRule').
mkPayeeRule :: PayeeRuleId -> PayeeRuleDraft -> Either DomainError PayeeRule
mkPayeeRule rid draft =
  (\pat -> PayeeRule rid pat draft.matchMode draft.action draft.priority Nothing)
    <$> validatePayeeRulePattern draft.draftPattern

-- | The real 'PayeeRule' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid — a row read back from storage (AUDIT-48, replacing
-- the old @PayeeRuleFields@\/@unsafeReconstructPayeeRule@ pair that
-- used to live in this module).
unsafePayeeRuleCtor :: PayeeRuleId -> Text -> PayeeMatchMode -> PayeeRuleAction -> Int -> Maybe UTCTime -> PayeeRule
unsafePayeeRuleCtor = PayeeRule

isArchivedPayeeRule :: PayeeRule -> Bool
isArchivedPayeeRule r = isJust r.archivedAt

-- | The deterministic priority rule (§3.2): skips every archived rule
-- and every rule whose target category\/account isn't in @activeCats@\/
-- @activeAccts@ (an 'ActionInflow' rule never needs a target to be
-- active, since it has none), matches the remaining active rules'
-- 'pattern' against @payee@ under each rule's own 'matchMode', and
-- returns the first match ordered by @(priority ASC, specificity DESC,
-- id ASC)@ — i.e. the lowest priority number wins, specificity
-- ('MatchExact' > 'MatchPrefix' > 'MatchContains') breaks a tied
-- priority, and the lowest 'PayeeRuleId' breaks a tie on both.
-- Permutation-invariant on @rules@ (every 'PayeeRuleId' is unique, so
-- the sort key is a total order): see @test\/Domain\/PayeeRuleSpec.hs@'s
-- own QuickCheck property.
findMatchingRule :: IdSet CategoryId -> IdSet AccountId -> Text -> [PayeeRule] -> Maybe PayeeRule
findMatchingRule activeCats activeAccts payee rules =
  listToMaybe (sortOn rankKey (filter isCandidate rules))
  where
    isCandidate r =
      not (isArchivedPayeeRule r)
        && targetIsActive r.action
        && matchesPayee r.matchMode r.rulePattern payee

    targetIsActive (ActionCategory cid) = memberIdSet cid activeCats
    targetIsActive ActionInflow = True
    targetIsActive (ActionTransfer aid) = memberIdSet aid activeAccts

    rankKey r = (r.priority, negate (matchSpecificity r.matchMode), r.id)
