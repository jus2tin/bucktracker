-- | Shared types for Track C's bank-statement importer: the pure,
-- @ByteString -> Either ImportParseError ParsedStatement@ parsing
-- pipeline's common vocabulary (no 'Domain.Import.Camt053'-\/
-- 'Domain.Import.AbnTab'-specific logic lives here), plus the exact
-- window-invariant 'Domain.Types.ImportHash' fingerprint formulas (§2.2 of
-- @docs\/phases\/track-c-abn-amro-import-spec.md@) both format parsers
-- build their @importHash@ from. Zero 'IO', zero @Db@ — see
-- CLAUDE.md "Architecture".
module Domain.Import
  ( StatementFormat (..)
  , DuplicateStatus (..)
  , ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , canonicalWhitespace
  , normalizeAccountId
  , normalizeAccountDigits
  , sha256Hex
  , camt053Hash
  , camt053FallbackHash
  , abnTabHash
  , csvRowHash
  , ynabRowHash
  , apiSyncHash

    -- * Pure duplicate classification (AUDIT-38, moved out of Db.Import)
  , classifyImportedRows

    -- * Commit-batch vocabulary (AUDIT-38, moved out of Db.Import)
  , CommitAction (..)
  , CommitRowInput (..)
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Char (isDigit)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day, addDays)
import Domain.Account (normalizeIban)
import Domain.Transaction (Transaction, transactionAmount)
import Domain.Types (AccountId, CategoryId, Cents, ImportHash, TransactionId, centsValue, mkImportHash)

-- | Which bank-statement format a @POST \/import\/preview@ upload
-- turned out to be — auto-detected in "Api.Import" by sniffing the
-- first bytes (@\<Document@, a recognized CSV header row, or anything
-- else), not chosen by the user. @FormatCsv@\/@FormatYnab@ (Track G
-- Step G-4, "Domain.Import.Csv") cover the two built-in CSV presets:
-- a generic EU-bank CSV export (header-name-driven column mapping)
-- and YNAB's own "Register" CSV export.
data StatementFormat = FormatCamt053 | FormatAbnAmroTab | FormatCsv | FormatYnab
  deriving stock (Eq, Show, Enum, Bounded)

-- | What 'Db.Import.classifyDuplicates' decided about one parsed row,
-- against the rows already in @transactions@ for the target account.
data DuplicateStatus
  = NewEntry
  | ExactDuplicate
  | -- | Existing transaction id, its date, and its payee — enough for
    -- the Import Preview UI's "Matches existing €X.XX on YYYY-MM-DD"
    -- banner (§2.3) without a second database round trip per row.
    PossibleDuplicate TransactionId Day Text
  deriving stock (Eq, Show)

-- | Everything that can go wrong parsing a statement, named so
-- "Api.Import" can turn each into a specific, actionable
-- 'Api.Html.errorBanner' message instead of one generic "couldn't
-- parse this file".
data ImportParseError
  = UnsupportedCurrency Text
  | MalformedXml Text
  | MissingAccountId
  | InvalidTabColumnCount Int Int -- ^ line number, actual column count
  | InconsistentRowBalances Int -- ^ line number
  | InvalidTabDate Int Text -- ^ line number, the offending field
  | InvalidTabAmount Int Text -- ^ line number, the offending field
  | EmptyStatement
  | -- | Track G Step G-4: neither the exact YNAB Register CSV header
    -- set nor the Generic CSV preset's own required columns (a
    -- date\/payee column plus either a signed amount column or a
    -- Credit\/Debit pair) could be found in the uploaded file's header
    -- row.
    UnrecognizedCsvHeaders
  | -- | Track G Step G-4: one data row's own date\/amount\/required
    -- column was missing or unparseable — line number (1-based, not
    -- counting the header row), plus a short, specific reason.
    InvalidCsvRow Int Text
  deriving stock (Eq, Show)

-- | One parsed, not-yet-persisted statement line — already carrying
-- its own @importHash@, computed purely from fields the bank itself
-- will never change on a later re-export (§2.2), so two parses of
-- overlapping 18-month export windows always agree on which rows are
-- "the same transaction".
data ImportedRow = ImportedRow
  { bookingDate      :: Day
  , valueDate        :: Day
  , amount           :: Cents -- ^ already signed: DBIT < 0, CRDT > 0
  , suggestedPayee   :: Text -- ^ clean merchant / counterparty name
  , counterpartyIban :: Maybe Text -- ^ normalized uppercase IBAN if present
  , remittance       :: Text -- ^ clean human description / reference
  , bankTxCode       :: Maybe Text -- ^ e.g. "PMNT-ICDT-ESCT"
  , importHash       :: ImportHash
  } deriving stock (Eq, Show)

data ParsedStatement = ParsedStatement
  { format         :: StatementFormat
  , accountRef     :: Text -- ^ IBAN (CAMT.053) or account digits (.TAB)
  , openingBalance :: Maybe Cents
  , closingBalance :: Maybe Cents
  , rows           :: [ImportedRow]
  } deriving stock (Eq, Show)

-- | Collapses every run of whitespace (including @\\r@\/@\\n@\/@\\t@) to
-- a single space and trims the ends — @Text.unwords . Text.words@
-- (§2.2): loses no token, only the padding between and around them.
-- Used both inside the 'Domain.Types.ImportHash' formulas (so two exports that
-- differ only in incidental whitespace still hash identically) and for
-- display text extracted from fixed-width bank fields.
canonicalWhitespace :: Text -> Text
canonicalWhitespace = Text.unwords . Text.words

-- | Normalizes an IBAN (or any bank-assigned account identifier) for
-- hashing/matching: delegates to 'Domain.Account.normalizeIban'
-- (uppercase, alphanumeric only), falling back to the original,
-- merely-whitespace-trimmed text on a wholly non-alphanumeric or empty
-- input rather than losing the value entirely — an @ImportHash@ input
-- should never silently become @""@ just because a field was absent.
normalizeAccountId :: Text -> Text
normalizeAccountId raw = fromMaybe (Text.strip raw) (normalizeIban raw)

-- | Strips everything but digits, then every leading zero — so
-- @"NL91ABNA0417164300"@ and @"417164300"@ both normalize to
-- @"417164300"@ (§2.2: both can legitimately appear, in a CAMT.053
-- IBAN vs. a @.TAB@ row's bare account column). An all-zero or empty
-- result normalizes to @"0"@, not @""@, so it still contributes a
-- (consistent) non-empty token to the hash input.
normalizeAccountDigits :: Text -> Text
normalizeAccountDigits raw =
  let digitsOnly = Text.filter isDigit raw
      stripped = Text.dropWhile (== '0') digitsOnly
  in if Text.null stripped then "0" else stripped

-- | 64 lowercase hex characters for a 32-byte SHA-256 digest, via
-- @base16-bytestring@ (MOD-1, replacing a hand-rolled 'Data.Word.Word8'
-- formatter) — 'Data.ByteString.Base16.encode' always produces lowercase
-- ASCII hex digits, so 'TextEncoding.decodeUtf8' on its result can never
-- fail.
sha256Hex :: BS.ByteString -> Text
sha256Hex = TextEncoding.decodeUtf8 . Base16.encode . SHA256.hash

-- | Joins hash-input fields with @"\\n"@ and SHA-256-hashes the UTF-8
-- encoding — the one piece of plumbing shared by all three formulas
-- below (§2.2); each formula only differs in which fields it joins and
-- which string prefix it uses.
hashFields :: Text -> [Text] -> ImportHash
hashFields prefix fields =
  mkImportHash (prefix <> sha256Hex (TextEncoding.encodeUtf8 (Text.intercalate "\n" fields)))

-- | CAMT.053 Primary rule (§2.2.1): used whenever @\<AcctSvcrRef\>@ (or
-- its entry-level fallback) is present and not the sentinel
-- @"NOTPROVIDED"@.
camt053Hash :: Text -> Text -> Int -> Day -> Cents -> ImportHash
camt053Hash stmtIban acctSvcrRef batchIdx bookingDate amountCents =
  hashFields
    "camt053:v1:"
    [ normalizeAccountId stmtIban
    , acctSvcrRef
    , Text.pack (show batchIdx)
    , isoDate bookingDate
    , showCents amountCents
    ]

-- | CAMT.053 Fallback rule (§2.2.1): used when @\<AcctSvcrRef\>@ is
-- absent or @"NOTPROVIDED"@ — the caller
-- ("Domain.Import.Camt053") is responsible for computing
-- @sameDayOrdinal@ by sorting same-day entries deterministically by
-- @(amountCents, counterpartyIban, payee, remittance)@ first.
camt053FallbackHash :: Text -> Day -> Day -> Cents -> Text -> Text -> Text -> Int -> ImportHash
camt053FallbackHash stmtIban bookingDate valueDate amountCents counterpartyIban payee remittance sameDayOrdinal =
  hashFields
    "camt053-fallback:v1:"
    [ normalizeAccountId stmtIban
    , isoDate bookingDate
    , isoDate valueDate
    , showCents amountCents
    , normalizeAccountId counterpartyIban
    , canonicalWhitespace payee
    , canonicalWhitespace remittance
    , Text.pack (show sameDayOrdinal)
    ]

-- | ABN AMRO @.TAB@\/@.TXT@ rule (§2.2.2): the permanently-fixed
-- pre-\/post-mutation running balance pair is what makes this
-- export-window-invariant, not any row index.
abnTabHash :: Text -> Day -> Day -> Cents -> Cents -> Cents -> Text -> ImportHash
abnTabHash col0Account bookingDate valueDate amountCents startBalanceCents endBalanceCents col7Description =
  hashFields
    "abntab:v1:"
    [ normalizeAccountDigits col0Account
    , isoDate bookingDate
    , isoDate valueDate
    , showCents amountCents
    , showCents startBalanceCents
    , showCents endBalanceCents
    , canonicalWhitespace col7Description
    ]

-- | Track 9 Step API-2's own @POST \/api\/v1\/import\/sync@ rule
-- (@apisync:v1:...@): an external bank-sync caller supplies no stable
-- per-row bank reference of its own either (same reasoning as
-- 'csvRowHash'), only @bookingDate@\/@amountCents@\/@payee@\/
-- @remittance@\/@bankRef@ — deduplication against the target account's
-- existing rows is scoped by the storage layer's own @UNIQUE
-- (account_id, import_hash)@ index (migration @0001_initial.sql@), so
-- this formula itself never needs the account in its own hash input.
apiSyncHash :: Day -> Cents -> Text -> Text -> Maybe Text -> ImportHash
apiSyncHash bookingDate amountCents payee remittance bankRef =
  hashFields
    "apisync:v1:"
    [ isoDate bookingDate
    , showCents amountCents
    , canonicalWhitespace payee
    , canonicalWhitespace remittance
    , canonicalWhitespace (fromMaybe "" bankRef)
    ]

isoDate :: Day -> Text
isoDate = Text.pack . show

showCents :: Cents -> Text
showCents = Text.pack . show . centsValue

-- | Generic CSV rule (Track G Step G-4, @csv:v1:...@): unlike CAMT.053/
-- @.TAB@, an arbitrary bank's CSV export carries no stable per-row bank
-- reference and no running balance pair to key a Primary rule off of —
-- every row therefore takes this one, unconditional
-- "fallback"-shaped rule, keyed on the target account plus the row's
-- own (date, amount, payee, remittance) tuple and an ordinal
-- ("Domain.Import.Csv"'s caller sorts/groups identical tuples and hands
-- back each one's position within its own group, the same
-- @sameDayOrdinal@ idea 'camt053FallbackHash' uses) so two genuinely
-- identical same-day rows (e.g. two identical coffees) still hash
-- differently.
csvRowHash :: Text -> Day -> Cents -> Text -> Text -> Int -> ImportHash
csvRowHash accountRef bookingDate amountCents payee remittance ordinal =
  hashFields
    "csv:v1:"
    [ normalizeAccountId accountRef
    , isoDate bookingDate
    , showCents amountCents
    , canonicalWhitespace payee
    , canonicalWhitespace remittance
    , Text.pack (show ordinal)
    ]

-- | YNAB Register CSV rule (Track G Step G-4, @ynab:v1:...@) — same
-- shape as 'csvRowHash', just its own hash namespace so a YNAB export
-- and a Generic CSV export of the very same underlying bank data never
-- collide on 'Domain.Types.ImportHash' by coincidence.
ynabRowHash :: Text -> Day -> Cents -> Text -> Text -> Int -> ImportHash
ynabRowHash accountRef bookingDate amountCents payee memo ordinal =
  hashFields
    "ynab:v1:"
    [ normalizeAccountId accountRef
    , isoDate bookingDate
    , showCents amountCents
    , canonicalWhitespace payee
    , canonicalWhitespace memo
    , Text.pack (show ordinal)
    ]

-- * Duplicate classification (AUDIT-38: moved out of @Db.Import@ —
-- this was always pure, just stranded next to the 'IO' it has no
-- actual dependency on; "Api.Import.Form"\/@test\/Domain\/ImportSpec.hs@
-- can now both use it directly without ever touching @Db.*@).

-- | Classifies every parsed row against the target account's existing
-- transactions:
--
-- * 'ExactDuplicate' — some existing row on this account already
--   carries exactly this 'Domain.Types.ImportHash' (the @UNIQUE (account_id,
--   import_hash)@ index would reject a second insert of it anyway;
--   classifying it here lets the Import Preview UI show it
--   collapsed\/skipped *before* ever attempting that insert).
-- * 'PossibleDuplicate' — no hash match, but some existing row has the
--   exact same signed amount within +/- 2 days (§2.3's cross-format\/
--   manual-entry soft match) — the UI defaults this to unchecked
--   (skip) rather than silently importing a probable re-entry.
-- * 'NewEntry' — neither of the above.
classifyImportedRows :: [Transaction] -> [ImportedRow] -> [(ImportedRow, DuplicateStatus)]
classifyImportedRows existing = map (classifyOne (buildDupIndex existing))

-- | Every existing transaction's 'Domain.Types.ImportHash' and @(date, amount)@,
-- indexed once per 'classifyImportedRows' call (MOD-2) instead of the
-- @O(existing × rows)@ pair of linear scans ('any'\/'listToMaybe' over
-- the whole @existing@ list, once per imported row) this replaces:
-- @O((existing + rows) log existing)@ overall, each imported row now
-- a handful of 'Set.member'\/'Map.lookup' probes instead of a full
-- scan.
data DupIndex = DupIndex
  { diHashes      :: Set.Set ImportHash
  , diByDayAmount :: Map.Map (Day, Cents) [(TransactionId, Day, Text)]
  }

buildDupIndex :: [Transaction] -> DupIndex
buildDupIndex txs =
  DupIndex
    { diHashes = Set.fromList [h | tx <- txs, h <- maybeToList tx.importHash]
    , diByDayAmount =
        Map.fromListWith
          (flip (++))
          [((tx.date, transactionAmount tx), [(tx.id, tx.date, tx.payee)]) | tx <- txs]
    }

classifyOne :: DupIndex -> ImportedRow -> (ImportedRow, DuplicateStatus)
classifyOne index row
  | Set.member row.importHash index.diHashes = (row, ExactDuplicate)
  | otherwise = case possibleMatch index row of
      Just (tid, day, payee) -> (row, PossibleDuplicate tid day payee)
      Nothing -> (row, NewEntry)

-- | §4.2's internal-transfer dedup rule folds naturally into this
-- same amount-\/date-based soft match: once Checking's import creates
-- /both/ legs of a transfer (hashing only Checking's own leg),
-- Savings' still-unhashed @+€300@ leg is already sitting in
-- @transactions@ — so when Savings' own statement is imported later,
-- its matching @+€300@ row is classified 'PossibleDuplicate' against
-- that exact leg, carrying its 'Domain.Id.TransactionId'. "Api.Import"'s commit
-- step uses that id to attach the new hash to the *existing* leg
-- ('Db.Transaction.attachImportHash') instead of inserting a second
-- transfer pair, rather than this module needing a second,
-- transfer-specific lookup. Probes every day in the +\/- 2 day window
-- at @row@'s own amount (five 'Map.lookup's, same window the original
-- per-row scan checked), then — since each day's own bucket is already
-- in ascending-'Domain.Id.TransactionId' order ('buildDupIndex'’s 'flip (++)')
-- and a 'Data.List.sortOn' is stable — sorts the merged candidates by
-- date so the earliest-dated match wins, exactly matching what a
-- single linear scan over the already date\/id-ordered @existing@ list
-- would have returned first.
possibleMatch :: DupIndex -> ImportedRow -> Maybe (TransactionId, Day, Text)
possibleMatch index row =
  listToMaybe
    ( sortOn
        (\(_, day, _) -> day)
        ( concat
            [ Map.findWithDefault [] (addDays offset row.bookingDate, row.amount) index.diByDayAmount
            | offset <- [-2 .. 2]
            ]
        )
    )

-- * Commit-batch vocabulary (AUDIT-38: moved out of @Db.Import@ — pure
-- data, no reason to live next to the 'IO' that writes it).

-- | What a checked, validated row is about to become — "Api.Import"
-- has already resolved the posted @action@ string into one of these,
-- checking the target category\/account actually exists and isn't
-- archived, before this ever reaches the database.
data CommitAction
  = CommitInflow
  | CommitCategory CategoryId
  | -- | The transfer's *other* account, and — when this row matched an
    -- existing, still-unhashed leg during classification
    -- ('PossibleDuplicate') — that leg's id, to attach to instead of
    -- inserting a fresh pair (§4.2's internal-transfer dedup rule).
    CommitTransfer AccountId (Maybe TransactionId)
  deriving stock (Eq, Show)

-- | One row "Api.Import" has already validated and is ready to write:
-- a non-empty payee, a non-zero amount, and an action whose target
-- (category\/account) is confirmed to exist and be active.
data CommitRowInput = CommitRowInput
  { criDay      :: Day
  , criAmount   :: Cents
  , criPayee    :: Text
  , criHash     :: ImportHash
  , criAction   :: CommitAction
  , criSaveRule :: Bool -- ^ Track G Step G-2's per-row "Save rule for payee" checkbox.
  } deriving stock (Eq, Show)
