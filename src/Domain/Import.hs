{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Shared types for Track C's bank-statement importer: the pure,
-- @ByteString -> Either ImportParseError ParsedStatement@ parsing
-- pipeline's common vocabulary (no 'Domain.Import.Camt053'-\/
-- 'Domain.Import.AbnTab'-specific logic lives here), plus the exact
-- window-invariant 'ImportHash' fingerprint formulas (§2.2 of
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
  , parseEuroCentsFlexible
  , parseIsoDashedDate
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Read as TextRead
import Data.Time (Day, fromGregorianValid)
import Data.Word (Word8)
import Domain.Account (normalizeIban)
import Domain.Types (Cents, ImportHash (..), TransactionId, cents, centsValue, negateCents)

-- | Which of the two ABN AMRO export formats a @POST \/import\/preview@
-- upload turned out to be — auto-detected in "Api.Import" by sniffing
-- the first bytes (@\<Document@ vs. anything else), not chosen by the
-- user.
data StatementFormat = FormatCamt053 | FormatAbnAmroTab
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
-- Used both inside the 'ImportHash' formulas (so two exports that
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

-- | 64 lowercase hex characters for a 32-byte SHA-256 digest — a
-- small, pure 'Word8' formatter instead of pulling in
-- @base16-bytestring@ purely to avoid that package's own version churn
-- across @lts@ snapshots (per the spec's package note).
sha256Hex :: BS.ByteString -> Text
sha256Hex = Text.pack . concatMap byteToHex . BS.unpack . SHA256.hash

byteToHex :: Word8 -> String
byteToHex w = [hexDigit hi, hexDigit lo]
  where
    (hi, lo) = w `divMod` 16
    hexDigit n
      | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- | Joins hash-input fields with @"\\n"@ and SHA-256-hashes the UTF-8
-- encoding — the one piece of plumbing shared by all three formulas
-- below (§2.2); each formula only differs in which fields it joins and
-- which string prefix it uses.
hashFields :: Text -> [Text] -> ImportHash
hashFields prefix fields =
  ImportHash (prefix <> sha256Hex (TextEncoding.encodeUtf8 (Text.intercalate "\n" fields)))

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

isoDate :: Day -> Text
isoDate = Text.pack . show

showCents :: Cents -> Text
showCents = Text.pack . show . centsValue

-- | A euro amount with an optional leading @-@ and either @.@ or @,@
-- as the decimal separator, total and without 'Prelude.read'. Both
-- statement formats are accepted here rather than each format's own
-- parser rejecting the other's separator convention — CAMT.053 always
-- writes a dot (@"1060.00"@), ABN AMRO's @.TAB@ always a comma
-- (@"1250,00"@), and accepting both costs nothing while sidestepping
-- any format-detection edge case in the number itself. (Mirrors
-- "Api.Money"'s @parseSignedEuros@ shape, but written independently
-- here: @Domain\/@ never imports @Api\/@ — see CLAUDE.md
-- "Architecture".)
parseEuroCentsFlexible :: Text -> Maybe Cents
parseEuroCentsFlexible raw0 = do
  let raw = Text.strip raw0
  (negative, unsigned) <- case Text.uncons raw of
    Just ('-', rest) -> Just (True, rest)
    Just _ -> Just (False, raw)
    Nothing -> Nothing
  let normalized = Text.map (\c -> if c == ',' then '.' else c) unsigned
  amt <- case Text.splitOn "." normalized of
    [wholePart] -> centsFromParts wholePart "00"
    [wholePart, fracPart]
      | Text.length fracPart == 1 -> centsFromParts wholePart (fracPart <> "0")
      | Text.length fracPart == 2 -> centsFromParts wholePart fracPart
    _ -> Nothing
  Just (if negative then negateCents amt else amt)
  where
    centsFromParts wholePart fracPart
      | Text.null wholePart = Nothing
      | otherwise = do
          whole <- parseDecimalInt64 wholePart
          frac <- parseDecimalInt64 fracPart
          if whole > 100000000000 then Nothing else Just (cents (whole * 100 + frac))

parseDecimalInt64 :: Text -> Maybe Int64
parseDecimalInt64 t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _ -> Nothing

-- | @"YYYY-MM-DD"@ (CAMT.053's own date format), total and without
-- 'Prelude.read'. Bounded to @[1900, 2200]@ (AUDIT-01/AUDIT-10), the
-- same range 'Domain.Types.mkYearMonth' enforces — without it, a
-- corrupted or malicious statement date could make
-- 'Domain.Budget.monthsThrough' fold over millions of months.
parseIsoDashedDate :: Text -> Maybe Day
parseIsoDashedDate t = case Text.splitOn "-" t of
  [yText, mText, dText] -> do
    y <- parseDecimalInt yText
    m <- parseDecimalInt mText
    d <- parseDecimalInt dText
    if y < 1900 || y > 2200 then Nothing else fromGregorianValid (fromIntegral y) m d
  _ -> Nothing

parseDecimalInt :: Text -> Maybe Int
parseDecimalInt t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _ -> Nothing
