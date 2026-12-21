-- | Track G Step G-4's generic, configurable CSV importer: a pure
-- RFC 4180 tokenizer plus two built-in, header-name-driven column
-- mapping presets ("Generic CSV" for common EU-bank exports, and
-- YNAB's own "Register" CSV export) — both producing the exact same
-- 'Domain.Import.ParsedStatement'\/'Domain.Import.ImportedRow' shape
-- "Domain.Import.Camt053"\/"Domain.Import.AbnTab" already do, so every
-- downstream consumer ("Db.Import"'s duplicate classification and
-- commit pipeline, "Api.Import"'s preview table) needs no format-
-- specific branch of its own. Total, 'IO'-free (CLAUDE.md
-- "Architecture") — never throws, however malformed the upload.
module Domain.Import.Csv
  ( CsvPreset (..)
  , detectCsvPreset
  , parseCsv
  , parseGenericCsv
  , parseYnabCsv
  , parseCsvRows
  , sniffDelimiter
  , parseCsvDate
  ) where

import Data.List (groupBy, sortOn)
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, fromGregorianValid)

import Domain.Import
  ( ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , StatementFormat (FormatCsv, FormatYnab)
  , canonicalWhitespace
  , csvRowHash
  , ynabRowHash
  )
import Domain.Import.AbnTab (decodeBytesTotal)
import Domain.Money (parseSignedEuros)
import Domain.Parse (parseStrictInt)
import Domain.Types (Cents, ImportHash, centsValue, ibanToText, mkIban, negateCents, zeroCents)

-- | The two built-in column-mapping presets a @\/import@ upload can be
-- recognized as (or explicitly told it is, via "Api.Import"'s own
-- format-selector form field) — see 'detectCsvPreset'.
data CsvPreset = PresetGenericEuBank | PresetYnabRegister
  deriving stock (Eq, Show)

-- * RFC 4180 tokenizing

-- | Splits an already-decoded CSV document into rows of unquoted,
-- unescaped field text, given its delimiter (',' or ';', see
-- 'sniffDelimiter'). Handles quoted fields (a literal delimiter,
-- @\\r@\/@\\n@, or doubled @\"\"@ escape inside the quotes), bare
-- @\\r\\n@\/@\\n@ line endings, and a trailing line break without
-- emitting a spurious final empty row. Total: a field that opens a
-- quote but never closes it simply consumes to the end of input rather
-- than throwing, and a literal @\"@ appearing anywhere other than a
-- field's very first character is treated as an ordinary character
-- (a deliberate simplification — every golden fixture and every real
-- bank/YNAB export quotes a field from its first character or not at
-- all).
--
-- Works on whole 'Text' slices ('Text.break' up to the next character
-- that means anything) instead of unpacking the upload into a 'String'
-- (AUDIT-43): a typical field is one slice of the input, so it costs
-- no per-character allocation at all. The returned fields therefore
-- share the upload's own buffer rather than copying out of it.
parseCsvRows :: Char -> Text -> [[Text]]
parseCsvRows delim input = unquoted [] [] (fromMaybe input (Text.stripPrefix "\xFEFF" input))
  where
    isSpecial c = c == '"' || c == delim || c == '\r' || c == '\n'

    -- Both states carry the current field's slices and the current
    -- row's fields, each in reverse. 'addSlice' never stores an empty
    -- slice, so @null slices@ means exactly "this field is still empty"
    -- — what decides whether a quote opens a quoted field.
    unquoted slices row t = case Text.uncons rest of
      Nothing -> atEnd slices' row
      Just (c, rest')
        | c == '"' -> if null slices' then quoted slices' row rest' else unquoted ("\"" : slices') row rest'
        | c == delim -> unquoted [] (joinSlices slices' : row) rest'
        | c == '\r' -> unquoted slices' row rest'
        | otherwise -> reverse (joinSlices slices' : row) : unquoted [] [] rest' -- '\n', the only other special character
      where
        (plain, rest) = Text.break isSpecial t
        slices' = addSlice plain slices

    quoted slices row t = case Text.uncons rest of
      Nothing -> atEnd slices' row
      Just (_, afterQuote) -> case Text.stripPrefix "\"" afterQuote of
        Just rest' -> quoted ("\"" : slices') row rest'
        Nothing -> unquoted slices' row afterQuote
      where
        (plain, rest) = Text.break (== '"') t
        slices' = addSlice plain slices

    atEnd [] [] = []
    atEnd slices row = [reverse (joinSlices slices : row)]

    addSlice slice slices
      | Text.null slice = slices
      | otherwise = slice : slices

    joinSlices [slice] = slice
    joinSlices slices = Text.concat (reverse slices)

-- | Counts @;@ against @,@ in the document's own first line (up to the
-- first @\\r@\/@\\n@) and picks whichever is more common — every real
-- export's header row uses its own delimiter consistently and far more
-- often than the other character happens to appear incidentally inside
-- a quoted header name.
sniffDelimiter :: Text -> Char
sniffDelimiter text
  | semicolons > commas = ';'
  | otherwise = ','
  where
    firstLine = Text.takeWhile (\c -> c /= '\n' && c /= '\r') text
    semicolons = Text.count ";" firstLine
    commas = Text.count "," firstLine

normalizeHeader :: Text -> Text
normalizeHeader = Text.toLower . Text.strip

findCol :: [Text] -> [Text] -> Maybe Int
findCol normalizedHeaders synonyms = listToMaybe [i | (i, h) <- zip [0 ..] normalizedHeaders, h `elem` synonyms]

rowField :: Int -> [Text] -> Maybe Text
rowField i row = listToMaybe (drop i row)

-- | Reads a field by its distance from the *end* of @row@ (0 = the
-- row's own last field) rather than a fixed index from the front —
-- see @ycOutflowFromEnd@ for why: a real YNAB "Register" export can
-- drop its @Category@ cell entirely on a row with no subcategory
-- (never leaving it blank), shifting every column after it one slot
-- to the left, while @Outflow@\/@Inflow@\/@Cleared@ stay reliably the
-- row's own last few fields regardless.
rowFieldFromEnd :: Int -> [Text] -> Maybe Text
rowFieldFromEnd offsetFromEnd row
  | i < 0 = Nothing
  | otherwise = rowField i row
  where
    i = length row - 1 - offsetFromEnd

isBlankRow :: [Text] -> Bool
isBlankRow = all (Text.null . Text.strip)

dateHeaderSynonyms, payeeHeaderSynonyms, amountHeaderSynonyms, directionHeaderSynonyms :: [Text]
dateHeaderSynonyms = ["datum", "date", "transactiedatum", "boekdatum"]
payeeHeaderSynonyms = ["naam / omschrijving", "naam/omschrijving", "payee", "omschrijving", "name", "tegenpartij"]
amountHeaderSynonyms = ["bedrag (eur)", "bedrag", "amount", "amount (eur)"]
directionHeaderSynonyms = ["af bij", "af/bij"]

-- | Detects which (if either) built-in preset an uploaded file's own
-- header row matches: the exact YNAB Register CSV column set, or the
-- Generic CSV preset's own minimum requirement (a date column, a
-- payee column, and either a signed amount column or a Credit\/Debit
-- pair). 'Nothing' means "Api.Import" should fall back to its other
-- auto-detected formats instead.
detectCsvPreset :: LBS.ByteString -> Maybe CsvPreset
detectCsvPreset bytes = do
  let text = decodeBytesTotal (LBS.toStrict bytes)
      delim = sniffDelimiter text
  headerRow <- listToMaybe (parseCsvRows delim text)
  presetFromHeaders (map normalizeHeader headerRow)

presetFromHeaders :: [Text] -> Maybe CsvPreset
presetFromHeaders normalized
  | isYnabHeaderSet = Just PresetYnabRegister
  | isGenericHeaderSet = Just PresetGenericEuBank
  | otherwise = Nothing
  where
    isYnabHeaderSet = all (`elem` normalized) ["date", "payee", "outflow", "inflow"]
    isGenericHeaderSet =
      any (`elem` normalized) dateHeaderSynonyms
        && any (`elem` normalized) payeeHeaderSynonyms
        && (any (`elem` normalized) amountHeaderSynonyms || (hasCol "credit" && hasCol "debit"))
    hasCol c = c `elem` normalized

-- | Parses with an already-chosen preset — either auto-detected
-- ('detectCsvPreset') or forced via "Api.Import"'s own format-selector
-- form field.
parseCsv :: CsvPreset -> LBS.ByteString -> Either ImportParseError ParsedStatement
parseCsv PresetGenericEuBank = parseGenericCsv
parseCsv PresetYnabRegister = parseYnabCsv

-- | @"YYYY-MM-DD"@, @"DD-MM-YYYY"@, or a bare @"YYYYMMDD"@ (ING NL's own
-- convention, no separator at all) — total, bounded to years
-- @[1900, 2200]@ like every other date parser in "Domain.*" (AUDIT-10-
-- style).
parseCsvDate :: Text -> Maybe Day
parseCsvDate raw
  | Text.length stripped == 8, Text.all isDigit stripped =
      ymd (Text.take 4 stripped) (Text.take 2 (Text.drop 4 stripped)) (Text.take 2 (Text.drop 6 stripped))
  | otherwise = case Text.splitOn "-" stripped of
      [a, b, c]
        | Text.length a == 4 -> ymd a b c -- YYYY-MM-DD
        | Text.length c == 4 -> ymd c b a -- DD-MM-YYYY
      _ -> Nothing
  where
    stripped = Text.strip raw
    ymd y m d = do
      yi <- parseStrictInt 1900 2200 y
      mi <- parseStrictInt 1 12 m
      di <- parseStrictInt 1 31 d
      fromGregorianValid (fromIntegral yi) mi di

-- | Strips every @€@ (and surrounding whitespace) — YNAB's own export
-- prefixes every euro cell with it (@"€78.40"@); 'Domain.Money.parseSignedEuros'
-- itself only understands a bare decimal.
stripEuroSign :: Text -> Text
stripEuroSign = Text.strip . Text.filter (/= '€')

centsAbs :: Cents -> Cents
centsAbs c
  | centsValue c < 0 = negateCents c
  | otherwise = c

-- | A Credit\/Debit (or empty-string) magnitude cell: blank parses as
-- zero (the usual shape of a Credit\/Debit pair, where exactly one of
-- the two columns is populated per row) rather than a parse failure.
parseMagnitudeOrZero :: Int -> Text -> Either ImportParseError Cents
parseMagnitudeOrZero lineNum raw
  | Text.null (Text.strip raw) = Right zeroCents
  | otherwise =
      maybe (Left (InvalidCsvRow lineNum ("unparseable amount: " <> raw))) (Right . centsAbs) (parseSignedEuros (stripEuroSign raw))

-- * One already-parsed, not-yet-hashed row shared by both presets

data RawCsvRow = RawCsvRow
  { rcBookingDate      :: Day
  , rcAmount           :: Cents
  , rcPayee            :: Text
  , rcCounterpartyIban :: Maybe Text
  , rcRemittance       :: Text
  , rcBankTxCode       :: Maybe Text
  , rcOwnAccount       :: Maybe Text
  }

-- | Assigns each row's 'Domain.Types.ImportHash' via @hashFn@, then
-- restores the original file order — mirrors
-- "Domain.Import.Camt053"'s own @finalize@\/@ordinalsForTuple@: rows
-- are grouped (stably sorted) by their full @(date, amount, payee,
-- remittance)@ tuple purely to number genuinely identical rows
-- 0, 1, 2, ... within their own group (so two identical same-day rows
-- never collapse onto the same hash), then the whole list is restored
-- to input order by its own original index.
buildRows :: (Text -> Day -> Cents -> Text -> Text -> Int -> ImportHash) -> Text -> [RawCsvRow] -> [ImportedRow]
buildRows hashFn accountRef raws = map snd (sortOn fst indexedPairs)
  where
    indexed = zip [0 :: Int ..] raws
    groups = groupBy sameTuple (sortOn tupleKey indexed)
    sameTuple a b = tupleKey a == tupleKey b
    tupleKey (_, r) = (r.rcBookingDate, r.rcAmount, canonicalWhitespace r.rcPayee, canonicalWhitespace r.rcRemittance)
    indexedPairs =
      [ (idx, toImportedRow r (hashFn accountRef r.rcBookingDate r.rcAmount r.rcPayee r.rcRemittance ord))
      | grp <- groups
      , (ord, (idx, r)) <- zip [0 :: Int ..] grp
      ]

toImportedRow :: RawCsvRow -> ImportHash -> ImportedRow
toImportedRow r h =
  ImportedRow
    { bookingDate = r.rcBookingDate
    , valueDate = r.rcBookingDate
    , amount = r.rcAmount
    , suggestedPayee = r.rcPayee
    , counterpartyIban = r.rcCounterpartyIban
    , remittance = r.rcRemittance
    , bankTxCode = r.rcBankTxCode
    , importHash = h
    }

resolveOwnAccountRef :: [RawCsvRow] -> Text
resolveOwnAccountRef raws = fromMaybe "" (listToMaybe [a | r <- raws, Just a <- [r.rcOwnAccount], not (Text.null (Text.strip a))])

-- * Generic CSV preset

data GenericColumns = GenericColumns
  { gcDate         :: Int
  , gcPayee        :: Int
  , gcOwnAccount   :: Maybe Int
  , gcCounterparty :: Maybe Int
  , gcCode         :: Maybe Int
  , gcDirection    :: Maybe Int
  , gcAmount       :: Maybe Int
  , gcCredit       :: Maybe Int
  , gcDebit        :: Maybe Int
  , gcRemittance   :: Maybe Int
  }

resolveGenericColumns :: [Text] -> Maybe GenericColumns
resolveGenericColumns normalized = do
  dateIdx <- findCol normalized dateHeaderSynonyms
  payeeIdx <- findCol normalized payeeHeaderSynonyms
  let amountIdx = findCol normalized amountHeaderSynonyms
      creditIdx = findCol normalized ["credit"]
      debitIdx = findCol normalized ["debit"]
  if isNothing amountIdx && (isNothing creditIdx || isNothing debitIdx)
    then Nothing
    else
      Just
        GenericColumns
          { gcDate = dateIdx
          , gcPayee = payeeIdx
          , gcOwnAccount = findCol normalized ["rekening", "account", "iban"]
          , gcCounterparty = findCol normalized ["tegenrekening", "counterparty iban", "counterparty"]
          , gcCode = findCol normalized ["code"]
          , gcDirection = findCol normalized directionHeaderSynonyms
          , gcAmount = amountIdx
          , gcCredit = creditIdx
          , gcDebit = debitIdx
          , gcRemittance = findCol normalized ["mededelingen", "memo", "notes", "description"]
          }

parseGenericCsv :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseGenericCsv bytes = do
  let text = decodeBytesTotal (LBS.toStrict bytes)
      delim = sniffDelimiter text
  (headerRow, dataRows) <- case parseCsvRows delim text of
    (h : rs) -> Right (h, filter (not . isBlankRow) rs)
    [] -> Left EmptyStatement
  cols <- maybe (Left UnrecognizedCsvHeaders) Right (resolveGenericColumns (map normalizeHeader headerRow))
  raws <- traverse (uncurry (genericRowFrom cols)) (zip [1 :: Int ..] dataRows)
  if null raws
    then Left EmptyStatement
    else
      let accountRef = resolveOwnAccountRef raws
      in Right
           ParsedStatement
             { format = FormatCsv
             , accountRef = accountRef
             , openingBalance = Nothing
             , closingBalance = Nothing
             , rows = buildRows csvRowHash accountRef raws
             }

genericRowFrom :: GenericColumns -> Int -> [Text] -> Either ImportParseError RawCsvRow
genericRowFrom cols lineNum row = do
  dateText <- requireField cols.gcDate
  day <- maybe (Left (InvalidCsvRow lineNum ("unparseable date: " <> dateText))) Right (parseCsvDate dateText)
  payeeText <- requireField cols.gcPayee
  amt <- resolveAmount
  let counterparty = optField cols.gcCounterparty >>= (fmap ibanToText . mkIban)
  Right
    RawCsvRow
      { rcBookingDate = day
      , rcAmount = amt
      , rcPayee = Text.strip payeeText
      , rcCounterpartyIban = counterparty
      , rcRemittance = fromMaybe "" (optField cols.gcRemittance)
      , rcBankTxCode = optField cols.gcCode
      , rcOwnAccount = optField cols.gcOwnAccount
      }
  where
    requireField idx = maybe (Left (InvalidCsvRow lineNum "missing required column value")) Right (rowField idx row)
    optField = \case
      Nothing -> Nothing
      Just idx -> rowField idx row

    resolveAmount
      | Just ai <- cols.gcAmount = do
          magText <- requireField ai
          signedAmt <-
            maybe
              (Left (InvalidCsvRow lineNum ("unparseable amount: " <> magText)))
              Right
              (parseSignedEuros (stripEuroSign magText))
          case cols.gcDirection of
            -- No direction column at all: the Amount column is already
            -- signed (TG4-01) -- taking its magnitude here silently
            -- turned every negative expense into a positive inflow.
            Nothing -> Right signedAmt
            Just di -> requireField di >>= applyDirection lineNum (centsAbs signedAmt)
      | Just ci <- cols.gcCredit, Just di <- cols.gcDebit = do
          creditAmt <- parseMagnitudeOrZero lineNum (fromMaybe "" (rowField ci row))
          debitAmt <- parseMagnitudeOrZero lineNum (fromMaybe "" (rowField di row))
          Right (creditAmt <> negateCents debitAmt)
      | otherwise = Left (InvalidCsvRow lineNum "no amount column configured")

applyDirection :: Int -> Cents -> Text -> Either ImportParseError Cents
applyDirection lineNum magnitude dirText = case Text.toLower (Text.strip dirText) of
  t
    | t `elem` ["af", "debit", "d", "-"] -> Right (negateCents magnitude)
    | t `elem` ["bij", "credit", "c", "+"] -> Right magnitude
    | otherwise -> Left (InvalidCsvRow lineNum ("unrecognized direction: " <> dirText))

-- * YNAB Register CSV preset

-- | @ycMemo@\/@ycOutflow@\/@ycInflow@ are stored as an offset from the
-- /end/ of the header row, not a fixed index from the front — see
-- 'rowFieldFromEnd'.
data YnabColumns = YnabColumns
  { ycAccount :: Int
  , ycDate    :: Int
  , ycPayee   :: Int
  , ycMemo    :: Maybe Int
  , ycOutflow :: Int
  , ycInflow  :: Int
  }

resolveYnabColumns :: [Text] -> Maybe YnabColumns
resolveYnabColumns normalized =
  YnabColumns
    <$> findCol normalized ["account"]
    <*> findCol normalized ["date"]
    <*> findCol normalized ["payee"]
    <*> pure (offsetFromEnd <$> findCol normalized ["memo"])
    <*> (offsetFromEnd <$> findCol normalized ["outflow"])
    <*> (offsetFromEnd <$> findCol normalized ["inflow"])
  where
    offsetFromEnd idx = length normalized - 1 - idx

parseYnabCsv :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseYnabCsv bytes = do
  let text = decodeBytesTotal (LBS.toStrict bytes)
      delim = sniffDelimiter text
  (headerRow, dataRows) <- case parseCsvRows delim text of
    (h : rs) -> Right (h, filter (not . isBlankRow) rs)
    [] -> Left EmptyStatement
  cols <- maybe (Left UnrecognizedCsvHeaders) Right (resolveYnabColumns (map normalizeHeader headerRow))
  raws <- traverse (uncurry (ynabRowFrom cols)) (zip [1 :: Int ..] dataRows)
  if null raws
    then Left EmptyStatement
    else
      let accountRef = resolveOwnAccountRef raws
      in Right
           ParsedStatement
             { format = FormatYnab
             , accountRef = accountRef
             , openingBalance = Nothing
             , closingBalance = Nothing
             , rows = buildRows ynabRowHash accountRef raws
             }

ynabRowFrom :: YnabColumns -> Int -> [Text] -> Either ImportParseError RawCsvRow
ynabRowFrom cols lineNum row = do
  acct <- requireField cols.ycAccount
  dateText <- requireField cols.ycDate
  day <- maybe (Left (InvalidCsvRow lineNum ("unparseable date: " <> dateText))) Right (parseCsvDate dateText)
  payeeText <- requireField cols.ycPayee
  outflowText <- requireFromEnd cols.ycOutflow
  inflowText <- requireFromEnd cols.ycInflow
  outflow <- parseMagnitudeOrZero lineNum (stripEuroSign outflowText)
  inflow <- parseMagnitudeOrZero lineNum (stripEuroSign inflowText)
  Right
    RawCsvRow
      { rcBookingDate = day
      , rcAmount = inflow <> negateCents outflow
      , rcPayee = Text.strip payeeText
      , rcCounterpartyIban = Nothing
      , rcRemittance = fromMaybe "" (cols.ycMemo >>= \o -> rowFieldFromEnd o row)
      , rcBankTxCode = Nothing
      , rcOwnAccount = Just acct
      }
  where
    requireField idx = maybe (Left (InvalidCsvRow lineNum "missing required column value")) Right (rowField idx row)
    requireFromEnd offsetFromEnd = maybe (Left (InvalidCsvRow lineNum "missing required column value")) Right (rowFieldFromEnd offsetFromEnd row)
