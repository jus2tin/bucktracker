-- | Parses ABN AMRO's headerless, tab-separated @.TAB@\/@.TXT@ export
-- format (§3.3 of @docs\/phases\/track-c-abn-amro-import-spec.md@):
-- total, pure, 'IO'-free (CLAUDE.md "Architecture").
module Domain.Import.AbnTab
  ( parseAbnTab
  , parseAbnDescription
  , decodeBytesTotal
  , splitOnMultiSpace
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day, fromGregorianValid)
import Data.Word (Word8)
import Domain.Account (normalizeIban)
import Domain.Import
  ( ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , StatementFormat (FormatAbnAmroTab)
  , abnTabHash
  , canonicalWhitespace
  , normalizeAccountDigits
  , parseEuroCentsFlexible
  )
import Domain.Types (Cents)

-- | One already-validated row of the 8 tab-separated columns
-- (@[colAcct, colCcy, colTxDate, colStartBal, colEndBal, colValDate,
-- colAmt, colDesc]@), before the description is parsed into a payee\/
-- IBAN\/remittance.
data TabRow = TabRow
  { trAcctRaw  :: Text
  , trBookDay  :: Day
  , trValDay   :: Day
  , trStartBal :: Cents
  , trEndBal   :: Cents
  , trAmount   :: Cents
  , trDesc     :: Text
  }

parseAbnTab :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseAbnTab lbs
  | null nonEmptyLines = Left EmptyStatement
  | otherwise = do
      rows <- traverse (uncurry parseTabLine) (zip [1 ..] nonEmptyLines)
      case (rows, reverse rows) of
        (firstRow : _, finalRow : _) ->
          Right
            ParsedStatement
              { psFormat = FormatAbnAmroTab
              , psAccountRef = normalizeAccountDigits (trAcctRaw firstRow)
              , psOpeningBalance = Just (trStartBal firstRow)
              , psClosingBalance = Just (trEndBal finalRow)
              , psRows = map toImportedRow rows
              }
        _ -> Left EmptyStatement -- unreachable: nonEmptyLines is non-null here, and traverse preserves length
  where
    text = decodeBytesTotal (LBS.toStrict lbs)
    rawLines = map (Text.dropWhileEnd (== '\r')) (Text.splitOn "\n" text)
    nonEmptyLines = filter (not . Text.null) rawLines

parseTabLine :: Int -> Text -> Either ImportParseError TabRow
parseTabLine lineNum line = case Text.splitOn "\t" line of
  [colAcct, colCcy, colTxDate, colStartBal, colEndBal, colValDate, colAmt, colDesc]
    | colCcy /= "EUR" -> Left (UnsupportedCurrency colCcy)
    | otherwise -> do
        bookDay <- requireDate colTxDate
        valDay <- requireDate colValDate
        startBal <- requireAmount colStartBal
        endBal <- requireAmount colEndBal
        amt <- requireAmount colAmt
        if startBal <> amt /= endBal
          then Left (InconsistentRowBalances lineNum)
          else Right (TabRow colAcct bookDay valDay startBal endBal amt colDesc)
  cols -> Left (InvalidTabColumnCount lineNum (length cols))
  where
    requireDate col = maybe (Left (InvalidTabDate lineNum col)) Right (parseYyyymmdd col)
    requireAmount col = maybe (Left (InvalidTabAmount lineNum col)) Right (parseEuroCentsFlexible col)

-- | @"YYYYMMDD"@, total and without 'Prelude.read'.
parseYyyymmdd :: Text -> Maybe Day
parseYyyymmdd t
  | Text.length t /= 8 = Nothing
  | otherwise =
      let (yText, rest1) = Text.splitAt 4 t
          (mText, dText) = Text.splitAt 2 rest1
      in dateFromDigitParts yText mText dText

-- | Bounded to @[1900, 2200]@ (AUDIT-01/AUDIT-10) — see
-- 'Domain.Import.parseIsoDashedDate' for why.
dateFromDigitParts :: Text -> Text -> Text -> Maybe Day
dateFromDigitParts yText mText dText = do
  y <- decimalText yText
  m <- decimalText mText
  d <- decimalText dText
  if y < 1900 || y > 2200 then Nothing else fromGregorianValid (fromIntegral (y :: Int)) m d
  where
    decimalText s
      | Text.null s || not (Text.all isDigit s) = Nothing
      | otherwise = Just (textToInt s)
    textToInt = Text.foldl' (\acc c -> acc * 10 + (fromEnum c - fromEnum '0')) 0

toImportedRow :: TabRow -> ImportedRow
toImportedRow row =
  ImportedRow
    { irBookingDate = trBookDay row
    , irValueDate = trValDay row
    , irAmount = trAmount row
    , irSuggestedPayee = payee
    , irCounterpartyIban = iban >>= normalizeIban
    , irRemittance = remittance
    , irBankTxCode = Nothing
    , irImportHash =
        abnTabHash (trAcctRaw row) (trBookDay row) (trValDay row) (trAmount row) (trStartBal row) (trEndBal row) (trDesc row)
    }
  where
    (payee, iban, remittance) = parseAbnDescription (trDesc row)

-- | Extracts @(suggestedPayee, maybeCounterpartyIban, cleanRemittance)@
-- from ABN AMRO's free-text description column — shared by both
-- @.TAB@ rows and "Domain.Import.Camt053"'s POS-merchant fallback
-- (@\<AddtlNtryInf\>@ carries the exact same @"BEA, ..."@ string).
parseAbnDescription :: Text -> (Text, Maybe Text, Text)
parseAbnDescription desc
  | "/TRTP/" `Text.isPrefixOf` desc = parseSlashTagged desc
  | "BEA" `Text.isPrefixOf` desc || "GEA" `Text.isPrefixOf` desc = parseCardTerminal desc
  | otherwise = parseLegacyOrFreeText desc

-- Pattern A: "/TRTP/.../IBAN/.../NAME/.../REMI/.../EREF/.../MARF/..."
parseSlashTagged :: Text -> (Text, Maybe Text, Text)
parseSlashTagged desc =
  (payee, iban, remittance)
  where
    kvs = toPairs (drop 1 (Text.splitOn "/" desc)) -- `drop 1`: desc starts with "/", so splitOn yields a leading ""
    look k = Text.strip <$> lookup k kvs
    payee = fromMaybe "" (look "NAME")
    iban = look "IBAN"
    remi = look "REMI"
    eref = look "EREF"
    marf = look "MARF"
    trtp = look "TRTP"
    remittancePieces =
      [r | Just r <- [remi], not (Text.null r)]
        ++ [("Ref: " <> e) | Just e <- [eref], not (Text.null e), e /= "NOTPROVIDED"]
        ++ [("Mandate: " <> m) | Just m <- [marf], not (Text.null m)]
    remittance
      | not (null remittancePieces) = Text.intercalate " — " remittancePieces
      | otherwise = fromMaybe "" trtp

toPairs :: [Text] -> [(Text, Text)]
toPairs (k : v : rest) = (k, v) : toPairs rest
toPairs _ = []

-- Pattern B: "BEA, Betaalpas               Albert Heijn 1492,PAS104          NR:...       UTRECHT"
parseCardTerminal :: Text -> (Text, Maybe Text, Text)
parseCardTerminal desc = (payee, Nothing, canonicalWhitespace desc)
  where
    merchantSegment = case splitOnMultiSpace desc of
      (_ : s : _) -> s
      _ -> ""
    payee = stripPasSuffix merchantSegment

-- | Strips a trailing @",PAS" <> digits@ card-terminal suffix (e.g.
-- @"Albert Heijn 1492,PAS104"@ -> @"Albert Heijn 1492"@), leaving the
-- segment unchanged when that exact suffix shape isn't present.
stripPasSuffix :: Text -> Text
stripPasSuffix seg
  | not (Text.null before) && not (Text.null after) && Text.all isDigit after = Text.dropEnd 4 before
  | otherwise = seg
  where
    (before, after) = Text.breakOnEnd ",PAS" seg

-- Pattern C: legacy "SEPA Overboeking"/"SEPA Incasso" multi-space
-- blocks or free text — a best-effort fallback (no golden fixture
-- exercises this path; every sample row is either slash-tagged or a
-- card-terminal line).
parseLegacyOrFreeText :: Text -> (Text, Maybe Text, Text)
parseLegacyOrFreeText desc = (payee, iban, clean)
  where
    clean = canonicalWhitespace desc
    iban = extractLabeled "IBAN:" clean
    name = extractLabeled "Naam:" clean <|> extractLabeled "Omschrijving:" clean
    payee = fromMaybe (Text.take 60 clean) name

extractLabeled :: Text -> Text -> Maybe Text
extractLabeled label haystack = case Text.breakOn label haystack of
  (_, rest)
    | Text.null rest -> Nothing
    | otherwise ->
        let afterLabel = Text.strip (Text.drop (Text.length label) rest)
            value = Text.strip (fst (Text.breakOn "  " afterLabel))
        in if Text.null value then Nothing else Just value

-- | Splits on every run of 2+ consecutive spaces (ABN AMRO's
-- fixed-width description columns), keeping single spaces inside a
-- segment intact — unlike 'Data.Text.words', which would also split
-- @"Albert Heijn 1492"@ into three separate words.
splitOnMultiSpace :: Text -> [Text]
splitOnMultiSpace = filter (not . Text.null) . go
  where
    go t
      | Text.null t = []
      | otherwise =
          let (seg, rest) = Text.breakOn "  " t
          in if Text.null rest
               then [Text.strip seg]
               else Text.strip seg : go (Text.dropWhile (== ' ') rest)

-- | 'Data.Text.Encoding.decodeUtf8'' first; on failure, decodes
-- byte-by-byte as Windows-1252 (never ISO-8859-1 directly — the two
-- only differ in the @0x80..0x9F@ range, which Windows-1252 fills with
-- printable punctuation/currency rather than C1 control codes). Total:
-- every 'Data.Word.Word8' has *some* mapping, so this never throws.
decodeBytesTotal :: BS.ByteString -> Text
decodeBytesTotal bytes = case TextEncoding.decodeUtf8' bytes of
  Right t -> t
  Left _ -> Text.pack (map decodeCp1252Byte (BS.unpack bytes))

decodeCp1252Byte :: Word8 -> Char
decodeCp1252Byte b
  | b < 0x80 = toEnum (fromIntegral b)
  | b >= 0xA0 = toEnum (fromIntegral b)
  | otherwise = cp1252HighByte b

-- | The @0x80..0x9F@ block where Windows-1252 diverges from Latin-1.
-- Code points ABN AMRO's exports are never expected to actually use
-- (e.g. 0x81, 0x8D, 0x8F, 0x90, 0x9D are unassigned in the real
-- Windows-1252 table) fall back to their own byte value — still total,
-- never a crash, just not a "real" character if one ever appears.
cp1252HighByte :: Word8 -> Char
cp1252HighByte b = case b of
  0x80 -> '\x20AC'
  0x82 -> '\x201A'
  0x83 -> '\x0192'
  0x84 -> '\x201E'
  0x85 -> '\x2026'
  0x86 -> '\x2020'
  0x87 -> '\x2021'
  0x88 -> '\x02C6'
  0x89 -> '\x2030'
  0x8A -> '\x0160'
  0x8B -> '\x2039'
  0x8C -> '\x0152'
  0x8E -> '\x017D'
  0x91 -> '\x2018'
  0x92 -> '\x2019'
  0x93 -> '\x201C'
  0x94 -> '\x201D'
  0x95 -> '\x2022'
  0x96 -> '\x2013'
  0x97 -> '\x2014'
  0x98 -> '\x02DC'
  0x99 -> '\x2122'
  0x9A -> '\x0161'
  0x9B -> '\x203A'
  0x9C -> '\x0153'
  0x9E -> '\x017E'
  0x9F -> '\x0178'
  other -> toEnum (fromIntegral other)
