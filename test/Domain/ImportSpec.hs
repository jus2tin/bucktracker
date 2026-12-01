module Domain.ImportSpec (spec) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.List (find, nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day, fromGregorian, toGregorian)
import Data.Word (Word8)
import Domain.Import
  ( ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  )
import Domain.Gen (genOverflowDigits)
import Domain.Import.AbnTab (decodeBytesTotal, parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
import Domain.Money (centsToEuroText)
import Domain.Parse (parseIsoDashedDate)
import Domain.Types (Cents, cents)
import Test.Hspec
import Test.QuickCheck

camt053Path, sampleTabPath, overlapTabPath :: FilePath
camt053Path = "test/fixtures/abn-amro/abn_amro_sample.camt053.xml"
sampleTabPath = "test/fixtures/abn-amro/abn_amro_sample.tab"
overlapTabPath = "test/fixtures/abn-amro/abn_amro_overlap_window2.tab"

spec :: Spec
spec = do
  describe "parseCamt053 (golden fixture: abn_amro_sample.camt053.xml)" $ do
    it "parses all 7 entries, with the statement's own IBAN and OPBD/CLBD balances" $ do
      bytes <- LBS.readFile camt053Path
      case parseCamt053 bytes of
        Left err -> expectationFailure ("expected a successful parse, got " <> show err)
        Right stmt -> do
          stmt.accountRef `shouldBe` "NL91ABNA0417164300"
          stmt.openingBalance `shouldBe` Just (cents 106000)
          stmt.closingBalance `shouldBe` Just (cents 362744)
          length stmt.rows `shouldBe` 7

    it "case 1: incoming salary SEPA Credit Transfer (+3250.00), payee from Dbtr/Nm" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 1) (cents 325000) rows
      row.suggestedPayee `shouldBe` "Noordzee Tech B.V."
      row.bankTxCode `shouldBe` Just "PMNT-ICDT-ESCT"

    it "case 2: SEPA Direct Debit utility bill (-145.80), multi-line Ustrd joined with the mandate" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 5) (cents (-14580)) rows
      row.suggestedPayee `shouldBe` "GroeneStroom Energie N.V."
      row.remittance `shouldBe` "Termijnbedrag stroom en gas november 2026 — Klantnummer 880192"

    it "case 3: iDEAL payment (-59.95) with a structured CdtrRefInf reference" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 12) (cents (-5995)) rows
      row.suggestedPayee `shouldBe` "Bol.com B.V. via Buckaroo"
      row.remittance `shouldBe` "Ref: 4000123498761234"

    it "cases 4 & 5: two identical same-day POS coffees never collapse into one ImportHash" $ do
      rows <- parsedRows camt053Path
      let coffees = filter (\r -> r.bookingDate == fromGregorian 2026 11 15 && r.amount == cents (-340)) rows
      length coffees `shouldBe` 2
      map (.suggestedPayee) coffees `shouldBe` ["Café De Bruin", "Café De Bruin"]
      length (nub (map (.importHash) coffees)) `shouldBe` 2

    it "case 6: internal transfer to the Savings IBAN carries the counterparty IBAN" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 20) (cents (-50000)) rows
      row.counterpartyIban `shouldBe` Just "NL37ABNA0417164399"

    it "case 7: merchant refund (+29.99) with multi-line remittance" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 24) (cents 2999) rows
      row.suggestedPayee `shouldBe` "Nordic Apparel Retouren"
      row.remittance `shouldBe` "Retour order ORD-88412 — Wollen trui maat M"

  describe "parseAbnTab (golden fixture: abn_amro_sample.tab)" $ do
    it "parses all 7 rows, with the account digits and running opening/closing balances" $ do
      bytes <- LBS.readFile sampleTabPath
      case parseAbnTab bytes of
        Left err -> expectationFailure ("expected a successful parse, got " <> show err)
        Right stmt -> do
          stmt.accountRef `shouldBe` "417164300"
          stmt.openingBalance `shouldBe` Just (cents 106000)
          stmt.closingBalance `shouldBe` Just (cents 362744)
          length stmt.rows `shouldBe` 7

    it "extracts /TRTP/.../NAME/.../REMI/... fields from the slash-tagged description" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 1) (cents 325000) rows
      row.suggestedPayee `shouldBe` "Noordzee Tech B.V."
      row.remittance `shouldBe` "Salaris november 2026 personeelsnr 1042 — Ref: SAL-2026-11-0042"

    it "extracts the mandate id into the remittance for a SEPA Incasso row" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 5) (cents (-14580)) rows
      row.remittance `shouldBe` "Termijnbedrag stroom en gas november 2026 Klantnummer 880192 — Ref: INV-GS-2026-11 — Mandate: MNDT-994812"

    it "strips the ',PAS104' card-terminal suffix from a BEA merchant name" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 15) (cents (-340)) rows
      row.suggestedPayee `shouldBe` "Café De Bruin"

    it "two identical same-day BEA coffees never collapse into one ImportHash (the running balance pair differs)" $ do
      rows <- parsedRows sampleTabPath
      let coffees = filter (\r -> r.bookingDate == fromGregorian 2026 11 15 && r.amount == cents (-340)) rows
      length coffees `shouldBe` 2
      length (nub (map (.importHash) coffees)) `shouldBe` 2

  describe "ImportHash window invariance (golden fixtures: overlapping export windows)" $ do
    it "the same real transaction re-exported in a later, shifted window hashes identically" $ do
      sampleRows <- parsedRows sampleTabPath
      overlapRows <- parsedRows overlapTabPath

      -- abn_amro_overlap_window2.tab rows 1-5 are the exact same bank
      -- entries as abn_amro_sample.tab rows 3-7 (§5, cases 3/4/5/6/7) —
      -- same dates, amounts, and running balances, just re-exported in
      -- a window that starts later. Their ImportHash must therefore be
      -- byte-for-byte identical, or a re-import would double-book them.
      let sameTransaction day amt = (findRowOrFail' day amt sampleRows, findRowOrFail' day amt overlapRows)

      mapM_
        (\(day, amt) -> do
            let (sampleRow, overlapRow) = sameTransaction day amt
            case (sampleRow, overlapRow) of
              (Just s, Just o) -> s.importHash `shouldBe` o.importHash
              _ -> expectationFailure ("expected both windows to contain the row for " <> show (day, amt)))
        [ (fromGregorian 2026 11 12, cents (-5995)) -- case 3: iDEAL
        , (fromGregorian 2026 11 20, cents (-50000)) -- case 6: transfer
        , (fromGregorian 2026 11 24, cents 2999) -- case 7: refund
        ]

      -- Cases 4 & 5 (the two identical coffees) need their own check,
      -- since "find the row for this day/amount" is ambiguous between
      -- them — this is exactly the scenario invariance has to survive.
      let sampleCoffees = filter (\r -> r.bookingDate == fromGregorian 2026 11 15 && r.amount == cents (-340)) sampleRows
          overlapCoffees = filter (\r -> r.bookingDate == fromGregorian 2026 11 15 && r.amount == cents (-340)) overlapRows
      map (.importHash) sampleCoffees `shouldMatchList` map (.importHash) overlapCoffees

    it "case 8: post-overlap rows (Albert Heijn, Kruidvat on 2026-11-26) are genuinely new, not re-hashes of anything in the first window" $ do
      sampleRows <- parsedRows sampleTabPath
      overlapRows <- parsedRows overlapTabPath
      let sampleHashes = map (.importHash) sampleRows
          newRows = filter (\r -> r.bookingDate == fromGregorian 2026 11 26) overlapRows
      length newRows `shouldBe` 2
      map (.suggestedPayee) newRows `shouldMatchList` ["Albert Heijn 1492", "Kruidvat 7412"]
      mapM_ (\r -> r.importHash `shouldNotSatisfy` (`elem` sampleHashes)) newRows

  describe "parseIsoDashedDate (AUDIT-10: bounded to [1900, 2200])" $ do
    it "accepts a year within [1900, 2200]" $
      parseIsoDashedDate "2026-11-15" `shouldBe` Just (fromGregorian 2026 11 15)

    it "rejects a year below 1900" $
      parseIsoDashedDate "1899-12-31" `shouldBe` Nothing

    it "rejects a year above 2200" $
      parseIsoDashedDate "2201-01-01" `shouldBe` Nothing

    it "rejects a 20-digit year that would wrap Int64, instead of silently accepting a wrapped date (AUDIT-20)" $
      parseIsoDashedDate "18446744073709553642-05-01" `shouldBe` Nothing

    it "rejects any >= 20-digit year, generalizing the fixed AUDIT-20 example (AUDIT-33)" $
      forAll genOverflowDigits $ \overflowYear ->
        parseIsoDashedDate (overflowYear <> "-05-01") === Nothing

  describe "parseAbnTab (AUDIT-10: bounded year in dateFromDigitParts)" $
    it "rejects a row dated outside [1900, 2200]" $ do
      let line = "417164300\tEUR\t18991231\t100,00\t50,00\t18991231\t-50,00\tTest"
      case parseAbnTab (LBS8.pack line) of
        Left (InvalidTabDate _ _) -> pure ()
        other -> expectationFailure ("expected Left (InvalidTabDate ...), got " <> show other)

  describe "parseCamt053 (AUDIT-13: entry/balance currency, <DtTm> fallback)" $ do
    it "rejects an entry whose own <Amt Ccy=\"USD\"> differs from EUR, even though the account itself is EUR" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Amt Ccy=\"USD\">10.00</Amt><CdtDbtInd>CRDT</CdtDbtInd><Sts>BOOK</Sts>\
              \<BookgDt><Dt>2026-11-01</Dt></BookgDt><ValDt><Dt>2026-11-01</Dt></ValDt><AcctSvcrRef>REF1</AcctSvcrRef></Ntry>"
      parseCamt053 xml `shouldBe` Left (UnsupportedCurrency "USD")

    it "falls back to <BookgDt><DtTm> when <Dt> is absent" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Amt Ccy=\"EUR\">10.00</Amt><CdtDbtInd>CRDT</CdtDbtInd><Sts>BOOK</Sts>\
              \<BookgDt><DtTm>2026-11-15T08:30:00+01:00</DtTm></BookgDt><AcctSvcrRef>REF1</AcctSvcrRef></Ntry>"
      case parseCamt053 xml of
        Right stmt -> map (.bookingDate) stmt.rows `shouldBe` [fromGregorian 2026 11 15]
        Left err -> expectationFailure ("expected a successful parse, got " <> show err)

  describe "parseCamt053 (AUDIT-15: empty-statement consistency with parseAbnTab)" $ do
    it "returns Left EmptyStatement when every entry is non-BOOK (PDNG), same as zero entries" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Amt Ccy=\"EUR\">10.00</Amt><CdtDbtInd>CRDT</CdtDbtInd><Sts>PDNG</Sts>\
              \<BookgDt><Dt>2026-11-01</Dt></BookgDt><AcctSvcrRef>REF1</AcctSvcrRef></Ntry>"
      parseCamt053 xml `shouldBe` Left EmptyStatement

    it "returns Left EmptyStatement when the statement has no entries at all" $
      parseCamt053 (camt053With "") `shouldBe` Left EmptyStatement

  describe "parseCamt053 (AUDIT-30: total CdtDbtInd parsing, multi-NtryDtls collection)" $ do
    it "rejects an entry whose <CdtDbtInd> is neither CRDT nor DBIT, instead of defaulting to a positive credit" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Amt Ccy=\"EUR\">10.00</Amt><CdtDbtInd>BOGUS</CdtDbtInd><Sts>BOOK</Sts>\
              \<BookgDt><Dt>2026-11-01</Dt></BookgDt><AcctSvcrRef>REF1</AcctSvcrRef></Ntry>"
      case parseCamt053 xml of
        Left (MalformedXml _) -> pure ()
        other -> expectationFailure ("expected Left (MalformedXml ...), got " <> show other)

    it "rejects a <TxDtls>-level <CdtDbtInd> that is neither CRDT nor DBIT" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Sts>BOOK</Sts><BookgDt><Dt>2026-11-01</Dt></BookgDt>\
              \<NtryDtls><TxDtls><AmtDtls><TxAmt><Amt Ccy=\"EUR\">10.00</Amt></TxAmt></AmtDtls><CdtDbtInd>WRONG</CdtDbtInd></TxDtls></NtryDtls></Ntry>"
      case parseCamt053 xml of
        Left (MalformedXml _) -> pure ()
        other -> expectationFailure ("expected Left (MalformedXml ...), got " <> show other)

    it "collects <TxDtls> across every <NtryDtls> sibling, not just the first" $ do
      let xml =
            camt053With
              "<Ntry><NtryRef>N1</NtryRef><Sts>BOOK</Sts><BookgDt><Dt>2026-11-01</Dt></BookgDt>\
              \<NtryDtls><TxDtls><AmtDtls><TxAmt><Amt Ccy=\"EUR\">10.00</Amt></TxAmt></AmtDtls><CdtDbtInd>CRDT</CdtDbtInd></TxDtls></NtryDtls>\
              \<NtryDtls><TxDtls><AmtDtls><TxAmt><Amt Ccy=\"EUR\">20.00</Amt></TxAmt></AmtDtls><CdtDbtInd>DBIT</CdtDbtInd></TxDtls></NtryDtls></Ntry>"
      case parseCamt053 xml of
        Right stmt -> map (.amount) stmt.rows `shouldMatchList` [cents 1000, cents (-2000)]
        Left err -> expectationFailure ("expected a successful parse, got " <> show err)

  describe "decodeBytesTotal (AUDIT-33: total across every Word8 value)" $ do
    it "decodes every possible single byte (0x00..0xFF) without throwing" $
      mapM_ (evaluate . Text.length . decodeBytesTotal . BS.singleton) [minBound .. maxBound :: Word8]

    it "decodes an arbitrary ByteString without throwing (QuickCheck)" $
      property $ \ws -> ioProperty $ do
        result <- try (evaluate (Text.length (decodeBytesTotal (BS.pack ws)))) :: IO (Either SomeException Int)
        pure (either (const False) (const True) result)

  describe "parseCamt053 / parseAbnTab crash-freedom (AUDIT-33)" $ do
    it "parseCamt053 never throws for an arbitrary ByteString, malformed or not" $
      property $ \ws -> ioProperty $ do
        result <- try (evaluate (forceStatement (parseCamt053 (LBS.pack ws)))) :: IO (Either SomeException Int)
        pure (either (const False) (const True) result)

    it "parseAbnTab never throws for an arbitrary ByteString, malformed or not" $
      property $ \ws -> ioProperty $ do
        result <- try (evaluate (forceStatement (parseAbnTab (LBS.pack ws)))) :: IO (Either SomeException Int)
        pure (either (const False) (const True) result)

  describe "synthetic .TAB generator (AUDIT-33: round-trip + window invariance)" $ do
    it "round-trips: every synthetic row it encodes, parseAbnTab parses back out in the same order" $
      forAll (listOf1 genSynthTabRow) $ \synthRows ->
        case parseAbnTab (encodeSynthRows synthRows) of
          Left err -> counterexample ("expected a successful parse of a synthetic statement, got " <> show err) False
          Right stmt ->
            conjoin
              [ (row.bookingDate, row.amount) === (stBookDay synth, stAmt synth)
              | (synth, row) <- zip synthRows stmt.rows
              ]
              .&&. length stmt.rows === length synthRows

    it "any contiguous slice of the generated rows hashes identically to importing that slice standalone" $
      forAll (listOf1 genSynthTabRow) $ \allRows ->
        forAll (chooseSlice (length allRows)) $ \(start, len) ->
          let sliceRows = take len (drop start allRows)
          in case (parseAbnTab (encodeSynthRows allRows), parseAbnTab (encodeSynthRows sliceRows)) of
               (Right fullStmt, Right sliceStmt) ->
                 let fullSliceHashes = map (.importHash) (take len (drop start fullStmt.rows))
                     sliceHashes = map (.importHash) sliceStmt.rows
                 in fullSliceHashes === sliceHashes
               (fullResult, sliceResult) ->
                 counterexample
                   ( "expected both the full statement and the slice to parse successfully; full="
                       <> either show (const "Right _") fullResult
                       <> ", slice="
                       <> either show (const "Right _") sliceResult
                   )
                   False

-- | Forces enough of a parse result to actually exercise the parser
-- (every field is already 'StrictData', but a @[ImportedRow]@ field is
-- only forced to its outermost cons cell by that alone) — used only by
-- the crash-freedom properties above, which care about "did this
-- throw", not the resulting value.
forceStatement :: Either ImportParseError ParsedStatement -> Int
forceStatement = either (const 0) (\stmt -> length stmt.rows + Text.length stmt.accountRef)

-- | One syntactically- and semantically-valid synthetic @.TAB@ row
-- (AUDIT-33): every field is already within the bounds
-- 'Domain.Import.AbnTab.parseTabLine' requires (@EUR@ currency, a
-- balanced @start + amt = end@, a year in @[1900, 2200]@), so
-- 'parseAbnTab' always succeeds on whatever 'encodeSynthRows' below
-- produces from a list of these — needed to test genuine round-trip/
-- window-invariance behavior rather than error-path rejection (already
-- covered by the golden-fixture and hand-written malformed-input tests
-- above).
data SynthTabRow = SynthTabRow
  { stAcct    :: Text
  , stBookDay :: Day
  , stValDay  :: Day
  , stStart   :: Cents
  , stAmt     :: Cents
  , stDesc    :: Text
  } deriving stock (Show)

genSynthTabRow :: Gen SynthTabRow
genSynthTabRow =
  SynthTabRow
    <$> genDigits
    <*> genDay
    <*> genDay
    <*> genAmount
    <*> genAmount
    <*> genDesc
  where
    genDigits = Text.pack <$> listOf1 (elements ['0' .. '9'])
    genDay = fromGregorian <$> choose (2000, 2100) <*> choose (1, 12) <*> choose (1, 28)
    genAmount = cents <$> choose (-100000000, 100000000)
    -- Letters/digits/spaces only: a literal tab or newline in the
    -- description would corrupt the very column/line split the
    -- encoded statement depends on.
    genDesc = Text.pack <$> listOf (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ " "))

-- | The exact 8 tab-separated columns 'Domain.Import.AbnTab.parseTabLine'
-- expects, in order: account, currency, booking date, opening balance,
-- closing balance, value date, signed amount, free-text description.
encodeSynthRow :: SynthTabRow -> Text
encodeSynthRow row =
  Text.intercalate
    "\t"
    [ stAcct row
    , "EUR"
    , formatYyyymmdd (stBookDay row)
    , centsToEuroText (stStart row)
    , centsToEuroText (stStart row <> stAmt row)
    , formatYyyymmdd (stValDay row)
    , centsToEuroText (stAmt row)
    , stDesc row
    ]

encodeSynthRows :: [SynthTabRow] -> LBS.ByteString
encodeSynthRows rows = LBS.fromStrict (TextEncoding.encodeUtf8 (Text.intercalate "\n" (map encodeSynthRow rows)))

formatYyyymmdd :: Day -> Text
formatYyyymmdd day = Text.pack (show y) <> Text.pack (pad2 m) <> Text.pack (pad2 d)
  where
    (y, m, d) = toGregorian day
    pad2 n = let s = show n in if length s < 2 then '0' : s else s

-- | A random contiguous @(startIndex, length)@ slice of a row list of
-- the given size — @n@ is always @>= 1@ ('listOf1' guarantees it).
chooseSlice :: Int -> Gen (Int, Int)
chooseSlice n = do
  start <- choose (0, n - 1)
  len <- choose (1, n - start)
  pure (start, len)

-- | A minimal, otherwise-valid CAMT.053 document wrapping whatever
-- @\<Ntry\>@ XML the caller supplies — for exercising one specific
-- parsing rule without needing a whole new fixture file (which would
-- also be outside Claude's file ownership: @test\/fixtures\/**@ is
-- Architect-owned synthetic data).
camt053With :: Text -> LBS.ByteString
camt053With entriesXml =
  LBS.fromStrict . TextEncoding.encodeUtf8 $
    "<?xml version=\"1.0\"?><Document xmlns=\"urn:iso:std:iso:20022:tech:xsd:camt.053.001.02\">\
    \<BkToCstmrStmt><Stmt><Acct><Id><IBAN>NL91ABNA0417164300</IBAN></Id><Ccy>EUR</Ccy></Acct>"
      <> entriesXml
      <> "</Stmt></BkToCstmrStmt></Document>"

parsedRows :: FilePath -> IO [ImportedRow]
parsedRows path = do
  bytes <- LBS.readFile path
  let parsed = if ".xml" `isSuffix` path then parseCamt053 bytes else parseAbnTab bytes
  case parsed of
    Left err -> fail ("expected a successful parse of " <> path <> ", got " <> show err)
    Right stmt -> pure stmt.rows
  where
    isSuffix suf s = suf == drop (length s - length suf) s

findRowOrFail :: Day -> Cents -> [ImportedRow] -> IO ImportedRow
findRowOrFail day amt rows = case findRowOrFail' day amt rows of
  Just row -> pure row
  Nothing -> fail ("expected a row dated " <> show day <> " for " <> show amt)

findRowOrFail' :: Day -> Cents -> [ImportedRow] -> Maybe ImportedRow
findRowOrFail' day amt = find (\r -> r.bookingDate == day && r.amount == amt)
