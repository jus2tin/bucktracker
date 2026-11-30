module Domain.ImportSpec (spec) where

import qualified Data.ByteString.Lazy as LBS
import Data.List (find, nub)
import Data.Time (Day, fromGregorian)
import Domain.Import
  ( ImportedRow (..)
  , ParsedStatement (..)
  )
import Domain.Import.AbnTab (parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
import Domain.Types (Cents, cents)
import Test.Hspec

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
          psAccountRef stmt `shouldBe` "NL91ABNA0417164300"
          psOpeningBalance stmt `shouldBe` Just (cents 106000)
          psClosingBalance stmt `shouldBe` Just (cents 362744)
          length (psRows stmt) `shouldBe` 7

    it "case 1: incoming salary SEPA Credit Transfer (+3250.00), payee from Dbtr/Nm" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 1) (cents 325000) rows
      irSuggestedPayee row `shouldBe` "Noordzee Tech B.V."
      irBankTxCode row `shouldBe` Just "PMNT-ICDT-ESCT"

    it "case 2: SEPA Direct Debit utility bill (-145.80), multi-line Ustrd joined with the mandate" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 5) (cents (-14580)) rows
      irSuggestedPayee row `shouldBe` "GroeneStroom Energie N.V."
      irRemittance row `shouldBe` "Termijnbedrag stroom en gas november 2026 — Klantnummer 880192"

    it "case 3: iDEAL payment (-59.95) with a structured CdtrRefInf reference" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 12) (cents (-5995)) rows
      irSuggestedPayee row `shouldBe` "Bol.com B.V. via Buckaroo"
      irRemittance row `shouldBe` "Ref: 4000123498761234"

    it "cases 4 & 5: two identical same-day POS coffees never collapse into one ImportHash" $ do
      rows <- parsedRows camt053Path
      let coffees = filter (\r -> irBookingDate r == fromGregorian 2026 11 15 && irAmount r == cents (-340)) rows
      length coffees `shouldBe` 2
      map irSuggestedPayee coffees `shouldBe` ["Café De Bruin", "Café De Bruin"]
      length (nub (map irImportHash coffees)) `shouldBe` 2

    it "case 6: internal transfer to the Savings IBAN carries the counterparty IBAN" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 20) (cents (-50000)) rows
      irCounterpartyIban row `shouldBe` Just "NL37ABNA0417164399"

    it "case 7: merchant refund (+29.99) with multi-line remittance" $ do
      rows <- parsedRows camt053Path
      row <- findRowOrFail (fromGregorian 2026 11 24) (cents 2999) rows
      irSuggestedPayee row `shouldBe` "Nordic Apparel Retouren"
      irRemittance row `shouldBe` "Retour order ORD-88412 — Wollen trui maat M"

  describe "parseAbnTab (golden fixture: abn_amro_sample.tab)" $ do
    it "parses all 7 rows, with the account digits and running opening/closing balances" $ do
      bytes <- LBS.readFile sampleTabPath
      case parseAbnTab bytes of
        Left err -> expectationFailure ("expected a successful parse, got " <> show err)
        Right stmt -> do
          psAccountRef stmt `shouldBe` "417164300"
          psOpeningBalance stmt `shouldBe` Just (cents 106000)
          psClosingBalance stmt `shouldBe` Just (cents 362744)
          length (psRows stmt) `shouldBe` 7

    it "extracts /TRTP/.../NAME/.../REMI/... fields from the slash-tagged description" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 1) (cents 325000) rows
      irSuggestedPayee row `shouldBe` "Noordzee Tech B.V."
      irRemittance row `shouldBe` "Salaris november 2026 personeelsnr 1042 — Ref: SAL-2026-11-0042"

    it "extracts the mandate id into the remittance for a SEPA Incasso row" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 5) (cents (-14580)) rows
      irRemittance row `shouldBe` "Termijnbedrag stroom en gas november 2026 Klantnummer 880192 — Ref: INV-GS-2026-11 — Mandate: MNDT-994812"

    it "strips the ',PAS104' card-terminal suffix from a BEA merchant name" $ do
      rows <- parsedRows sampleTabPath
      row <- findRowOrFail (fromGregorian 2026 11 15) (cents (-340)) rows
      irSuggestedPayee row `shouldBe` "Café De Bruin"

    it "two identical same-day BEA coffees never collapse into one ImportHash (the running balance pair differs)" $ do
      rows <- parsedRows sampleTabPath
      let coffees = filter (\r -> irBookingDate r == fromGregorian 2026 11 15 && irAmount r == cents (-340)) rows
      length coffees `shouldBe` 2
      length (nub (map irImportHash coffees)) `shouldBe` 2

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
              (Just s, Just o) -> irImportHash s `shouldBe` irImportHash o
              _ -> expectationFailure ("expected both windows to contain the row for " <> show (day, amt)))
        [ (fromGregorian 2026 11 12, cents (-5995)) -- case 3: iDEAL
        , (fromGregorian 2026 11 20, cents (-50000)) -- case 6: transfer
        , (fromGregorian 2026 11 24, cents 2999) -- case 7: refund
        ]

      -- Cases 4 & 5 (the two identical coffees) need their own check,
      -- since "find the row for this day/amount" is ambiguous between
      -- them — this is exactly the scenario invariance has to survive.
      let sampleCoffees = filter (\r -> irBookingDate r == fromGregorian 2026 11 15 && irAmount r == cents (-340)) sampleRows
          overlapCoffees = filter (\r -> irBookingDate r == fromGregorian 2026 11 15 && irAmount r == cents (-340)) overlapRows
      map irImportHash sampleCoffees `shouldMatchList` map irImportHash overlapCoffees

    it "case 8: post-overlap rows (Albert Heijn, Kruidvat on 2026-11-26) are genuinely new, not re-hashes of anything in the first window" $ do
      sampleRows <- parsedRows sampleTabPath
      overlapRows <- parsedRows overlapTabPath
      let sampleHashes = map irImportHash sampleRows
          newRows = filter (\r -> irBookingDate r == fromGregorian 2026 11 26) overlapRows
      length newRows `shouldBe` 2
      map irSuggestedPayee newRows `shouldMatchList` ["Albert Heijn 1492", "Kruidvat 7412"]
      mapM_ (\r -> irImportHash r `shouldNotSatisfy` (`elem` sampleHashes)) newRows

parsedRows :: FilePath -> IO [ImportedRow]
parsedRows path = do
  bytes <- LBS.readFile path
  let parsed = if ".xml" `isSuffix` path then parseCamt053 bytes else parseAbnTab bytes
  case parsed of
    Left err -> fail ("expected a successful parse of " <> path <> ", got " <> show err)
    Right stmt -> pure (psRows stmt)
  where
    isSuffix suf s = suf == drop (length s - length suf) s

findRowOrFail :: Day -> Cents -> [ImportedRow] -> IO ImportedRow
findRowOrFail day amt rows = case findRowOrFail' day amt rows of
  Just row -> pure row
  Nothing -> fail ("expected a row dated " <> show day <> " for " <> show amt)

findRowOrFail' :: Day -> Cents -> [ImportedRow] -> Maybe ImportedRow
findRowOrFail' day amt = find (\r -> irBookingDate r == day && irAmount r == amt)
