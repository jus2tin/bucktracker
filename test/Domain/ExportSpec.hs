module Domain.ExportSpec (spec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Time (fromGregorian)
import Domain.Export
import Domain.Id (fromListId)
import Domain.Transaction
  ( TransactionLine (..)
  , mkInflowTransaction
  , mkSpendingTransaction
  , mkTransferPair
  )
import Domain.Types (AccountId (..), CategoryId (..), TransactionId (..), TransactionStatus (Cleared), TransferId (..), cents)
import Test.Hspec

spec :: Spec
spec = do
  describe "sanitizeCsvCell (CSV Formula Injection Defense, §5.2)" $ do
    it "prefixes a cell starting with each of the 6 trigger characters with a leading '" $
      mapM_
        (\(raw, expected) -> sanitizeCsvCell raw `shouldBe` expected)
        [ ("=CMD|'/C calc'!A0", "'=CMD|'/C calc'!A0")
        , ("+1+1", "'+1+1")
        , ("-2+3", "'-2+3")
        , ("@SUM(1,1)", "'@SUM(1,1)")
        , ("\tHello", "'\tHello")
        , ("\rHello", "'\rHello")
        ]

    it "leaves a cell starting with none of the 6 trigger characters untouched" $
      mapM_
        (\raw -> sanitizeCsvCell raw `shouldBe` raw)
        ["Albert Heijn", "Transfer", "123.45", "'already quoted", ""]

  describe "csvField (RFC 4180 field quoting)" $ do
    it "leaves a plain field unquoted" $
      csvField "Albert Heijn" `shouldBe` "Albert Heijn"

    it "quotes a field containing the delimiter, doubling nothing else" $
      csvField "Smith, John" `shouldBe` "\"Smith, John\""

    it "quotes a field containing a literal quote, doubling it" $
      csvField "She said \"hi\"" `shouldBe` "\"She said \"\"hi\"\"\""

    it "quotes a field containing a CR or LF" $ do
      csvField "line1\nline2" `shouldBe` "\"line1\nline2\""
      csvField "line1\rline2" `shouldBe` "\"line1\rline2\""

  describe "renderCsvDocument" $
    it "joins rows with \\r\\n, including a trailing terminator after the last row" $
      renderCsvDocument [["a", "b"], ["c,d", "e"]] `shouldBe` "a,b\r\n\"c,d\",e\r\n"

  describe "ledgerRowToFields (every column sanitized except amount_eur)" $ do
    it "sanitizes an evil payee but leaves a legitimately negative amount_eur untouched" $ do
      let row =
            LedgerCsvRow
              { date = fromGregorian 2026 11 18
              , account = "Checking"
              , status = "cleared"
              , kind = "categorized"
              , category = "Groceries"
              , payee = "=HYPERLINK(\"https://evil.example\",\"Fake Promo\")"
              , amountEur = "-25.50"
              , transferId = ""
              , importHash = ""
              }
          fields = ledgerRowToFields row
      fields !! 5 `shouldBe` "'=HYPERLINK(\"https://evil.example\",\"Fake Promo\")"
      fields !! 6 `shouldBe` "-25.50"

  describe "transactionsToLedgerRows" $ do
    let accountNames = fromListId [(AccountId 1, "Checking"), (AccountId 2, "Savings")]
        categoryNames = fromListId [(CategoryId 1, "Groceries"), (CategoryId 2, "Dining")]
        day = fromGregorian 2026 11 15

    it "flattens an Inflow transaction with no category and a positive amount" $ do
      let tx = mkInflowTransaction (TransactionId 1) (AccountId 1) day "Salary" Cleared (cents 10000) Nothing
      case transactionsToLedgerRows accountNames categoryNames [tx] of
        [row] -> do
          row.kind `shouldBe` "inflow"
          row.category `shouldBe` ""
          row.account `shouldBe` "Checking"
          row.amountEur `shouldBe` "100.00"
        rows -> expectationFailure ("expected exactly 1 row, got " <> show (length rows))

    it "joins a split Categorized transaction's several category names with '; '" $ do
      let linesNE = TransactionLine (CategoryId 1) (cents (-500)) :| [TransactionLine (CategoryId 2) (cents (-300))]
          tx = mkSpendingTransaction (TransactionId 2) (AccountId 1) day "Supermarket" Cleared linesNE Nothing
      case transactionsToLedgerRows accountNames categoryNames [tx] of
        [row] -> do
          row.kind `shouldBe` "categorized"
          row.category `shouldBe` "Groceries; Dining"
          row.amountEur `shouldBe` "-8.00"
        rows -> expectationFailure ("expected exactly 1 row, got " <> show (length rows))

    it "carries the transfer id and a signed amount on both legs of a transfer" $ do
      case mkTransferPair (TransferId 7) (TransactionId 3, AccountId 1) (TransactionId 4, AccountId 2) day Cleared (cents 20000) of
        Left err -> expectationFailure ("expected a successful transfer pair, got " <> show err)
        Right (legFrom, legTo) -> case transactionsToLedgerRows accountNames categoryNames [legFrom, legTo] of
          [rowFrom, rowTo] -> do
            rowFrom.kind `shouldBe` "transfer"
            rowFrom.transferId `shouldBe` "7"
            rowFrom.amountEur `shouldBe` "-200.00"
            rowTo.transferId `shouldBe` "7"
            rowTo.amountEur `shouldBe` "200.00"
          rows -> expectationFailure ("expected exactly 2 rows, got " <> show (length rows))

  describe "buildLedgerExport / exportVersion" $ do
    it "always carries exportVersion 1" $
      exportVersion `shouldBe` 1

    it "the JSON body literally contains \"exportVersion\":1" $ do
      let ledger = buildLedgerExport [] [] [] [] [] [] [] []
      LBS8.unpack (Aeson.encode ledger) `shouldContain` "\"exportVersion\":1"

    it "passes every collection's own length straight through, unchanged" $ do
      let tx = mkInflowTransaction (TransactionId 1) (AccountId 1) (fromGregorian 2026 11 1) "Salary" Cleared (cents 100) Nothing
          ledger = buildLedgerExport [] [] [] [] [tx] [] [] []
      length ledger.transactions `shouldBe` 1
