-- | Parses ISO 20022 @camt.053.001.02@ bank statement XML (§3.2 of
-- @docs\/phases\/track-c-abn-amro-import-spec.md@): total, pure,
-- 'IO'-free (CLAUDE.md "Architecture"). Element matching is
-- namespace-agnostic throughout (always 'Text.XML.Cursor.laxElement',
-- never a full qualified 'XML.Name', MOD-1) so both @camt.053.001.02@
-- and @.08@ documents parse identically.
module Domain.Import.Camt053
  ( parseCamt053
  ) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as LBS
import Data.Either (partitionEithers)
import Data.List (groupBy, sortOn)
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import qualified Text.XML as XML
import Text.XML.Cursor (Cursor, ($/), content, fromDocument, laxAttribute, laxElement)

import Domain.Import
  ( ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , StatementFormat (FormatCamt053)
  , camt053FallbackHash
  , camt053Hash
  )
import Domain.Import.AbnTab (parseAbnDescription)
import Domain.Money (parseSignedEuros)
import Domain.Parse (parseIsoDashedDate)
import Domain.Types (Cents, ibanToText, mkIban, negateCents)

parseCamt053 :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseCamt053 bytes = do
  doc <- case XML.parseLBS XML.def bytes of
    Left _ -> Left (MalformedXml "could not parse XML")
    Right d -> Right d
  let root = fromDocument doc
  stmt <- require (MalformedXml "missing BkToCstmrStmt/Stmt") (followPath ["BkToCstmrStmt", "Stmt"] root)
  acct <- require (MalformedXml "missing Stmt/Acct") (childNamed "Acct" stmt)
  ccy <- require (MalformedXml "missing Acct/Ccy") (textOfChild "Ccy" acct)
  () <- if ccy /= "EUR" then Left (UnsupportedCurrency ccy) else Right ()
  stmtIban <- require MissingAccountId (ibanOf acct)
  opening <- balanceFor ["OPBD", "PRCD"] stmt
  closing <- balanceFor ["CLBD"] stmt
  let entries = filter isBooked (childrenNamed "Ntry" stmt)
  rowLists <- traverse (entryToRows stmtIban) entries
  let indexedRows = zipWith (\i r -> r {rrIndex = i}) [0 ..] (concat rowLists)
      rows = finalize stmtIban indexedRows
  -- AUDIT-15: keep both pure parsers uniform — a statement with zero
  -- transaction rows is "nothing to import" either way, never
  -- 'Right' with an empty @rows@.
  if null rows
    then Left EmptyStatement
    else
      Right
        ParsedStatement
          { format = FormatCamt053
          , accountRef = stmtIban
          , openingBalance = opening
          , closingBalance = closing
          , rows = rows
          }

require :: ImportParseError -> Maybe a -> Either ImportParseError a
require err = maybe (Left err) Right

-- | §3.2's @\<CdtDbtInd\>@ only ever legally holds @"CRDT"@ or
-- @"DBIT"@ — sealing it here (AUDIT-30) means every sign decision
-- downstream ('signedByCreditDebit', 'counterpartyOf') is a total
-- pattern match on two constructors, never a stringy @== "DBIT"@
-- comparison that silently treats anything unrecognized as a credit.
data CreditDebit = Credit | Debit
  deriving stock (Eq, Show)

-- | Rejects any @\<CdtDbtInd\>@ value other than the two ISO 20022
-- permits, instead of the previous behaviour of defaulting unrecognized
-- text to a positive credit (AUDIT-30) — a malformed statement should
-- fail the import, not silently misattribute money.
parseCreditDebit :: Text -> Either ImportParseError CreditDebit
parseCreditDebit "CRDT" = Right Credit
parseCreditDebit "DBIT" = Right Debit
parseCreditDebit other = Left (MalformedXml ("unrecognized CdtDbtInd value: " <> other))

-- | §3.2's sign convention, applied once a raw amount has been paired
-- with its already-validated 'CreditDebit' indicator.
signedByCreditDebit :: CreditDebit -> Cents -> Cents
signedByCreditDebit Debit = negateCents
signedByCreditDebit Credit = id

-- * Raw, not-yet-hashed rows

-- | Everything 'entryToRows' can extract from one @\<Ntry\>@ (or one of
-- its @\<TxDtls\>@) before we know whether it takes the Primary or
-- Fallback 'Domain.Types.ImportHash' rule — that's only decided once every entry in
-- the statement has been collected, in 'finalize'.
data RawRow = RawRow
  { rrIndex            :: Int
  , rrBookingDate      :: Day
  , rrValueDate        :: Day
  , rrAmount           :: Cents
  , rrPayee            :: Text
  , rrCounterpartyIban :: Text -- ^ "" if none
  , rrRemittance       :: Text
  , rrBankTxCode       :: Maybe Text
  , rrAcctSvcrRef      :: Maybe Text -- ^ 'Nothing' or @"NOTPROVIDED"@ means Fallback
  , rrBatchIdx         :: Int
  }

entryToRows :: Text -> Cursor -> Either ImportParseError [RawRow]
entryToRows _stmtIban ntry = do
  bookDay <- require (MalformedXml "entry missing BookgDt/Dt or BookgDt/DtTm") (dateOfChild "BookgDt" ntry)
  let valDay = fromMaybe bookDay (dateOfChild "ValDt" ntry)
      bankTxCode = bankTxCodeOf ntry
      ntryAcctSvcrRef = textOfChild "AcctSvcrRef" ntry
      ntryNtryRef = textOfChild "NtryRef" ntry
  case txDtlsListOf ntry of
    [] -> do
      amt <- amountFromNtry ntry
      let (payee, iban, remit) = singleEntryPayeeIbanRemit ntry
      pure [RawRow 0 bookDay valDay amt payee iban remit bankTxCode ntryAcctSvcrRef 0]
    dtls -> traverse (uncurry (rowFromTxDtls ntry bankTxCode bookDay valDay ntryAcctSvcrRef ntryNtryRef)) (zip [0 ..] dtls)

-- | @\<BookgDt\>\/\<ValDt\>@'s own @\<Dt\>@ (plain date) child, falling
-- back to @\<DtTm\>@ (date-time, §3.2 — some banks emit this instead)
-- by taking its first 10 characters (@"YYYY-MM-DD"@ is always a
-- well-formed prefix of an ISO 8601 date-time).
dateOfChild :: Text -> Cursor -> Maybe Day
dateOfChild tag el = do
  wrapper <- childNamed tag el
  (textOfChild "Dt" wrapper >>= parseIsoDashedDate) <|> (textOfChild "DtTm" wrapper >>= parseIsoDashedDate . Text.take 10)

-- | Validates @\<Amt Ccy="..."\>@ (when the attribute is present) is
-- @"EUR"@ (AUDIT-13, §3.2) — never just @\<Acct\>\<Ccy\>@, which only
-- confirms the *account's* currency, not this one entry's.
checkCcy :: Cursor -> Either ImportParseError ()
checkCcy amtEl = case attrByLocalName "Ccy" amtEl of
  Just ccy | ccy /= "EUR" -> Left (UnsupportedCurrency ccy)
  _ -> Right ()

amountFromNtry :: Cursor -> Either ImportParseError Cents
amountFromNtry ntry = do
  amtEl <- require (MalformedXml "entry missing Amt") (childNamed "Amt" ntry)
  checkCcy amtEl
  amt <- require (MalformedXml "entry has an unparseable Amt") (parseSignedEuros (elementText amtEl))
  indText <- require (MalformedXml "entry missing CdtDbtInd") (textOfChild "CdtDbtInd" ntry)
  ind <- parseCreditDebit indText
  pure (signedByCreditDebit ind amt)

-- | No @\<NtryDtls\>\<TxDtls\>\<RltdPties\>@ at all (e.g. a bare POS
-- card entry) — the merchant name lives only in @\<AddtlNtryInf\>@,
-- the exact same @"BEA, ..."@ string the @.TAB@ format puts in its own
-- description column, so this reuses "Domain.Import.AbnTab"'s parser.
singleEntryPayeeIbanRemit :: Cursor -> (Text, Text, Text)
singleEntryPayeeIbanRemit ntry = case textOfChild "AddtlNtryInf" ntry of
  Just info -> let (payee, iban, remit) = parseAbnDescription info in (payee, fromMaybe "" iban, remit)
  Nothing -> ("", "", "")

rowFromTxDtls
  :: Cursor -> Maybe Text -> Day -> Day -> Maybe Text -> Maybe Text -> Int -> Cursor -> Either ImportParseError RawRow
rowFromTxDtls ntry bankTxCode bookDay valDay ntryAcctSvcrRef ntryNtryRef idx txd = do
  indText <- require (MalformedXml "TxDtls missing CdtDbtInd") (textOfChild "CdtDbtInd" txd <|> textOfChild "CdtDbtInd" ntry)
  ind <- parseCreditDebit indText
  amt <- amountFromTxDtls txd ntry ind
  let acctSvcrRef = textOfPath ["Refs", "AcctSvcrRef"] txd <|> ntryAcctSvcrRef <|> ntryNtryRef
      (rawPayee, rawIban) = counterpartyOf txd ind
      remit = remittanceOf ntry txd
      (payee, iban)
        | not (Text.null (Text.strip rawPayee)) = (rawPayee, rawIban)
        | otherwise =
            let (fallbackPayee, fallbackIban, _) = singleEntryPayeeIbanRemit ntry
            in (fallbackPayee, if Text.null rawIban then fallbackIban else rawIban)
  pure (RawRow 0 bookDay valDay amt payee iban remit bankTxCode acctSvcrRef idx)

amountFromTxDtls :: Cursor -> Cursor -> CreditDebit -> Either ImportParseError Cents
amountFromTxDtls txd ntry ind = do
  amtEl <- require (MalformedXml "TxDtls missing an amount") (followPath ["AmtDtls", "TxAmt", "Amt"] txd <|> childNamed "Amt" ntry)
  checkCcy amtEl
  amt <- require (MalformedXml "TxDtls has an unparseable amount") (parseSignedEuros (elementText amtEl))
  pure (signedByCreditDebit ind amt)

-- | Direction-sensitive counterparty (§3.2): outgoing ('Debit') looks
-- at the creditor, incoming ('Credit') at the debtor — paying a bill
-- names who you paid; receiving a refund names who refunded you.
counterpartyOf :: Cursor -> CreditDebit -> (Text, Text)
counterpartyOf txd ind = fromMaybe ("", "") $ do
  rp <- childNamed "RltdPties" txd
  case ind of
    Debit -> do
      party <- childNamed "Cdtr" rp <|> childNamed "UltmtCdtr" rp
      nm <- textOfChild "Nm" party
      pure (nm, fromMaybe "" (textOfPath ["CdtrAcct", "Id", "IBAN"] rp))
    Credit -> do
      party <- childNamed "Dbtr" rp <|> childNamed "UltmtDbtr" rp
      nm <- textOfChild "Nm" party
      pure (nm, fromMaybe "" (textOfPath ["DbtrAcct", "Id", "IBAN"] rp))

-- | Joins every @\<RmtInf\>\<Ustrd\>@ line with @" — "@, appending
-- @"Ref: " <> ref@ when a structured @\<CdtrRefInf\>\<Ref\>@ exists;
-- falls back to @\<Ntry\>\<AddtlNtryInf\>@ when there's no @\<RmtInf\>@
-- at all (§3.2).
remittanceOf :: Cursor -> Cursor -> Text
remittanceOf ntry txd = case childNamed "RmtInf" txd of
  Nothing -> fromMaybe "" (textOfChild "AddtlNtryInf" ntry)
  Just rmt ->
    let ustrdLines = filter (not . Text.null) (map elementText (childrenNamed "Ustrd" rmt))
        refPart = do
          strd <- childNamed "Strd" rmt
          cdtrRefInf <- childNamed "CdtrRefInf" strd
          ref <- textOfChild "Ref" cdtrRefInf
          pure ("Ref: " <> ref)
        parts = ustrdLines ++ maybeToList refPart
    in if null parts then fromMaybe "" (textOfChild "AddtlNtryInf" ntry) else Text.intercalate " — " parts

bankTxCodeOf :: Cursor -> Maybe Text
bankTxCodeOf ntry = do
  domn <- followPath ["BkTxCd", "Domn"] ntry
  cd <- textOfChild "Cd" domn
  fmly <- childNamed "Fmly" domn
  fcd <- textOfChild "Cd" fmly
  subFcd <- textOfChild "SubFmlyCd" fmly
  pure (Text.intercalate "-" [cd, fcd, subFcd])

-- | Every @\<TxDtls\>@ across *all* @\<NtryDtls\>@ siblings (AUDIT-30)
-- — a single @\<Ntry\>@ batching several card-terminal transactions
-- can legally repeat @\<NtryDtls\>@, and taking only the first would
-- silently drop every transaction after it.
txDtlsListOf :: Cursor -> [Cursor]
txDtlsListOf ntry = concatMap (childrenNamed "TxDtls") (childrenNamed "NtryDtls" ntry)

isBooked :: Cursor -> Bool
isBooked ntry = textOfChild "Sts" ntry == Just "BOOK"

balanceFor :: [Text] -> Cursor -> Either ImportParseError (Maybe Cents)
balanceFor codes stmt = case matchingBalances of
  [] -> Right Nothing
  (balEl : _) -> do
    amtEl <- require (MalformedXml "balance missing Amt") (childNamed "Amt" balEl)
    checkCcy amtEl
    rawAmt <- require (MalformedXml "balance has an unparseable Amt") (parseSignedEuros (elementText amtEl))
    indText <- require (MalformedXml "balance missing CdtDbtInd") (textOfChild "CdtDbtInd" balEl)
    ind <- parseCreditDebit indText
    pure (Just (signedByCreditDebit ind rawAmt))
  where
    matchingBalances =
      [ balEl
      | balEl <- childrenNamed "Bal" stmt
      , Just code <- [textOfPath ["Tp", "CdOrPrtry", "Cd"] balEl]
      , code `elem` codes
      ]

ibanOf :: Cursor -> Maybe Text
ibanOf acct = textOfPath ["Id", "IBAN"] acct <|> textOfPath ["Id", "Othr", "Id"] acct

-- * Generic, namespace-agnostic element navigation (MOD-1:
-- 'Text.XML.Cursor' instead of a hand-rolled 'XML.Element' walker).
-- 'laxElement'\/'laxAttribute' already match by local name only, the
-- same namespace-agnostic rule the old 'localName'\/'attrByLocalName'
-- enforced by hand.

childrenNamed :: Text -> Cursor -> [Cursor]
childrenNamed name cur = cur $/ laxElement name

childNamed :: Text -> Cursor -> Maybe Cursor
childNamed name cur = listToMaybe (childrenNamed name cur)

-- | The concatenation of this node's own direct text-content children
-- — never descends into a child *element*'s own text, matching the old
-- walker's @[t | NodeContent t <- elementNodes el]@ exactly.
elementText :: Cursor -> Text
elementText cur = Text.concat (cur $/ content)

textOfChild :: Text -> Cursor -> Maybe Text
textOfChild name cur = elementText <$> childNamed name cur

followPath :: [Text] -> Cursor -> Maybe Cursor
followPath [] cur = Just cur
followPath (p : ps) cur = childNamed p cur >>= followPath ps

textOfPath :: [Text] -> Cursor -> Maybe Text
textOfPath path cur = elementText <$> followPath path cur

attrByLocalName :: Text -> Cursor -> Maybe Text
attrByLocalName name cur = listToMaybe (laxAttribute name cur)

-- * Finalizing: deciding Primary vs. Fallback 'Domain.Types.ImportHash' per row

-- | §2.2: a row takes the 'PrimaryRow' rule whenever it carries a real
-- @\<AcctSvcrRef\>@ (direct, or via the @Refs\/\<Ntry\>\<NtryRef\>@
-- fallback chain already resolved in 'entryToRows'), carrying that
-- reference alongside it so 'finalize' never has to re-extract it with
-- a partial default; only a 'FallbackRow' with no usable reference at
-- all falls back to the sort-and-ordinal rule, which needs every
-- fallback row in the statement collected first.
data ClassifiedRow = PrimaryRow RawRow Text | FallbackRow RawRow

classifyRow :: RawRow -> ClassifiedRow
classifyRow r = case r.rrAcctSvcrRef of
  Just ref | not (Text.null ref) && ref /= "NOTPROVIDED" -> PrimaryRow r ref
  _ -> FallbackRow r

toPrimaryOrFallback :: ClassifiedRow -> Either (RawRow, Text) RawRow
toPrimaryOrFallback (PrimaryRow r ref) = Left (r, ref)
toPrimaryOrFallback (FallbackRow r) = Right r

finalize :: Text -> [RawRow] -> [ImportedRow]
finalize stmtIban raws = map snd (sortOn fst (primaryPairs ++ fallbackPairs))
  where
    (primaryRaws, fallbackRaws) = partitionEithers (map (toPrimaryOrFallback . classifyRow) raws)

    primaryPairs =
      [ (r.rrIndex, rowFrom r (camt053Hash stmtIban ref r.rrBatchIdx r.rrBookingDate r.rrAmount))
      | (r, ref) <- primaryRaws
      ]

    fallbackPairs = concatMap ordinalsForDay (groupBy sameDay (sortOn (.rrBookingDate) fallbackRaws))
    sameDay a b = a.rrBookingDate == b.rrBookingDate

    ordinalsForDay dayRows = concatMap ordinalsForTuple (groupBy sameTuple (sortOn tupleKey dayRows))
      where
        tupleKey r = (r.rrAmount, r.rrCounterpartyIban, r.rrPayee, r.rrRemittance)
        sameTuple a b = tupleKey a == tupleKey b

    ordinalsForTuple tupleRows =
      [ ( r.rrIndex
        , rowFrom
            r
            (camt053FallbackHash stmtIban r.rrBookingDate r.rrValueDate r.rrAmount r.rrCounterpartyIban r.rrPayee r.rrRemittance ord)
        )
      | (ord, r) <- zip [0 :: Int ..] tupleRows
      ]

    rowFrom r h =
      ImportedRow
        { bookingDate = r.rrBookingDate
        , valueDate = r.rrValueDate
        , amount = r.rrAmount
        , suggestedPayee = r.rrPayee
        , counterpartyIban = ibanToText <$> mkIban r.rrCounterpartyIban
        , remittance = r.rrRemittance
        , bankTxCode = r.rrBankTxCode
        , importHash = h
        }
