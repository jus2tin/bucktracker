-- | Parses ISO 20022 @camt.053.001.02@ bank statement XML (§3.2 of
-- @docs\/phases\/track-c-abn-amro-import-spec.md@): total, pure,
-- 'IO'-free (CLAUDE.md "Architecture"). Element matching is
-- namespace-agnostic throughout (always 'XML.nameLocalName', never the
-- full qualified 'XML.Name') so both @camt.053.001.02@ and @.08@
-- documents parse identically.
module Domain.Import.Camt053
  ( parseCamt053
  ) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as LBS
import Data.List (groupBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import qualified Text.XML as XML

import Domain.Import
  ( ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , StatementFormat (FormatCamt053)
  , camt053FallbackHash
  , camt053Hash
  , parseEuroCentsFlexible
  , parseIsoDashedDate
  )
import Domain.Import.AbnTab (parseAbnDescription)
import Domain.Types (Cents, negateCents)

parseCamt053 :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseCamt053 bytes = do
  doc <- case XML.parseLBS XML.def bytes of
    Left _ -> Left (MalformedXml "could not parse XML")
    Right d -> Right d
  let root = XML.documentRoot doc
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
  -- 'Right' with an empty 'psRows'.
  if null rows
    then Left EmptyStatement
    else
      Right
        ParsedStatement
          { psFormat = FormatCamt053
          , psAccountRef = stmtIban
          , psOpeningBalance = opening
          , psClosingBalance = closing
          , psRows = rows
          }

require :: ImportParseError -> Maybe a -> Either ImportParseError a
require err = maybe (Left err) Right

-- * Raw, not-yet-hashed rows

-- | Everything 'entryToRows' can extract from one @\<Ntry\>@ (or one of
-- its @\<TxDtls\>@) before we know whether it takes the Primary or
-- Fallback 'ImportHash' rule — that's only decided once every entry in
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

entryToRows :: Text -> XML.Element -> Either ImportParseError [RawRow]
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
dateOfChild :: Text -> XML.Element -> Maybe Day
dateOfChild tag el = do
  wrapper <- childNamed tag el
  (textOfChild "Dt" wrapper >>= parseIsoDashedDate) <|> (textOfChild "DtTm" wrapper >>= parseIsoDashedDate . Text.take 10)

-- | Validates @\<Amt Ccy="..."\>@ (when the attribute is present) is
-- @"EUR"@ (AUDIT-13, §3.2) — never just @\<Acct\>\<Ccy\>@, which only
-- confirms the *account's* currency, not this one entry's.
checkCcy :: XML.Element -> Either ImportParseError ()
checkCcy amtEl = case attrByLocalName "Ccy" amtEl of
  Just ccy | ccy /= "EUR" -> Left (UnsupportedCurrency ccy)
  _ -> Right ()

attrByLocalName :: Text -> XML.Element -> Maybe Text
attrByLocalName name el =
  listToMaybe [v | (k, v) <- Map.toList (XML.elementAttributes el), XML.nameLocalName k == name]

amountFromNtry :: XML.Element -> Either ImportParseError Cents
amountFromNtry ntry = do
  amtEl <- require (MalformedXml "entry missing Amt") (childNamed "Amt" ntry)
  checkCcy amtEl
  amt <- require (MalformedXml "entry has an unparseable Amt") (parseEuroCentsFlexible (elementText amtEl))
  ind <- require (MalformedXml "entry missing CdtDbtInd") (textOfChild "CdtDbtInd" ntry)
  pure (if ind == "DBIT" then negateCents amt else amt)

-- | No @\<NtryDtls\>\<TxDtls\>\<RltdPties\>@ at all (e.g. a bare POS
-- card entry) — the merchant name lives only in @\<AddtlNtryInf\>@,
-- the exact same @"BEA, ..."@ string the @.TAB@ format puts in its own
-- description column, so this reuses "Domain.Import.AbnTab"'s parser.
singleEntryPayeeIbanRemit :: XML.Element -> (Text, Text, Text)
singleEntryPayeeIbanRemit ntry = case textOfChild "AddtlNtryInf" ntry of
  Just info -> let (payee, iban, remit) = parseAbnDescription info in (payee, fromMaybe "" iban, remit)
  Nothing -> ("", "", "")

rowFromTxDtls
  :: XML.Element -> Maybe Text -> Day -> Day -> Maybe Text -> Maybe Text -> Int -> XML.Element -> Either ImportParseError RawRow
rowFromTxDtls ntry bankTxCode bookDay valDay ntryAcctSvcrRef ntryNtryRef idx txd = do
  ind <- require (MalformedXml "TxDtls missing CdtDbtInd") (textOfChild "CdtDbtInd" txd <|> textOfChild "CdtDbtInd" ntry)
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

amountFromTxDtls :: XML.Element -> XML.Element -> Text -> Either ImportParseError Cents
amountFromTxDtls txd ntry ind = do
  amtEl <- require (MalformedXml "TxDtls missing an amount") (followPath ["AmtDtls", "TxAmt", "Amt"] txd <|> childNamed "Amt" ntry)
  checkCcy amtEl
  amt <- require (MalformedXml "TxDtls has an unparseable amount") (parseEuroCentsFlexible (elementText amtEl))
  pure (if ind == "DBIT" then negateCents amt else amt)

-- | Direction-sensitive counterparty (§3.2): outgoing (@DBIT@) looks
-- at the creditor, incoming (@CRDT@) at the debtor — paying a bill
-- names who you paid; receiving a refund names who refunded you.
counterpartyOf :: XML.Element -> Text -> (Text, Text)
counterpartyOf txd ind = fromMaybe ("", "") $ do
  rp <- childNamed "RltdPties" txd
  if ind == "DBIT"
    then do
      party <- childNamed "Cdtr" rp <|> childNamed "UltmtCdtr" rp
      nm <- textOfChild "Nm" party
      pure (nm, fromMaybe "" (textOfPath ["CdtrAcct", "Id", "IBAN"] rp))
    else do
      party <- childNamed "Dbtr" rp <|> childNamed "UltmtDbtr" rp
      nm <- textOfChild "Nm" party
      pure (nm, fromMaybe "" (textOfPath ["DbtrAcct", "Id", "IBAN"] rp))

-- | Joins every @\<RmtInf\>\<Ustrd\>@ line with @" — "@, appending
-- @"Ref: " <> ref@ when a structured @\<CdtrRefInf\>\<Ref\>@ exists;
-- falls back to @\<Ntry\>\<AddtlNtryInf\>@ when there's no @\<RmtInf\>@
-- at all (§3.2).
remittanceOf :: XML.Element -> XML.Element -> Text
remittanceOf ntry txd = case childNamed "RmtInf" txd of
  Nothing -> fromMaybe "" (textOfChild "AddtlNtryInf" ntry)
  Just rmt ->
    let ustrdLines = filter (not . Text.null) (map elementText (childrenNamed "Ustrd" rmt))
        refPart = do
          strd <- childNamed "Strd" rmt
          cdtrRefInf <- childNamed "CdtrRefInf" strd
          ref <- textOfChild "Ref" cdtrRefInf
          pure ("Ref: " <> ref)
        parts = ustrdLines ++ maybe [] (: []) refPart
    in if null parts then fromMaybe "" (textOfChild "AddtlNtryInf" ntry) else Text.intercalate " — " parts

bankTxCodeOf :: XML.Element -> Maybe Text
bankTxCodeOf ntry = do
  domn <- followPath ["BkTxCd", "Domn"] ntry
  cd <- textOfChild "Cd" domn
  fmly <- childNamed "Fmly" domn
  fcd <- textOfChild "Cd" fmly
  subFcd <- textOfChild "SubFmlyCd" fmly
  pure (Text.intercalate "-" [cd, fcd, subFcd])

txDtlsListOf :: XML.Element -> [XML.Element]
txDtlsListOf ntry = maybe [] (childrenNamed "TxDtls") (childNamed "NtryDtls" ntry)

isBooked :: XML.Element -> Bool
isBooked ntry = textOfChild "Sts" ntry == Just "BOOK"

balanceFor :: [Text] -> XML.Element -> Either ImportParseError (Maybe Cents)
balanceFor codes stmt = case matchingBalances of
  [] -> Right Nothing
  (balEl : _) -> do
    amtEl <- require (MalformedXml "balance missing Amt") (childNamed "Amt" balEl)
    checkCcy amtEl
    rawAmt <- require (MalformedXml "balance has an unparseable Amt") (parseEuroCentsFlexible (elementText amtEl))
    ind <- require (MalformedXml "balance missing CdtDbtInd") (textOfChild "CdtDbtInd" balEl)
    pure (Just (if ind == "DBIT" then negateCents rawAmt else rawAmt))
  where
    matchingBalances =
      [ balEl
      | balEl <- childrenNamed "Bal" stmt
      , Just code <- [textOfPath ["Tp", "CdOrPrtry", "Cd"] balEl]
      , code `elem` codes
      ]

ibanOf :: XML.Element -> Maybe Text
ibanOf acct = textOfPath ["Id", "IBAN"] acct <|> textOfPath ["Id", "Othr", "Id"] acct

-- * Generic, namespace-agnostic element navigation

childElements :: XML.Element -> [XML.Element]
childElements el = [e | XML.NodeElement e <- XML.elementNodes el]

localName :: XML.Element -> Text
localName = XML.nameLocalName . XML.elementName

childrenNamed :: Text -> XML.Element -> [XML.Element]
childrenNamed name el = filter ((== name) . localName) (childElements el)

childNamed :: Text -> XML.Element -> Maybe XML.Element
childNamed name el = listToMaybe (childrenNamed name el)

elementText :: XML.Element -> Text
elementText el = Text.concat [t | XML.NodeContent t <- XML.elementNodes el]

textOfChild :: Text -> XML.Element -> Maybe Text
textOfChild name el = elementText <$> childNamed name el

followPath :: [Text] -> XML.Element -> Maybe XML.Element
followPath [] el = Just el
followPath (p : ps) el = childNamed p el >>= followPath ps

textOfPath :: [Text] -> XML.Element -> Maybe Text
textOfPath path el = elementText <$> followPath path el

-- * Finalizing: deciding Primary vs. Fallback 'ImportHash' per row

-- | §2.2: a row takes the Primary rule whenever it carries a real
-- @\<AcctSvcrRef\>@ (direct, or via the @Refs\/\<Ntry\>\<NtryRef\>@
-- fallback chain already resolved in 'entryToRows'); only a row with
-- no usable reference at all falls back to the sort-and-ordinal rule,
-- which needs every fallback row in the statement collected first.
finalize :: Text -> [RawRow] -> [ImportedRow]
finalize stmtIban raws = map snd (sortOn fst (primaryPairs ++ fallbackPairs))
  where
    isPrimary r = maybe False (\ref -> not (Text.null ref) && ref /= "NOTPROVIDED") (rrAcctSvcrRef r)
    primaryRaws = filter isPrimary raws
    fallbackRaws = filter (not . isPrimary) raws

    primaryPairs =
      [ (rrIndex r, rowFrom r (camt053Hash stmtIban (fromMaybe "" (rrAcctSvcrRef r)) (rrBatchIdx r) (rrBookingDate r) (rrAmount r)))
      | r <- primaryRaws
      ]

    fallbackPairs = concatMap ordinalsForDay (groupBy sameDay (sortOn rrBookingDate fallbackRaws))
    sameDay a b = rrBookingDate a == rrBookingDate b

    ordinalsForDay dayRows = concatMap ordinalsForTuple (groupBy sameTuple (sortOn tupleKey dayRows))
      where
        tupleKey r = (rrAmount r, rrCounterpartyIban r, rrPayee r, rrRemittance r)
        sameTuple a b = tupleKey a == tupleKey b

    ordinalsForTuple tupleRows =
      [ ( rrIndex r
        , rowFrom
            r
            (camt053FallbackHash stmtIban (rrBookingDate r) (rrValueDate r) (rrAmount r) (rrCounterpartyIban r) (rrPayee r) (rrRemittance r) ord)
        )
      | (ord, r) <- zip [0 :: Int ..] tupleRows
      ]

    rowFrom r h =
      ImportedRow
        { irBookingDate = rrBookingDate r
        , irValueDate = rrValueDate r
        , irAmount = rrAmount r
        , irSuggestedPayee = rrPayee r
        , irCounterpartyIban = if Text.null (rrCounterpartyIban r) then Nothing else Just (rrCounterpartyIban r)
        , irRemittance = rrRemittance r
        , irBankTxCode = rrBankTxCode r
        , irImportHash = h
        }
