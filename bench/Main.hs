-- | @tasty-bench@ suite (profiling-and-benchmarks spec §4): pure
-- domain folds, SQLite-backed Db.* operations, and full end-to-end WAI
-- 'Api.application' requests (gzip included), all against the same
-- deterministic 1y\/5y\/10y synthetic ledgers 'BenchWorld' builds.
--
-- Every timed 'bench' forces its result via 'nf'\/'nfIO' on a strict
-- 'Int'\/'Data.Int.Int64'\/'LBS.ByteString' length — never a bare
-- 'whnf' on a lazy @[MonthlyBudget]@\/@Html ()@ thunk that @StrictData@
-- alone wouldn't deeply force — via small "digest" folds that touch
-- every element of the result instead of hand-writing an 'NFData'
-- instance for every @Domain.*@ record (@deepseq@ is a
-- @bucktracker-bench@-only dependency, never added to the library
-- itself). Every input (a 'BenchWorld.World', a built pool\/'Application',
-- a synthetic statement) is passed as an explicit argument to the
-- benchmarked function, never closed over as a top-level CAF, so GHC
-- can't fold the whole computation away at compile time
-- (profiling-and-benchmarks spec §4.3).
module Main (main) where

import Api (application)
import Api.Assets (emptyAssetManifest)
import Api.Middleware (generateCsrfToken)
import Api.Monad (AppEnv (AppEnv))
import Infra.Webhook (noopWebhookDispatcher)
import Api.View.Budget (BudgetPageView (..), budgetContent)
import Api.View.Common (RenderCtx (..), runView)
import BenchWorld (Scale (Large, Medium, Small), World (..), buildAndSeedWorld, scaleLabel)
import Control.DeepSeq (force)
import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int64)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Vault.Lazy as Vault
import Db.Backup (mkSerializedBackupAction)
import Db.Budget (BudgetHistorySnapshot (..), loadBudgetHistorySnapshot)
import Db.Handle (DbPool, withDbConn, wrapDbPool)
import Db.Import (CommitAction (CommitInflow), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import Db.Pool (closePool, createPool)
import Db.Transaction (countAllTransactions)
import Domain.Account (Account, isOnBudget)
import Domain.Budget (MonthlyBudget (..), available, budgetFor, carriedDebtTotal, defaultCategoryRolloverPolicy, rolloverMonthsWith)
import Domain.Import (DuplicateStatus (ExactDuplicate, NewEntry, PossibleDuplicate), ImportParseError, ImportedRow (..), ParsedStatement (..))
import Domain.Import.AbnTab (parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
import Domain.Import.Csv (CsvPreset (PresetGenericEuBank), parseCsv)
import Domain.Report
  ( CashFlowMonth (..)
  , CategorySpending (..)
  , GroupSpending (..)
  , NetWorthPoint (..)
  , OpeningBalancePolicy (IncludeOpeningBalances)
  , buildCashFlowSeries
  , buildNetWorthSeries
  , buildSpendingBreakdown
  )
import Domain.Settings (NumberLocale (LocaleEnUs), defaultUserSettings)
import Domain.Transaction (Transaction)
import Domain.Types (ImportHash, YearMonth, centsValue, importHashToText, mkImportHash, zeroCents)
import Lucid (renderBS)
import Network.HTTP.Types (statusCode)
import Network.Wai (Application, Request, requestHeaderHost, requestHeaders)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus), defaultRequest, request, runSession, setPath)
import Paths_bucktracker (getDataDir)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stderr, stdout, utf8)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (localOption, mkTimeout)
import Test.Tasty.Bench

main :: IO ()
main = do
  -- tasty-bench's own report prints Unicode (e.g. "\956s") regardless
  -- of the host console's codepage; without this, Windows's default
  -- (non-UTF-8) stdout encoding crashes mid-run (commitBuffer: invalid
  -- argument) the first time it tries to.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  runBenchmarks

runBenchmarks :: IO ()
runBenchmarks =
  withScalePool Small $ \smallWorld _smallApp smallPool ->
    withScalePool Medium $ \mediumWorld mediumApp mediumPool ->
      withScalePool Large $ \largeWorld largeApp largePool ->
        -- A second, fully independent 50k-row 'Large' pool, solely for
        -- "commitImportBatch (500 rows)" (PROF-02): that benchmark's
        -- own writes must never land in 'largePool', which
        -- "classifyDuplicates" and the "http (gzip)" group both read
        -- afterwards and need to stay at exactly 50,000 rows.
        withScalePool Large $ \commitWorld _commitApp commitPool -> do
        -- Forced once, eagerly, here — not inside any timed 'bench':
        -- otherwise the *first* measured iteration of whichever
        -- benchmark happens to run first would quietly also be paying
        -- to build these two fixtures from scratch.
        let !camt053Fixture = force (synthCamt053 500)
            !abnTabFixture = force (synthAbnTab 500)
            !csvFixture = force (synthCsv 5000)
            importRows = either (const []) (.rows) (parseAbnTab abnTabFixture)
            importTargetAccount = firstOnBudget largeWorld
            commitTargetAccount = firstOnBudget commitWorld

        -- A dry run so payload sizes (profiling-and-benchmarks spec
        -- §4.2) get reported once, outside the timed loop, and so the
        -- first *measured* HTTP iteration isn't also paying for any
        -- one-off lazy initialization inside the WAI stack. Also a
        -- real sanity check — a non-200 here (e.g. a host-allowlist
        -- 400) would otherwise silently turn every HTTP benchmark
        -- into "how fast can we serve an error page".
        mediumBudgetResp <- runSession (request (gzipGet "/budget")) mediumApp
        largeBudgetResp <- runSession (request (gzipGet "/budget")) largeApp
        largeReportsResp <- runSession (request (gzipGet "/reports")) largeApp
        largeSearchResp <- runSession (request (gzipGet "/transactions?q=Bench")) largeApp
        largeForecastResp <- runSession (request (gzipGet "/forecast?horizon=20y")) largeApp
        putStrLn ("bench: parsed " <> show (either (const 0) (length . (.rows)) (parseCsv PresetGenericEuBank csvFixture)) <> " synthetic CSV rows")
        forM_ [("GET /transactions?q=Bench", largeSearchResp), ("GET /forecast?horizon=20y", largeForecastResp)] $ \(label, resp) ->
          putStrLn
            ( "bench: " <> label <> " (50k tx, gzip) status="
                <> show (statusCode (simpleStatus resp))
                <> " compressed body="
                <> show (LBS.length (simpleBody resp))
                <> " bytes"
            )
        putStrLn ("bench: parsed " <> show (length importRows) <> " synthetic ABN TAB rows for the import benchmarks")
        putStrLn
          ( "bench: GET /budget (15k tx, gzip) status="
              <> show (statusCode (simpleStatus mediumBudgetResp))
              <> " compressed body="
              <> show (LBS.length (simpleBody mediumBudgetResp))
              <> " bytes"
          )
        putStrLn
          ( "bench: GET /budget (50k tx, gzip) status="
              <> show (statusCode (simpleStatus largeBudgetResp))
              <> " compressed body="
              <> show (LBS.length (simpleBody largeBudgetResp))
              <> " bytes"
          )
        putStrLn
          ( "bench: GET /reports (50k tx, gzip) status="
              <> show (statusCode (simpleStatus largeReportsResp))
              <> " compressed body="
              <> show (LBS.length (simpleBody largeReportsResp))
              <> " bytes"
          )

        -- Another real sanity check (and the reason @sqlite-simple@ is
        -- a direct @bucktracker-bench@ dependency, not just pulled in
        -- transitively through @bucktracker@): confirms 'BenchWorld'
        -- actually seeded the transaction count each 'BenchWorld.Scale'
        -- promises, straight from the table, independent of whatever
        -- 'buildAndSeedWorld' itself returned in memory.
        forM_ [(Small, smallWorld, smallPool), (Medium, mediumWorld, mediumPool), (Large, largeWorld, largePool)] $
          \(s, _w, pool) -> do
            n <- withDbConn pool countAllTransactions
            putStrLn ("bench: " <> scaleLabel s <> " seeded transactions table row count = " <> show n)

        -- One counter per run, bumped once per "commitImportBatch"
        -- iteration (PROF-02) so every iteration's 'CommitRowInput's
        -- carry a never-before-seen 'ImportHash' suffix and genuinely
        -- insert 500 fresh rows into 'commitPool', instead of every
        -- iteration after the first silently hitting
        -- 'Domain.Import.ExactDuplicate' on the same fixed hashes and
        -- skipping every write.
        commitIterationCounter <- newIORef (0 :: Int)

        defaultMain
          [ -- Fast, deterministic pure folds: left at tasty-bench's own
            -- default 'RelStDev' (5%) rather than the looser 30% below
            -- (PROF-03) -- a real 10-25% regression here must still
            -- show up as a failure, not disappear into a wider noise
            -- band that only the noisy I/O-bound groups actually need.
            --
            -- 'mkTimeout' 15s is paired with that 5% default (not asked
            -- for by PROF-03, but needed to make it actually usable):
            -- without any 'Timeout', a benchmark whose real variance
            -- is GC-pause jitter rather than reducible sampling noise
            -- (the 50k-row "rolloverMonths"/10y fold measured 393 MB
            -- peak memory elsewhere in this same suite) can sit below
            -- 5% forever -- verified empirically, it ran past 8 minutes
            -- with zero progress before this was added. 15s still lets
            -- every genuinely-5%-reachable domain benchmark (all of
            -- them except that one 10y fold, in practice) converge on
            -- its own; it only caps the one that can't.
            localOption (mkTimeout 15000000) $
              bgroup
                "domain"
                [ bgroup
                    "rolloverMonths"
                    [ bench (scaleLabel s) (nf (digestBudgets . rolloverMonthsOf w) w.wTransactions)
                    | (s, w) <- [(Small, smallWorld), (Medium, mediumWorld), (Large, largeWorld)]
                    ]
                , bench "reports (10y): net-worth+spending+cash-flow" (nf digestReports largeWorld)
                , bench "parseCamt053 (500 entries)" (nf (digestParsed . parseCamt053) camt053Fixture)
                , bench "parseAbnTab (500 entries)" (nf (digestParsed . parseAbnTab) abnTabFixture)
                , bench "parseCsv (5000 rows)" (nf (digestParsed . parseCsv PresetGenericEuBank) csvFixture)
                ]
          , -- A 30% relative-stdev target (tasty-bench's own default is
            -- 5%) -- these end-to-end SQLite+WAI+gzip benchmarks are
            -- noisy enough (disk flushes, GC pauses) that chasing 5%
            -- would mean dozens of extra iterations each for no real
            -- precision gain; 30% is still tight enough to catch a real
            -- regression (a query losing its index, a render getting
            -- 2x slower) while keeping the whole suite inside the
            -- profiling-and-benchmarks spec's §5 "< 20 seconds" budget
            -- on a bare `stack bench` with no manual `--stdev`
            -- override.
            localOption (RelStDev 0.30) $
              bgroup
                "db"
                [ bgroup
                    "loadBudgetHistory+render"
                    [ bench (scaleLabel s) (nfIO (fmap LBS.length (loadAndRenderBudget pool (NonEmpty.last w.wMonths))))
                    | (s, w, pool) <- [(Small, smallWorld, smallPool), (Medium, mediumWorld, mediumPool), (Large, largeWorld, largePool)]
                    ]
                , bench
                    "commitImportBatch (500 rows)"
                    (nfIO (commitFreshBatch commitIterationCounter commitPool commitTargetAccount importRows))
                , bench
                    "classifyDuplicates (500 vs existing)"
                    (nfIO (digestDuplicates <$> withDbConn largePool (\conn -> classifyDuplicates conn importTargetAccount.id importRows)))
                ]
          , localOption (RelStDev 0.30) $
              bgroup
                "http (gzip)"
                [ bench "GET /budget (15k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/budget")) mediumApp)))
                , bench "GET /budget (50k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/budget")) largeApp)))
                , bench "GET /reports (50k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/reports")) largeApp)))
                , bench "GET /transactions?q=Bench (50k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/transactions?q=Bench")) largeApp)))
                , -- Every transfer's payee is the literal "Transfer", so this one's
                  -- page is all transfer legs: the only search that needs to
                  -- know, per row, whether the *other* leg is reconciled.
                  bench "GET /transactions?q=Transfer (50k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/transactions?q=Transfer")) largeApp)))
                , bench "GET /forecast?horizon=20y (50k tx)" (nfIO (fmap (LBS.length . simpleBody) (runSession (request (gzipGet "/forecast?horizon=20y")) largeApp)))
                ]
          ]

-- | Builds one fresh temp-file pool, seeds it with exactly one
-- 'BenchWorld.Scale'’s worth of data, and hands back that scale's
-- 'World', 'Application' and raw 'DbPool' for the duration of
-- @action@ — each scale gets its own isolated database, so "15k tx"
-- and "50k tx" never mean "whatever's accumulated in one shared db so
-- far".
withScalePool :: Scale -> (World -> Application -> DbPool -> IO a) -> IO a
withScalePool scale action =
  withSystemTempDirectory "bucktracker-bench" $ \dir ->
    bracket (createPool (dir </> "bench.db") Nothing) closePool $ \pool -> do
      staticDir <- (</> "static") <$> getDataDir
      csrfToken <- generateCsrfToken
      multipartVaultKey <- Vault.newKey
      let dbPool = wrapDbPool Nothing pool
      createBackup <- mkSerializedBackupAction dbPool (dir </> "bench.db")
      let appEnv = AppEnv dbPool staticDir (dir </> "bench.db") 8080 csrfToken multipartVaultKey (Just createBackup) emptyAssetManifest noopWebhookDispatcher
          app = application appEnv
      world <- withDbConn dbPool (`buildAndSeedWorld` scale)
      action world app dbPool

-- | A same-origin GET with @Accept-Encoding: gzip@ —
-- 'Api.Middleware.securityMiddleware' checks @Host@ on every request,
-- same as "test/Api/Setup.hs"'s own test harness.
gzipGet :: BS8.ByteString -> Request
gzipGet path =
  (setPath defaultRequest path)
    { requestHeaders = [("Host", "localhost:8080"), ("Accept-Encoding", "gzip")]
    , requestHeaderHost = Just "localhost:8080"
    }

-- | On-budget accounts first, then every account as a fallback, so one
-- pattern match covers both -- avoids the partial 'NonEmpty.fromList'
-- (CLAUDE.md "Total functions only"). The truly-empty branch is
-- self-referential and lazy, the same "statically known to never
-- actually be forced" idiom 'BenchWorld.startMonth' already uses:
-- every 'BenchWorld.Scale' seeds at least 6 accounts, at least one of
-- them on-budget.
firstOnBudget :: World -> Account
firstOnBudget w = case filter isOnBudget w.wAccounts ++ w.wAccounts of
  (a : _) -> a
  [] -> firstOnBudget w -- unreachable: see the Haddock above

-- | PROF-02: every measured "commitImportBatch" iteration bumps
-- @counter@ once and suffixes every row's 'ImportHash' with the new
-- count, so this iteration's rows are all-new and @commitImportBatch@
-- genuinely inserts 500 fresh rows rather than hitting
-- 'Domain.Import.ExactDuplicate' against whatever a previous iteration
-- already committed. Force-fails loudly (@error@, not a silently
-- wrong digest) on an outright 'Domain.Error.DomainError' or on
-- @imported@ coming back short of @length rows@ — either means this
-- iteration didn't actually do 500 fresh inserts, which would quietly
-- turn the reported timing into "how fast can we skip a batch".
commitFreshBatch :: IORef Int -> DbPool -> Account -> [ImportedRow] -> IO Int
commitFreshBatch counter pool targetAccount rows = do
  n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
  result <- withDbConn pool (\conn -> commitImportBatch conn targetAccount.id (map (toCommitRow n) rows))
  case result of
    Left err -> error ("bench: commitImportBatch (iteration " <> show n <> ") failed: " <> show err)
    Right (imported, _skipped)
      | imported == length rows -> pure imported
      | otherwise ->
          error
            ( "bench: commitImportBatch (iteration " <> show n <> ") only imported "
                <> show imported
                <> "/"
                <> show (length rows)
                <> " rows -- stale/duplicate ImportHash?"
            )

toCommitRow :: Int -> ImportedRow -> CommitRowInput
toCommitRow n row =
  CommitRowInput
    { criDay = row.bookingDate
    , criAmount = row.amount
    , criPayee = row.suggestedPayee
    , criHash = suffixImportHash n row.importHash
    , criAction = CommitInflow
    , criSaveRule = False
    }

-- | Appends @-\<n\>@ to an 'ImportHash'’s underlying text — see
-- 'commitFreshBatch'. Goes through 'mkImportHash' rather than the
-- (unexported, sealed) raw constructor, same as every other caller.
suffixImportHash :: Int -> ImportHash -> ImportHash
suffixImportHash n h = mkImportHash (importHashToText h <> Text.pack ('-' : show n))

loadAndRenderBudget :: DbPool -> YearMonth -> IO LBS.ByteString
loadAndRenderBudget pool ym = withDbConn pool $ \conn -> do
  history <- loadBudgetHistorySnapshot conn ym
  csrf <- generateCsrfToken
  let viewedBudget = budgetFor ym history.budgets
      view =
        BudgetPageView
          { err = Nothing
          , successMsg = Nothing
          , ym = ym
          , groups = history.groups
          , categories = history.categories
          , categoryMonths = viewedBudget.categoryMonths
          , rta = viewedBudget.readyToAssign
          , carriedDebt = carriedDebtTotal viewedBudget
          , locale = LocaleEnUs
          , goals = Map.empty
          , goalPlanTotal = zeroCents
          , savingsParity = Nothing
          }
      ctx = RenderCtx {csrf = csrf, manifest = emptyAssetManifest, settings = defaultUserSettings}
  pure (renderBS (runView ctx (budgetContent view)))

rolloverMonthsOf :: World -> [Transaction] -> [MonthlyBudget]
rolloverMonthsOf w = rolloverMonthsWith (const defaultCategoryRolloverPolicy) w.wAccounts (map (.id) w.wCategories) (NonEmpty.toList w.wMonths) w.wAssignments

digestBudgets :: [MonthlyBudget] -> Int64
digestBudgets mbs =
  sum (map (centsValue . (.readyToAssign)) mbs)
    + sum [centsValue (available cm) | mb <- mbs, cm <- mb.categoryMonths]

digestReports :: World -> Int64
digestReports w =
  sum (map (centsValue . (.totalAssets)) netWorth)
    + sum [centsValue cs.netSpent | g <- spending, cs <- g.categories]
    + sum (map (centsValue . (.netSpent)) spending)
    + sum (map (centsValue . (.netCashFlow)) cashFlow)
  where
    months = NonEmpty.toList w.wMonths
    netWorth = buildNetWorthSeries w.wAccounts months w.wTransactions
    spending = buildSpendingBreakdown w.wAccounts w.wCategories w.wCategoryGroups (NonEmpty.last w.wMonths) w.wTransactions
    cashFlow = buildCashFlowSeries IncludeOpeningBalances w.wAccounts months w.wTransactions

digestParsed :: Either ImportParseError ParsedStatement -> Int64
digestParsed = either (const (-1)) (sum . map (centsValue . (.amount)) . (.rows))

-- | Tallies how many rows landed in each 'DuplicateStatus' bucket (via
-- a real 'Map.Strict' fold, not just a flat sum) and folds the tally
-- itself down to one 'Int' — forces every row's classification, same
-- as the simpler digests elsewhere in this module.
digestDuplicates :: [(ImportedRow, DuplicateStatus)] -> Int
digestDuplicates rows = Map.size tally + sum (Map.elems tally)
  where
    tally = Map.fromListWith (+) [(tagStatus s, 1 :: Int) | (_, s) <- rows]
    tagStatus NewEntry = 0 :: Int
    tagStatus ExactDuplicate = 1
    tagStatus PossibleDuplicate {} = 2

-- | A 500-entry synthetic CAMT.053 statement (profiling-and-benchmarks
-- spec §4.2) — the same shape as "test/fixtures/abn-amro/abn_amro_sample.camt053.xml"'s
-- entry #1 (a plain SEPA credit), repeated with a varying ref\/date\/
-- amount, so 'Domain.Import.Camt053.parseCamt053' does real,
-- representative XML\/@RltdPties@\/@RmtInf@ work 500 times over
-- instead of parsing 500 near-empty stub entries.
synthCamt053 :: Int -> LBS.ByteString
synthCamt053 n = header <> LBS8.concat (map entryXml [1 .. n]) <> footer
  where
    header =
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
      \<Document xmlns=\"urn:iso:std:iso:20022:tech:xsd:camt.053.001.02\">\
      \<BkToCstmrStmt><GrpHdr><MsgId>BENCH-0001</MsgId><CreDtTm>2026-11-25T06:00:00+01:00</CreDtTm></GrpHdr>\
      \<Stmt><Id>STMT-BENCH</Id><ElctrncSeqNb>1</ElctrncSeqNb><CreDtTm>2026-11-25T06:00:00+01:00</CreDtTm>\
      \<Acct><Id><IBAN>NL91ABNA0417164300</IBAN></Id><Ccy>EUR</Ccy></Acct>"
    footer = "</Stmt></BkToCstmrStmt></Document>"
    entryXml i =
      "<Ntry><NtryRef>NTRY-"
        <> LBS8.pack (show i)
        <> "</NtryRef><Amt Ccy=\"EUR\">"
        <> amtXml i
        <> "</Amt><CdtDbtInd>CRDT</CdtDbtInd><Sts>BOOK</Sts><BookgDt><Dt>"
        <> dateXml i
        <> "</Dt></BookgDt><ValDt><Dt>"
        <> dateXml i
        <> "</Dt></ValDt><AcctSvcrRef>BENCH-"
        <> LBS8.pack (show i)
        <> "</AcctSvcrRef><NtryDtls><TxDtls><Refs><AcctSvcrRef>BENCH-"
        <> LBS8.pack (show i)
        <> "</AcctSvcrRef><EndToEndId>E2E-"
        <> LBS8.pack (show i)
        <> "</EndToEndId></Refs><AmtDtls><TxAmt><Amt Ccy=\"EUR\">"
        <> amtXml i
        <> "</Amt></TxAmt></AmtDtls><RltdPties><Dbtr><Nm>Bench Payer "
        <> LBS8.pack (show i)
        <> "</Nm></Dbtr></RltdPties><RmtInf><Ustrd>Bench purchase "
        <> LBS8.pack (show i)
        <> "</Ustrd></RmtInf></TxDtls></NtryDtls></Ntry>"
    amtXml i = let c = 1000 + (i `mod` 50000) in LBS8.pack (show (c `div` 100) <> "." <> pad2 (c `mod` 100))
    dateXml i = LBS8.pack ("2026-" <> pad2 (1 + (i `div` 28) `mod` 12) <> "-" <> pad2 (1 + i `mod` 28))
    pad2 x = if x < 10 then "0" <> show x else show x

-- | A synthetic, fully quoted Generic-preset CSV in ING NL's own column
-- layout (AUDIT-43). Every tenth description embeds both the delimiter
-- and a doubled quote, so the tokenizer's escape path is measured too,
-- not only its plain one.
synthCsv :: Int -> LBS.ByteString
synthCsv n = LBS8.concat (header : map rowFor [1 .. n])
  where
    header = quoted ["Datum", "Naam / Omschrijving", "Rekening", "Tegenrekening", "Code", "Af Bij", "Bedrag (EUR)", "Mededelingen"]
    quoted cells = LBS8.intercalate ";" ["\"" <> c <> "\"" | c <- cells] <> "\r\n"
    rowFor i =
      quoted
        [ "2026" <> LBS8.pack (pad2 (1 + (i `div` 28) `mod` 12) <> pad2 (1 + i `mod` 28))
        , "Bench Shop " <> LBS8.pack (show i)
        , "NL91ABNA0417164300"
        , "NL20INGB0001234567"
        , "BA"
        , if even i then "Bij" else "Af"
        , LBS8.pack (show (i `mod` 900) <> "," <> pad2 (i `mod` 100))
        , if i `mod` 10 == 0 then "Order \"\"" <> LBS8.pack (show i) <> "\"\"; express" else "Bench purchase reference " <> LBS8.pack (show i)
        ]
    pad2 x = if x < 10 then "0" <> show x else show x

-- | A 500-row synthetic ABN AMRO @.TAB@ statement — row shape mirrors
-- "test/fixtures/abn-amro/abn_amro_sample.tab", with @startBal + amt ==
-- endBal@ held exactly per row ('Domain.Import.AbnTab.parseTabLine'’s
-- one real cross-column invariant; it never checks continuity between
-- rows), so every row is independently well-formed regardless of @n@.
synthAbnTab :: Int -> LBS.ByteString
synthAbnTab n = LBS8.concat (map rowFor [1 .. n])
  where
    rowFor i =
      let amt = (if even i then 1 else -1) * (500 + (i `mod` 20000))
          startC = 100000 :: Int
          endC = startC + amt
          d = dateFor i
       in LBS8.intercalate
            "\t"
            [ "417164300"
            , "EUR"
            , d
            , centsStr startC
            , centsStr endC
            , d
            , signedCentsStr amt
            , "Bench purchase " <> LBS8.pack (show i)
            ]
            <> "\n"
    dateFor i = "2026" <> LBS8.pack (pad2 (1 + (i `div` 28) `mod` 12) <> pad2 (1 + i `mod` 28))
    centsStr c = LBS8.pack (show (c `div` 100) <> "," <> pad2 (abs c `mod` 100))
    signedCentsStr c = (if c < 0 then "-" else "") <> centsStr (abs c)
    pad2 x = if x < 10 then "0" <> show x else show x
