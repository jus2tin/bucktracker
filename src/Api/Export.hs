-- | Routes and page for @\/export@: Track G Step G-4's Ledger Export
-- Center (keep thin, HTTP translation only — CLAUDE.md
-- "Architecture"). All the CSV\/JSON assembly and the CSV formula-
-- injection defense live in "Domain.Export"; the one consistent read
-- snapshot lives in "Db.Export"; all Lucid rendering lives in
-- "Api.View.Export" (AUDIT-28). @\/export\/ledger.csv@\/@.json@ each
-- declare their own custom 'Accept' content type (below) rather than
-- reusing Servant's bundled @'[PlainText]@\/@'[JSON]@, so the
-- @Content-Type@ header always carries a @charset=utf-8@ parameter —
-- this module's own, explicit contract instead of whatever
-- @servant-server@'s defaults happen to render (Servant's bundled
-- @JSON@ renders plain @application\/json@, with no charset at all).
-- 'Network.HTTP.Media.renderHeader' itself renders a parameter as
-- @;key=value@ with no space before the key, per RFC 7231's optional
-- whitespace — @Content-Type: text\/csv;charset=utf-8@, not
-- @text\/csv; charset=utf-8@.
module Api.Export
  ( ExportApi
  , exportServer
  ) where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Network.HTTP.Media ((//), (/:))
import Network.HTTP.Types (hContentType)
import Network.Wai.Parse (File, FileInfo (fileContent), Param)
import Servant hiding (Param)
import Servant.HTML.Lucid (HTML)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Api.Import (VaultMultipart)
import Api.Import.Form (lookupParam)
import Api.Monad
  ( AppM
  , ConnM
  , askAssetManifest
  , askCsrfToken
  , askDbConn
  , askDbPath
  , db
  , localToday
  , withConnEnv
  )
import Api.View.Common (pageWithStrip)
import Api.View.Export (exportContent)
import qualified Db.Archive as Archive
import qualified Db.Backup as Backup
import qualified Db.Export as Db
import qualified Db.Settings as Db
import Domain.Account (buildAccountsStrip)
import Domain.Archive (ArchiveEnvelope)
import Domain.Export
  ( LedgerExport
  , budgetCsvHeader
  , budgetRowToFields
  , buildBudgetCsvRows
  , buildLedgerExport
  , ledgerCsvHeader
  , ledgerRowToFields
  , renderCsvDocument
  , transactionsToLedgerRows
  )
import Domain.Id (fromListId)
import Lucid (Html, renderBS)

-- * Custom content types

-- | @text\/csv;charset=utf-8@ — the exact 'Network.HTTP.Media.MediaType'
-- @GET \/export\/ledger.csv@'s 'Content-Type' header must carry (§5.2).
data CsvUtf8

instance Accept CsvUtf8 where
  contentType _ = "text" // "csv" /: ("charset", "utf-8")

instance MimeRender CsvUtf8 Text where
  mimeRender _ = LBS.fromStrict . TextEncoding.encodeUtf8

-- | @application\/json;charset=utf-8@ — likewise for @\/export\/ledger.json@;
-- Servant's own bundled @JSON@ content type renders plain
-- @application\/json@, with no charset parameter.
data JsonUtf8

instance Accept JsonUtf8 where
  contentType _ = "application" // "json" /: ("charset", "utf-8")

instance Aeson.ToJSON a => MimeRender JsonUtf8 a where
  mimeRender _ = Aeson.encode

-- | @application\/vnd.sqlite3@ — @GET \/export\/snapshot.db@'s own
-- 'Content-Type' (@docs\/phases\/gdpr-portable-bundle-spec.md@ §3.1);
-- renders a 'LBS.ByteString' verbatim (the already-read bytes of a
-- verified, integrity-checked snapshot file — never anything this
-- module encodes itself).
data Sqlite3

instance Accept Sqlite3 where
  contentType _ = "application" // "vnd.sqlite3"

instance MimeRender Sqlite3 LBS.ByteString where
  mimeRender _ = id

type ExportApi =
  "export" :> Get '[HTML] (Html ())
    :<|> "export" :> "ledger.csv" :> Get '[CsvUtf8] (Headers '[Header "Content-Disposition" Text] Text)
    :<|> "export" :> "ledger.json" :> Get '[JsonUtf8] (Headers '[Header "Content-Disposition" Text] LedgerExport)
    :<|> "export" :> "archive.json" :> Get '[JsonUtf8] (Headers '[Header "Content-Disposition" Text] ArchiveEnvelope)
    :<|> "export" :> "transactions.csv" :> Get '[CsvUtf8] (Headers '[Header "Content-Disposition" Text] Text)
    :<|> "export" :> "budget.csv" :> Get '[CsvUtf8] (Headers '[Header "Content-Disposition" Text] Text)
    :<|> "export" :> "snapshot.db" :> Get '[Sqlite3] (Headers '[Header "Content-Disposition" Text] LBS.ByteString)
    :<|> "export" :> "restore-json" :> VaultMultipart 1 10 :> Post '[HTML] (Html ())

exportServer :: ServerT ExportApi AppM
exportServer =
  exportShowFormHandler
    :<|> exportLedgerCsvHandler
    :<|> exportLedgerJsonHandler
    :<|> exportArchiveJsonHandler
    :<|> exportTransactionsCsvHandler
    :<|> exportBudgetCsvHandler
    :<|> exportSnapshotDbHandler
    :<|> exportRestoreJsonHandler

-- | Exactly one pool checkout per request (Track B §1.4) — the exact
-- same 'Db.Export.loadExportSnapshot' every handler below reuses, so
-- its own Accounts Strip is never a second, separately-timed read.
exportShowFormHandler :: AppM (Html ())
exportShowFormHandler = withConnEnv (renderExportFragment Nothing Nothing)

-- | The page render shared by 'exportShowFormHandler' and
-- 'exportRestoreJsonHandler''s own success\/failure outcome (AUDIT-28)
-- — see 'Api.Settings.renderFragment' for the same shape.
renderExportFragment :: Maybe Text -> Maybe Text -> ConnM (Html ())
renderExportFragment err successMsg = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  settings <- db Db.getUserSettings
  snapshot <- db Db.loadExportSnapshot
  let stripItems = buildAccountsStrip snapshot.accounts snapshot.transactions
  pure (pageWithStrip manifest csrf settings "Export" stripItems (exportContent csrf err successMsg))

exportLedgerCsvHandler :: AppM (Headers '[Header "Content-Disposition" Text] Text)
exportLedgerCsvHandler = withConnEnv $ do
  snapshot <- db Db.loadExportSnapshot
  let accountNames = fromListId [(a.id, a.name) | a <- snapshot.accounts]
      categoryNames = fromListId [(c.id, c.name) | c <- snapshot.categories]
      rows = transactionsToLedgerRows accountNames categoryNames snapshot.transactions
      csvText = renderCsvDocument (ledgerCsvHeader : map ledgerRowToFields rows)
  pure (addHeader "attachment; filename=\"bucktracker-ledger.csv\"" csvText)

exportLedgerJsonHandler :: AppM (Headers '[Header "Content-Disposition" Text] LedgerExport)
exportLedgerJsonHandler = withConnEnv $ do
  snapshot <- db Db.loadExportSnapshot
  let ledger =
        buildLedgerExport
          snapshot.accounts
          snapshot.categoryGroups
          snapshot.categories
          snapshot.assignments
          snapshot.transactions
          snapshot.recurringRules
          snapshot.payeeRules
          snapshot.scenarios
  pure (addHeader "attachment; filename=\"bucktracker-ledger.json\"" ledger)

-- * GET /export/archive.json

-- | Track 7 Step T7-2's web portability download — the exact same
-- @docs\/phases\/gdpr-portable-bundle-spec.md@ §2 'ArchiveEnvelope'
-- the CLI's @--export-archive@ already writes, read off one
-- 'Db.Archive.exportLedgerArchiveConn' snapshot through the opaque
-- 'Db.Handle.DbConn' boundary.
exportArchiveJsonHandler :: AppM (Headers '[Header "Content-Disposition" Text] ArchiveEnvelope)
exportArchiveJsonHandler = withConnEnv $ do
  conn <- askDbConn
  now <- liftIO getCurrentTime
  envelope <- liftIO (Archive.exportLedgerArchiveConn conn now)
  today <- localToday
  pure (addHeader (dateStampedAttachment "bucktracker-archive" "json" today) envelope)

-- * GET /export/transactions.csv

-- | Same flattened ledger shape as @\/export\/ledger.csv@ (Track G Step
-- G-4) — a distinct route\/filename rather than a distinct format, so
-- the Data Portability Center's own naming matches
-- @docs\/phases\/gdpr-portable-bundle-spec.md@ §3.1 without this module
-- maintaining two separately-drifting CSV shapes for the exact same
-- rows.
exportTransactionsCsvHandler :: AppM (Headers '[Header "Content-Disposition" Text] Text)
exportTransactionsCsvHandler = withConnEnv $ do
  snapshot <- db Db.loadExportSnapshot
  let accountNames = fromListId [(a.id, a.name) | a <- snapshot.accounts]
      categoryNames = fromListId [(c.id, c.name) | c <- snapshot.categories]
      rows = transactionsToLedgerRows accountNames categoryNames snapshot.transactions
      csvText = renderCsvDocument (ledgerCsvHeader : map ledgerRowToFields rows)
  pure (addHeader "attachment; filename=\"bucktracker-transactions.csv\"" csvText)

-- * GET /export/budget.csv

-- | Every category's assigned\/activity\/available figures, every
-- month — 'Domain.Export.buildBudgetCsvRows' folds the exact same
-- rollover computation the live @\/budget@ page renders from, so this
-- export can never disagree with it.
exportBudgetCsvHandler :: AppM (Headers '[Header "Content-Disposition" Text] Text)
exportBudgetCsvHandler = withConnEnv $ do
  settings <- db Db.getUserSettings
  snapshot <- db Db.loadExportSnapshot
  let rows =
        buildBudgetCsvRows
          settings
          snapshot.accounts
          snapshot.categoryGroups
          snapshot.categories
          snapshot.assignments
          snapshot.transactions
      csvText = renderCsvDocument (budgetCsvHeader : map budgetRowToFields rows)
  pure (addHeader "attachment; filename=\"bucktracker-budget.csv\"" csvText)

-- * GET /export/snapshot.db

-- | A verified, integrity-checked SQLite snapshot of the whole
-- database (@docs\/phases\/gdpr-portable-bundle-spec.md@ §3.1): steps
-- 'Db.Backup.backupToConn' into a fresh 'withSystemTempDirectory' file
-- ('Db.Backup.backupTo' itself already runs @PRAGMA integrity_check(10)@
-- before it ever renames the copy into place), reads the verified
-- bytes into memory, then lets 'withSystemTempDirectory' clean up the
-- temp directory before this returns. Uses 'Db.Backup.onlineStepPages'\/
-- 'Db.Backup.onlineYieldMicros' (not the CLI's offline pacing) since
-- the Warp server — and its concurrent HTMX writers — is still up while
-- this runs.
exportSnapshotDbHandler :: AppM (Headers '[Header "Content-Disposition" Text] LBS.ByteString)
exportSnapshotDbHandler = do
  outcome <- withConnEnv $ do
    conn <- askDbConn
    sourceDbPath <- askDbPath
    liftIO $ withSystemTempDirectory "bucktracker-export-snapshot" $ \dir -> do
      let destPath = dir </> "snapshot.db"
      backupResult <- Backup.backupToConn conn Backup.onlineStepPages Backup.onlineYieldMicros sourceDbPath destPath
      either (pure . Left) (const (Right . LBS.fromStrict <$> BS.readFile destPath)) backupResult
  case outcome of
    Left _ ->
      throwError
        err500
          { errBody = "Could not create a database snapshot."
          , errHeaders = [(hContentType, "text/plain; charset=utf-8")]
          }
    Right bytes -> do
      today <- localToday
      pure (addHeader (dateStampedAttachment "bucktracker-snapshot" "db" today) bytes)

-- * POST /export/restore-json

-- | Track 7 Step T7-2's web archive restore (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §3.1): requires the exact confirmation phrase @"RESTORE"@ (never
-- just any non-empty text) before a single row is touched, rejecting a
-- missing\/wrong phrase, a missing upload, a file that isn't valid
-- JSON, or a tampered\/invalid archive with a real @400@ — mirrors
-- 'Api.Import.importCommitHandler''s own @(Int, Html ())@-carrying
-- 'ExceptT' shape (never 'Api.Monad.runConnMutation', whose friendly
-- error banners always render at @200@). None of those early exits
-- call 'Db.Archive.restoreLedgerArchiveConn' at all, so none of them
-- can themselves have written anything. CSRF is already enforced
-- upstream by 'Api.Middleware.securityMiddleware' (every @POST@ here
-- goes through it, same as every other mutating route) — nothing
-- extra to check in this handler itself. Always runs
-- 'Db.Archive.ReplaceWithBackup' (never 'Db.Archive.IntoEmpty'): the web
-- UI has no way to assert "this database is already empty" the way the
-- CLI's own @--into-empty@ flag does, and a verified
-- @backups\/pre-restore-*.db@ snapshot taken first is strictly safer
-- than guessing.
exportRestoreJsonHandler :: ([Param], [File LBS.ByteString]) -> AppM (Html ())
exportRestoreJsonHandler (params, files) = do
  outcome <- runExceptT (restoreSteps params files)
  case outcome of
    Right html -> pure html
    Left (200, html) -> pure html
    Left (code, html) ->
      throwError
        err400
          { errHTTPCode = code
          , errBody = renderBS html
          , errHeaders = [(hContentType, "text/html; charset=utf-8")]
          }

restoreSteps :: [Param] -> [File LBS.ByteString] -> ExceptT (Int, Html ()) AppM (Html ())
restoreSteps params files = do
  phrase <- maybe (reject "Type RESTORE to confirm.") pure (lookupParam "confirmPhrase" params)
  rejectUnless (phrase == "RESTORE") "Type RESTORE to confirm."
  fileInfo <- maybe (reject "Choose an archive file to upload.") pure (lookup "archiveFile" files)
  envelope <- either (const (reject "Could not parse this file as a Bucktracker archive.")) pure (Aeson.eitherDecode (fileContent fileInfo))
  result <- lift (withConnEnv (restoreArchiveAction envelope))
  case result of
    Left err -> reject (restoreErrorText err)
    Right () -> lift (withConnEnv (renderExportFragment Nothing (Just successMessage)))
  where
    successMessage = "Ledger restored from the uploaded archive. A verified pre-restore backup was created first."

    reject :: Text -> ExceptT (Int, Html ()) AppM a
    reject msg = do
      html <- lift (withConnEnv (renderExportFragment (Just msg) Nothing))
      throwError (400, html)

    rejectUnless :: Bool -> Text -> ExceptT (Int, Html ()) AppM ()
    rejectUnless cond msg = if cond then pure () else reject msg

-- | The only place 'Db.Archive.restoreLedgerArchiveConn' is ever
-- called — always 'Db.Archive.ReplaceWithBackup', see
-- 'exportRestoreJsonHandler''s own Haddock.
restoreArchiveAction :: ArchiveEnvelope -> ConnM (Either Archive.RestoreError ())
restoreArchiveAction envelope = do
  conn <- askDbConn
  dbPath <- askDbPath
  liftIO (Archive.restoreLedgerArchiveConn conn dbPath Archive.ReplaceWithBackup envelope)

-- | A plain, user-safe rendering of a 'Db.Archive.RestoreError' — never
-- the raw constructor\/exception text.
restoreErrorText :: Archive.RestoreError -> Text
restoreErrorText Archive.RestoreHashMismatch =
  "This archive's checksum does not match its contents; it may be corrupted or was edited after export. Nothing was restored."
restoreErrorText (Archive.RestoreValidationFailed errs) =
  "This archive failed validation (" <> Text.pack (show (NE.length errs)) <> " issue(s)). Nothing was restored."
restoreErrorText Archive.RestoreTargetNotEmpty =
  "Could not restore: the database was not empty. Nothing was restored."
restoreErrorText (Archive.RestoreBackupFailed _) =
  "Could not create the required pre-restore backup; nothing was restored."

-- | @bucktracker-\<base\>-YYYY-MM-DD.\<ext\>@ — the exact filename
-- shape @docs\/phases\/gdpr-portable-bundle-spec.md@ §3.1 names for
-- @\/export\/archive.json@\/@\/export\/snapshot.db@.
dateStampedAttachment :: Text -> Text -> Day -> Text
dateStampedAttachment base ext day =
  "attachment; filename=\"" <> base <> "-" <> Text.pack (formatTime defaultTimeLocale "%Y-%m-%d" day) <> "." <> ext <> "\""
