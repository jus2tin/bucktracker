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

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Media ((//), (/:))
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Monad (AppM, askAssetManifest, askCsrfToken, db, withConnEnv)
import Api.View.Common (pageWithStrip)
import Api.View.Export (exportContent)
import qualified Db.Export as Db
import qualified Db.Settings as Db
import Domain.Account (buildAccountsStrip)
import Domain.Export
  ( LedgerExport
  , buildLedgerExport
  , ledgerCsvHeader
  , ledgerRowToFields
  , renderCsvDocument
  , transactionsToLedgerRows
  )
import Domain.Id (fromListId)
import Lucid (Html)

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

type ExportApi =
  "export" :> Get '[HTML] (Html ())
    :<|> "export" :> "ledger.csv" :> Get '[CsvUtf8] (Headers '[Header "Content-Disposition" Text] Text)
    :<|> "export" :> "ledger.json" :> Get '[JsonUtf8] (Headers '[Header "Content-Disposition" Text] LedgerExport)

exportServer :: ServerT ExportApi AppM
exportServer = exportShowFormHandler :<|> exportLedgerCsvHandler :<|> exportLedgerJsonHandler

-- | Exactly one pool checkout per request (Track B §1.4) — the exact
-- same 'Db.Export.loadExportSnapshot' every handler below reuses, so
-- its own Accounts Strip is never a second, separately-timed read.
exportShowFormHandler :: AppM (Html ())
exportShowFormHandler = withConnEnv $ do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  settings <- db Db.getUserSettings
  snapshot <- db Db.loadExportSnapshot
  let stripItems = buildAccountsStrip snapshot.accounts snapshot.transactions
  pure (pageWithStrip manifest csrf settings "Export" stripItems exportContent)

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
