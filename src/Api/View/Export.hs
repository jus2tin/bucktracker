-- | Lucid rendering for @\/export@ (AUDIT-28, extended by Track 7 Step
-- T7-2's Data Portability & GDPR Erase UI): the Export Center's own
-- download links, plus the web Archive Restore form. Every download
-- link is a plain @\<a href=...\>@, never an HTMX-driven fetch — a
-- browser's native "follow this link, save the response" behavior is
-- exactly what makes a server's @Content-Disposition: attachment@
-- header actually trigger a file download in the first place. The
-- restore form is a plain (non-HTMX) full-page @multipart/form-data@
-- POST for the same reason @\/settings@'s own main form is (SET1-03):
-- it's a rare, "Danger Zone"-grade action with no snappy-AJAX need, so
-- there's nothing to gain from an HTMX fragment swap here.
module Api.View.Export
  ( exportContent
  ) where

import Data.Text (Text)
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (csrfForm_, errorBanner, successBanner)
import Api.Middleware (CsrfToken)
import Api.View.Common (View, askCsrf)

exportContent :: Maybe Text -> Maybe Text -> View
exportContent err successMsg = do
  csrf <- askCsrf
  relaxHtmlT $
    div_ [id_ "export-content"] $ do
      errorBanner err
      successBanner successMsg
      h1_ "Export"
      p_ "Download your Bucktracker data for backups, to analyze it in another tool, or to take it with you (GDPR Art. 20 data portability)."
      ul_ $ do
        li_ (a_ [href_ "/export/ledger.csv"] "Ledger (CSV)")
        li_ (a_ [href_ "/export/ledger.json"] "Ledger (JSON)")
        li_ (a_ [href_ "/export/transactions.csv"] "Transactions (CSV)")
        li_ (a_ [href_ "/export/budget.csv"] "Budget history (CSV)")
        li_ (a_ [href_ "/export/archive.json"] "Complete portable archive (JSON)")
        li_ (a_ [href_ "/export/snapshot.db"] "Database snapshot (.db)")
      restoreSection csrf

-- | The lossless archive restore form (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §3.1): requires typing the exact phrase @"RESTORE"@ before
-- 'Api.Export.exportRestoreJsonHandler' will touch a single row —
-- never a plain checkbox, which is too easy to tick by muscle memory
-- on a page someone is otherwise just skimming for a download link.
restoreSection :: CsrfToken -> Html ()
restoreSection csrf =
  section_ [class_ "danger-zone"] $ do
    h2_ "Restore from archive"
    p_ "Replaces every account, category, transaction, and rule with what's in the uploaded archive file. A verified backup of the current database is created automatically first."
    csrfForm_
      csrf
      [method_ "post", action_ "/export/restore-json", enctype_ "multipart/form-data"]
      $ do
        label_ $ do
          "Archive file "
          input_ [type_ "file", name_ "archiveFile", accept_ ".json"]
        label_ $ do
          "Type RESTORE to confirm "
          input_ [type_ "text", name_ "confirmPhrase", autocomplete_ "off"]
        button_ [type_ "submit"] "Restore from archive"
