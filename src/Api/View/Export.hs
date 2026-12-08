-- | Lucid rendering for @\/export@ (AUDIT-28): the Ledger Export
-- Center's own download links. Both links are plain @\<a href=...\>@,
-- never an HTMX-driven fetch — a browser's native "follow this link,
-- save the response" behavior is exactly what makes a server's
-- @Content-Disposition: attachment@ header actually trigger a file
-- download in the first place.
module Api.View.Export
  ( exportContent
  ) where

import Lucid

exportContent :: Html ()
exportContent = do
  h1_ "Export"
  p_ "Download your Bucktracker data for backups, or to analyze it in another tool."
  ul_ $ do
    li_ (a_ [href_ "/export/ledger.csv"] "Ledger (CSV)")
    li_ (a_ [href_ "/export/ledger.json"] "Ledger (JSON)")
