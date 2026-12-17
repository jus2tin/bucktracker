module Api.ImportSpec (spec) where

import Api.Import.Form (resolveCommitBatch)
import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Multipart (MultipartCaps (..), lookupMultipart)
import Api.Setup (bodyContains, withRawTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Vault.Lazy as Vault
import Db.Setup (expectRight)
import Domain.Account (AccountKind (CheckingAccount), mkAccount)
import Domain.Id (emptyIdMap, fromListId)
import Domain.Import (CommitAction (CommitInflow), CommitRowInput (..))
import Domain.Types (AccountId (AccountId))
import Network.HTTP.Types
  ( Header
  , hContentType
  , hCookie
  , hHost
  , methodGet
  , methodPost
  , status200
  , status400
  , status403
  , status404
  , status405
  , status413
  , status422
  )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Parse (FileInfo (..), Param)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleStatus), runSession, setPath, srequest)
import Test.Hspec

spec :: Spec
spec = describe "Api.Import (Track C §4.2)" $ do
  describe "GET /import" $
    it "shows the upload form" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/import" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        bodyContains "statementFile" resp `shouldBe` True

  describe "Typed ImportApi route shape (MOD3B-04)" $ do
    it "returns 405 for GET /import/preview (preview is POST-only)" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/import/preview" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status405

    it "returns 404 for GET /import/unknown (no such subpath)" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/import/unknown" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status404

  describe "lookupMultipart (MOD3B-02: a route's own caps always apply to the middleware's parse)" $ do
    let caps = MultipartCaps {maxFiles = 1, maxFileBytes = 1000}
        file size = ("statementFile", FileInfo "f.txt" "text/plain" (LBS.replicate size 0))
        lookupSeeded files = do
          key <- Vault.newKey
          pure (length . snd <$> lookupMultipart key caps (Vault.insert key ([], files) Vault.empty))

    it "returns a parse exactly at both caps" $
      lookupSeeded [file 1000] `shouldReturn` Just 1
    it "returns a parse without any files" $
      lookupSeeded [] `shouldReturn` Just 0
    it "refuses a file one byte over the size cap" $
      lookupSeeded [file 1001] `shouldReturn` Nothing
    it "refuses one file too many" $
      lookupSeeded [file 1, file 1] `shouldReturn` Nothing
    it "is Nothing, not an error, when the middleware stored no parse at all" $ do
      key <- Vault.newKey
      fmap fst (lookupMultipart key caps Vault.empty) `shouldBe` Nothing

  -- The preview table's own <form> has no enctype, so this is how every
  -- real commit arrives, with and without JavaScript.
  describe "POST /import/commit as application/x-www-form-urlencoded" $ do
    let urlencoded = (hContentType, "application/x-www-form-urlencoded")
        commitFields = [("targetAccountId", "1"), ("rowCount", "0")]
        commit app headers fields =
          srequest' app (SRequest (mkRequest methodPost "/import/commit" (hostHeader "localhost:8080" : urlencoded : headers)) (LBS.fromStrict (renderSimpleQuery False fields)))

    it "reaches the handler with its fields intact on the X-CSRF-Token header path" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <- commit app [cookieHeader csrf, csrfHeader csrf] commitFields
        simpleStatus resp `shouldBe` status200
        bodyContains "Invalid import submission." resp `shouldBe` False

    it "reaches the handler for a statement of several hundred rows too (far over 64 KiB, far under the 2 MiB cap)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        let padding = [("payee_" <> BS8.pack (show i), BS8.replicate 200 'x') | i <- [1 .. 1000 :: Int]]
        resp <- commit app [cookieHeader csrf, csrfHeader csrf] (commitFields ++ padding)
        simpleStatus resp `shouldBe` status200
        bodyContains "Invalid import submission." resp `shouldBe` False

    it "reaches the handler with its fields intact on the _csrf form-field path" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <- commit app [cookieHeader csrf] (("_csrf", tokenBytes csrf) : commitFields)
        simpleStatus resp `shouldBe` status200
        bodyContains "Invalid import submission." resp `shouldBe` False

  describe "POST /import/preview CSRF on a multipart body" $ do
    it "rejects a multipart POST with no X-CSRF-Token header and no _csrf field" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            (previewRequest [hostHeader "localhost:8080", cookieHeader csrf] [("targetAccountId", "1")])
        simpleStatus resp `shouldBe` status403

    it "accepts a multipart body's own _csrf field with no X-CSRF-Token header (non-JS progressive enhancement)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( previewRequest
                [hostHeader "localhost:8080", cookieHeader csrf]
                [("targetAccountId", "1"), ("_csrf", tokenBytes csrf)]
            )
        -- 200, not 403: the CSRF check passed. And the handler itself
        -- still sees "targetAccountId=1" and no file attached — proof
        -- the body was correctly replayed downstream after the CSRF
        -- middleware's own multipart parse, not left half-consumed.
        simpleStatus resp `shouldBe` status200
        bodyContains "Choose a file to upload" resp `shouldBe` True

    it "rejects a multipart body with a wrong _csrf field and no X-CSRF-Token header" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            ( previewRequest
                [hostHeader "localhost:8080", cookieHeader csrf]
                [("targetAccountId", "1"), ("_csrf", wrongToken csrf)]
            )
        simpleStatus resp `shouldBe` status403

    it "still accepts the X-CSRF-Token header path on a multipart body with a file attached (HTMX)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( previewRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [("targetAccountId", "1")]
                "not a real statement"
            )
        -- CSRF passed (not 403); the handler got far enough to try
        -- parsing the (deliberately invalid) file and report a parse
        -- error instead, proving the upload itself came through intact.
        simpleStatus resp `shouldBe` status200
        bodyContains "expected 8" resp `shouldBe` True

  describe "POST /import/commit body size cap (Track C §4.2: 2 MiB)" $
    it "rejects a body over 2 MiB with 413" $
      withRawTestApp $ \(csrf, app) -> do
        let oversized = BS8.replicate (2 * 1024 * 1024 + 1) 'x'
        resp <-
          srequest'
            app
            ( SRequest
                ( mkRequest
                    methodPost
                    "/import/commit"
                    [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")]
                )
                (LBS.fromStrict oversized)
            )
        simpleStatus resp `shouldBe` status413

  describe "POST /import/preview malformed multipart (AUDIT-12)" $
    it "rejects a multipart Content-Type with no boundary parameter with 403, not a 500 crash" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            ( SRequest
                (mkRequest methodPost "/import/preview" [hostHeader "localhost:8080", cookieHeader csrf, (hContentType, "multipart/form-data")])
                "garbage body, no boundary at all, no X-CSRF-Token header either"
            )
        simpleStatus resp `shouldBe` status403

  describe "POST /import/{preview,commit} malformed multipart on the X-CSRF-Token header path (AUDIT-24)" $ do
    -- On the X-CSRF-Token header path Api.Middleware.checkFinalCsrf
    -- never looks at the body (the header match alone is enough), so an
    -- unparseable upload passes CSRF and must still end in a 400. A
    -- missing/mismatched boundary alone doesn't make wai-extra's
    -- parser throw (it degrades to zero parts), so this instead trips
    -- its own num-files cap: two file parts against preview's 1-file
    -- limit, one file part against commit's 0-file limit.
    it "returns 400, not a 500 crash, for /import/preview (exceeds the 1-file cap)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        let twoFiles = LBS.fromStrict (BS.concat [filePart "f1" "a.txt" "hello", filePart "f2" "b.txt" "world", closingBoundary])
        resp <-
          srequest'
            app
            (SRequest (mkRequest methodPost "/import/preview" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, multipartContentType]) twoFiles)
        simpleStatus resp `shouldBe` status400

    it "returns 400, not a 500 crash, for /import/commit (exceeds the 0-file cap)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        let oneFile = LBS.fromStrict (BS.concat [filePart "f1" "a.txt" "hello", closingBoundary])
        resp <-
          srequest'
            app
            (SRequest (mkRequest methodPost "/import/commit" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, multipartContentType]) oneFile)
        simpleStatus resp `shouldBe` status400

  describe "POST /import/commit file upload via the Vault-cached multipart parse (AUDIT-24 / AUDIT-12)" $
    -- The non-JS, no-X-CSRF-Token-header path makes 'Api.Middleware.checkFinalCsrf'
    -- parse this exact multipart body itself (to find its own _csrf
    -- field), under its own, more permissive 1-file options — then
    -- caches that very parse result in the Vault for "Api.Import" to
    -- read back. Without a file-part check of its own, 'handleCommit'
    -- would return that cached (params, files) pair straight through,
    -- completely bypassing 'commitParseOptions''s 0-file cap, since the
    -- body is never reparsed with those options at all.
    it "rejects a file part reaching /import/commit only through the CSRF middleware's own cached parse, with 400" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( commitRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf]
                [("targetAccountId", "1"), ("rowCount", "0"), ("_csrf", tokenBytes csrf)]
                "not a real statement"
            )
        simpleStatus resp `shouldBe` status400

  describe "POST /import/preview category <select> (AUDIT-13: at most one selected)" $
    it "never marks more than one <option> as selected, even with several active categories" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        _ <- createCategory app csrf "Dining" "1"
        _ <- createCategory app csrf "Transport" "1"
        -- A single BEA card row, no IBAN counterparty match, negative
        -- amount: before AUDIT-13, every one of the three categories
        -- above would have carried a "selected" option (invalid HTML,
        -- the last one rendered "wins"); now exactly one <option> (the
        -- placeholder) does. Lucid renders an empty-valued attribute
        -- as the bare HTML5 boolean form (`selected`, not `selected=""`).
        let tabLine = "417164300\tEUR\t20261115\t100,00\t50,00\t20261115\t-50,00\tBEA, Betaalpas               Test Merchant,PAS104          UTRECHT"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] tabLine)
        simpleStatus resp `shouldBe` status200
        bodyContains "Test Merchant" resp `shouldBe` True
        -- Isolate the row's own <select>...</select> before counting,
        -- so the page's unrelated "Import selected rows" button text
        -- can never inflate the count — the pre-AUDIT-13 bug would
        -- have put "selected" on all three categories *inside* this
        -- element, making this 3, not 1.
        let bodyText = TLE.decodeUtf8 (simpleBody resp)
            selectBlock = fst (TL.breakOn "</select>" (snd (TL.breakOn "<select" bodyText)))
        (length (TL.splitOn "selected" selectBlock) - 1) `shouldBe` 1

  describe "POST /import/preview payee escaping (AUDIT-33 XSS regression)" $
    it "escapes a <script>/& payload in a payee, including inside the data-payee attribute" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        -- A plain free-text description (no "/TRTP/"/"BEA"/"GEA" prefix,
        -- so 'Domain.Import.AbnTab.parseLegacyOrFreeText' takes it
        -- as-is, rather than the slash-tagged format, which would
        -- itself split on the "/" inside "</script>").
        let tabLine =
              "417164300\tEUR\t20261115\t100,00\t50,00\t20261115\t-50,00\t<script>alert(1)</script> & co"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] tabLine)
        simpleStatus resp `shouldBe` status200
        bodyContains "<script>alert(1)</script>" resp `shouldBe` False
        bodyContains "&lt;script&gt;alert(1)&lt;/script&gt;" resp `shouldBe` True
        bodyContains "&amp; co" resp `shouldBe` True
        -- The raw payload must not escape a 'data-payee="..."' attribute
        -- boundary either: an unescaped '"' there would let the payload
        -- close the attribute early and inject a live attribute/tag.
        bodyContains "data-payee=\"<script>" resp `shouldBe` False

  describe "POST /import/preview transfer matching (AUDIT-14)" $
    it "never pre-selects an opposite-budget-status or archived IBAN match as a transfer target" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf -- id 1: Checking (on-budget), the import target
        _ <-
          createAccountWithIban app csrf "Investments" "tracking" "NL37ABNA0417164399" -- id 2: Tracking (opposite budget status)
        _ <- createAccountWithIban app csrf "Old Savings" "checking" "NL11ABNA0417164311" -- id 3: Checking, about to be archived
        _ <- archiveAccount app csrf "3"
        -- One row whose counterparty matches the Tracking account's
        -- IBAN, another matching the archived account's IBAN — neither
        -- is a usable transfer target for an on-budget import.
        let tabLines =
              Text.intercalate
                "\r\n"
                [ "417164300\tEUR\t20261120\t100000,00\t50000,00\t20261120\t-50000,00\t/TRTP/SEPA Overboeking/IBAN/NL37ABNA0417164399/BIC/ABNANL2A/NAME/Investments/REMI/test/EREF/NOTPROVIDED"
                , "417164300\tEUR\t20261121\t50000,00\t49000,00\t20261121\t-1000,00\t/TRTP/SEPA Overboeking/IBAN/NL11ABNA0417164311/BIC/ABNANL2A/NAME/Old Savings/REMI/test/EREF/NOTPROVIDED"
                ]
        resp <-
          srequest'
            app
            ( previewRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [("targetAccountId", "1")]
                (TextEncoding.encodeUtf8 tabLines)
            )
        simpleStatus resp `shouldBe` status200
        bodyContains "Transfer -&gt;" resp `shouldBe` False
        bodyContains "Transfer ->" resp `shouldBe` False

  describe "POST /import/preview locale-grouped display vs. parseable hidden value (AUDIT-46 item 3)" $
    it "shows a thousands-grouped amount but keeps the hidden row field ungrouped so /import/commit still parses it" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf -- id 1: Checking (on-budget), the import target
        resp <-
          srequest'
            app
            ( previewRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [("targetAccountId", "1")]
                "417164300\tEUR\t20261122\t50000,00\t48765,44\t20261122\t-1234,56\tBig Store"
            )
        simpleStatus resp `shouldBe` status200
        -- Default 'Domain.Settings.LocaleEnUs' groups thousands with a
        -- comma — the visible cell must show it...
        bodyContains "-1,234.56" resp `shouldBe` True
        -- ...but the hidden 'row0_amount' field (posted straight back to
        -- 'Api.Import.handleCommit''s 'Domain.Money.parseSignedEuros')
        -- must stay ungrouped, or re-submitting this exact preview page
        -- unmodified would fail to parse its own amount.
        bodyContains "name=\"row0_amount\" value=\"-1234.56\"" resp `shouldBe` True

  describe "POST /import/commit Payday Allocation CTA (Track UX Step UX-3)" $
    it "renders 'Allocate now ->' pointing to /budget?month=YYYY-MM once a committed inflow row leaves Ready to Assign positive" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "100.00")
                , ("row0_payee", "Salary")
                , ("row0_hash", "payday-cta-hash")
                , ("row0_action", "inflow")
                , ("row0_existingId", "")
                ]
            )
        simpleStatus resp `shouldBe` status200
        bodyContains "Payday check" resp `shouldBe` True
        bodyContains "Allocate now" resp `shouldBe` True
        bodyContains "/budget?month=2026-11" resp `shouldBe` True

  describe "POST /import/commit Contextual Overspending Nudge (Track UX Step UX-4)" $ do
    it "shows an overspending nudge banner with an inline Cover drawer when a committed categorized row overspends a category" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        resp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-40.00")
                , ("row0_payee", "Groceries Shop")
                , ("row0_hash", "overspend-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                ]
            )
        simpleStatus resp `shouldBe` status200
        bodyContains "class=\"banner warning\"" resp `shouldBe` True
        bodyContains "Groceries is overspent by 40.00" resp `shouldBe` True
        bodyContains "class=\"cover-popover\"" resp `shouldBe` True
        -- UX4-01: /import has no #budget-content element either — this
        -- drawer must be a plain, non-HTMX fallback form (a real
        -- browser POST landing on a full /budget page), never an
        -- hx-post targeting a swap target that was never there.
        bodyContains "action=\"/budget/move\"" resp `shouldBe` True
        bodyContains "hx-post=\"/budget/move\"" resp `shouldBe` False

    it "gives each month's Cover popover a distinct id when one commit overspends the same category in two months (MOD4B-01)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        resp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "2")
                , ("row0_selected", "on")
                , ("row0_date", "2026-10-15")
                , ("row0_amount", "-40.00")
                , ("row0_payee", "Groceries Shop")
                , ("row0_hash", "overspend-oct-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                , ("row1_selected", "on")
                , ("row1_date", "2026-11-15")
                , ("row1_amount", "-50.00")
                , ("row1_payee", "Groceries Shop")
                , ("row1_hash", "overspend-nov-hash")
                , ("row1_action", "category:1")
                , ("row1_existingId", "")
                ]
            )
        simpleStatus resp `shouldBe` status200
        -- Both months overspend the same category (id 1) in one commit
        -- (Api.Import.touchedCategoriesByMonth groups rows by month, so
        -- commitSteps renders one overspendingNudgeBanner -> coverDrawer
        -- per month). Each month's popover needs its own id: a shared
        -- "cover-cat-1" would mean the second month's
        -- popovertarget="cover-cat-1" opens the FIRST month's popover
        -- (document.getElementById resolves to whichever one is first in
        -- the DOM), submitting that popover's stale moveMonth/moveAmount
        -- instead of the one the user actually clicked.
        bodyContains "id=\"cover-cat-1-2026-10\"" resp `shouldBe` True
        bodyContains "id=\"cover-cat-1-2026-11\"" resp `shouldBe` True
        bodyContains "popovertarget=\"cover-cat-1-2026-10\"" resp `shouldBe` True
        bodyContains "popovertarget=\"cover-cat-1-2026-11\"" resp `shouldBe` True

    it "shows no nudge when every row in the commit was a skipped duplicate (UX4-05)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        let dupRow =
              [ ("targetAccountId", "1")
              , ("rowCount", "1")
              , ("row0_selected", "on")
              , ("row0_date", "2026-11-15")
              , ("row0_amount", "-40.00")
              , ("row0_payee", "Groceries Shop")
              , ("row0_hash", "already-imported-hash")
              , ("row0_action", "category:1")
              , ("row0_existingId", "")
              ]
        _ <- srequest' app (commitRequest [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] dupRow)
        -- Re-submitting the exact same row a second time: AUDIT-11's
        -- own hash uniqueness means this one is skipped as a duplicate,
        -- so nothing new was imported — even though the category is
        -- still overspent from the first commit, a fresh nudge about
        -- it here would be stale noise, not news.
        resp <- srequest' app (commitRequest [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] dupRow)
        simpleStatus resp `shouldBe` status200
        bodyContains "already imported, skipped" resp `shouldBe` True
        bodyContains "class=\"banner warning\"" resp `shouldBe` False

  describe "POST /import/commit server-side validation (AUDIT-10)" $ do
    it "rejects a rowCount above the 5000-row cap without looping or crashing" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            (commitRequest [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1"), ("rowCount", "100000000")])
        simpleStatus resp `shouldBe` status422
        bodyContains "Invalid import submission" resp `shouldBe` True

    it "rejects a negative rowCount" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            (commitRequest [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1"), ("rowCount", "-1")])
        simpleStatus resp `shouldBe` status422
        bodyContains "Invalid import submission" resp `shouldBe` True

    it "rejects a commit against a target account that's since been archived" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- archiveAccount app csrf "1"
        resp <-
          srequest'
            app
            (commitRequest [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1"), ("rowCount", "0")])
        simpleStatus resp `shouldBe` status422
        bodyContains "Invalid import submission" resp `shouldBe` True

    it "AUDIT-23: a checked row whose chosen category has since been archived aborts the whole commit with a 400, instead of silently importing 0 rows as if nothing were wrong" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        _ <-
          srequest'
            app
            (SRequest (mkRequest methodPost "/categories/1/archive" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]) "")
        resp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-5.00")
                , ("row0_payee", "Groceries Shop")
                , ("row0_hash", "archived-category-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                ]
            )
        simpleStatus resp `shouldBe` status400
        bodyContains "Row 1" resp `shouldBe` True
        bodyContains "archived" resp `shouldBe` True

    it "AUDIT-23: a checked row with no category selected (the disabled placeholder's empty action) aborts the commit with a 400, writing nothing" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-5.00")
                , ("row0_payee", "Groceries Shop")
                , ("row0_hash", "no-category-hash")
                , ("row0_action", "")
                , ("row0_existingId", "")
                ]
            )
        simpleStatus resp `shouldBe` status400
        bodyContains "Row 1" resp `shouldBe` True
        bodyContains "missing category selection" resp `shouldBe` True

  describe "POST /import/commit 'Save rule' checkbox (Track G Step G-2)" $
    it "a checked saveRule row creates a rule that pre-selects the same category for that payee on a later preview" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        commitResp <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-25.00")
                , ("row0_payee", "Jumbo")
                , ("row0_hash", "save-rule-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                , ("row0_saveRule", "on")
                ]
            )
        simpleStatus commitResp `shouldBe` status200
        -- A brand new statement, same payee, no matching prior
        -- transaction and no IBAN at all: the saved rule is the only
        -- thing that can pre-select anything for this row.
        previewResp <-
          srequest'
            app
            ( previewRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [("targetAccountId", "1")]
                "417164300\tEUR\t20261116\t100,00\t75,00\t20261116\t-25,00\tJumbo"
            )
        simpleStatus previewResp `shouldBe` status200
        let bodyText = TLE.decodeUtf8 (simpleBody previewResp)
            selectBlock = fst (TL.breakOn "</select>" (snd (TL.breakOn "<select" bodyText)))
        optionIsSelected "category:1" selectBlock `shouldBe` True
        -- AUDIT-13: still exactly one selected option, even with a
        -- rule-based default now in the mix.
        (length (TL.splitOn "selected" selectBlock) - 1) `shouldBe` 1

    -- G2-01: a payee rule is only ever a default -- it must never win
    -- over an AUDIT-14 IBAN-matched internal transfer, even when the
    -- rule's own pattern happens to match that same row's payee text.
  describe "POST /import/preview payee-rule default never overrides an IBAN transfer match (Track G Step G-2)" $
    it "keeps the IBAN-matched transfer pre-selected over a same-payee rule's own category default" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf -- id 1: Checking (on-budget), the import target
        _ <- createAccountWithIban app csrf "Savings" "checking" "NL11ABNA0417164311" -- id 2: Checking (on-budget), a valid transfer target
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Misc" "1"
        -- Saves a rule mapping payee "Savings" to the "Misc" category --
        -- deliberately the same text as the transfer counterparty's name
        -- below, so the two defaults genuinely compete for this row.
        _ <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-10")
                , ("row0_amount", "-10.00")
                , ("row0_payee", "Savings")
                , ("row0_hash", "unrelated-rule-seed-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                , ("row0_saveRule", "on")
                ]
            )
        let tabLine =
              "417164300\tEUR\t20261120\t100000,00\t99000,00\t20261120\t-1000,00\t/TRTP/SEPA Overboeking/IBAN/NL11ABNA0417164311/BIC/ABNANL2A/NAME/Savings/REMI/test/EREF/NOTPROVIDED"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] tabLine)
        simpleStatus resp `shouldBe` status200
        bodyContains "Transfer -&gt; Savings" resp `shouldBe` True
        let bodyText = TLE.decodeUtf8 (simpleBody resp)
            selectBlock = fst (TL.breakOn "</select>" (snd (TL.breakOn "<select" bodyText)))
        optionIsSelected "category:1" selectBlock `shouldBe` False
        (length (TL.splitOn "selected" selectBlock) - 1) `shouldBe` 1

  describe "POST /import/rules/{id}/{archive,unarchive,delete} (Track G Step G-2 rule management)" $ do
    it "archive then unarchive round-trips a rule's own listing between the active and archived sections" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        _ <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-25.00")
                , ("row0_payee", "Jumbo")
                , ("row0_hash", "rule-mgmt-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                , ("row0_saveRule", "on")
                ]
            )
        archiveResp <- postRuleAction app csrf "1" "archive"
        simpleStatus archiveResp `shouldBe` status200
        bodyContains "Unarchive" archiveResp `shouldBe` True

        unarchiveResp <- postRuleAction app csrf "1" "unarchive"
        simpleStatus unarchiveResp `shouldBe` status200
        bodyContains "Unarchive" unarchiveResp `shouldBe` False

    it "a CSRF-less POST to a rule management route is rejected, same as every other mutating /import route" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            (SRequest (mkRequest methodPost "/import/rules/1/archive" [hostHeader "localhost:8080", cookieHeader csrf]) "")
        simpleStatus resp `shouldBe` status403

    it "delete removes the rule from the management section entirely" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        _ <- createCategoryGroup app csrf "Everyday"
        _ <- createCategory app csrf "Groceries" "1"
        _ <-
          srequest'
            app
            ( commitRequest
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [ ("targetAccountId", "1")
                , ("rowCount", "1")
                , ("row0_selected", "on")
                , ("row0_date", "2026-11-15")
                , ("row0_amount", "-25.00")
                , ("row0_payee", "Jumbo")
                , ("row0_hash", "rule-delete-hash")
                , ("row0_action", "category:1")
                , ("row0_existingId", "")
                , ("row0_saveRule", "on")
                ]
            )
        deleteResp <- postRuleAction app csrf "1" "delete"
        simpleStatus deleteResp `shouldBe` status200
        bodyContains "Jumbo" deleteResp `shouldBe` False

  describe "POST /import/preview onto an IBAN-linked account: ibanConflict only blocks a real IBAN mismatch (TG4-02)" $ do
    it "accepts ynab_register_sample.csv (a free-text YNAB account name, never an IBAN) without an IBAN-conflict rejection" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccountWithIban app csrf "Checking" "checking" "NL91INGB0001234567"
        ynabCsv <- BS.readFile "test/fixtures/eu-banks/ynab_register_sample.csv"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] ynabCsv)
        simpleStatus resp `shouldBe` status200
        bodyContains "linked to a different IBAN" resp `shouldBe` False
        bodyContains "Albert Heijn" resp `shouldBe` True

    it "accepts an IBAN-less Generic CSV (blank accountRef) without an IBAN-conflict rejection" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccountWithIban app csrf "Checking" "checking" "NL91INGB0001234567"
        let genericCsvNoIban = "Date,Payee,Amount\r\n2026-11-05,Coffee Shop,-4.50\r\n"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] genericCsvNoIban)
        simpleStatus resp `shouldBe` status200
        bodyContains "linked to a different IBAN" resp `shouldBe` False
        bodyContains "Coffee Shop" resp `shouldBe` True

    it "still rejects ing_nl_sample.csv (which does carry its own IBAN) when that IBAN doesn't match the target account's" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccountWithIban app csrf "Checking" "checking" "NL11ABNA0417164311"
        ingCsv <- BS.readFile "test/fixtures/eu-banks/ing_nl_sample.csv"
        resp <-
          srequest'
            app
            (previewRequestWithFile [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf] [("targetAccountId", "1")] ingCsv)
        simpleStatus resp `shouldBe` status200
        bodyContains "linked to a different IBAN" resp `shouldBe` True

  describe "resolveCommitBatch first-key-wins semantics (AUDIT-38)" $ do
    it "resolves a duplicate row0_action key by keeping its first occurrence (\"inflow\" before \"bogus\")" $ do
      targetAccount <- expectRight (mkAccount (AccountId 1) "Checking" CheckingAccount "")
      let accountsById = fromListId [(AccountId 1, targetAccount)]
          params = oneInflowRowParams ++ [("row0_action", "bogus")]
      case resolveCommitBatch targetAccount accountsById emptyIdMap params 1 of
        Left errs -> expectationFailure ("expected success, got " <> show errs)
        Right [row] -> row.criAction `shouldBe` CommitInflow
        Right rows -> expectationFailure ("expected exactly one resolved row, got " <> show (length rows))

    it "resolves the same duplicate key the other way round (\"bogus\" before \"inflow\") to the first, now-invalid value" $ do
      targetAccount <- expectRight (mkAccount (AccountId 1) "Checking" CheckingAccount "")
      let accountsById = fromListId [(AccountId 1, targetAccount)]
          params = ("row0_action", "bogus") : oneInflowRowParams
      resolveCommitBatch targetAccount accountsById emptyIdMap params 1 `shouldBe` Left [(1, "invalid action")]

-- | One selected, otherwise-valid "inflow" row's own form fields
-- (AUDIT-38's own 'resolveCommitBatch' coverage) — @row0_action@ is
-- deliberately included here too, so both tests above can simply
-- append\/prepend a conflicting duplicate of it and let
-- 'Data.Map.Strict.fromListWith'' own first-key-wins semantics decide
-- which one 'resolveCommitBatch' actually sees.
oneInflowRowParams :: [Param]
oneInflowRowParams =
  [ ("row0_selected", "on")
  , ("row0_date", "2026-01-01")
  , ("row0_amount", "10.00")
  , ("row0_payee", "Test Payee")
  , ("row0_hash", "deadbeef")
  , ("row0_action", "inflow")
  ]

-- | Grabs from @marker@ (e.g. @"category:1"@) up to the end of that
-- @\<option\>@'s own opening tag, and checks whether @"selected"@
-- occurs inside it -- robust to Lucid's exact empty-attribute
-- rendering (bare @selected@ vs @selected=\"\"@, see the AUDIT-13 test
-- above), since it only looks at this one option's own tag rather than
-- the raw text of the whole page.
optionIsSelected :: Text.Text -> TL.Text -> Bool
optionIsSelected marker selectBlock =
  TL.isInfixOf "selected" optionTag
  where
    afterMarker = snd (TL.breakOn (TL.fromStrict marker) selectBlock)
    optionTag = fst (TL.breakOn ">" afterMarker)

postRuleAction :: Application -> CsrfToken -> BS.ByteString -> BS.ByteString -> IO SResponse
postRuleAction app csrf ruleId action =
  srequest'
    app
    (SRequest (mkRequest methodPost ("/import/rules/" <> ruleId <> "/" <> action) [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]) "")

-- | Creates "Checking" (id 1, since this is a fresh test database) so
-- the preview tests have a real target account to post against.
createAccount :: Application -> CsrfToken -> IO SResponse
createAccount app csrf =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost "/accounts" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        (LBS.fromStrict (renderSimpleQuery False [("name", "Checking"), ("accountType", "checking")]))
    )

createAccountWithIban :: Application -> CsrfToken -> BS.ByteString -> BS.ByteString -> BS.ByteString -> IO SResponse
createAccountWithIban app csrf name accountType iban =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost "/accounts" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        (LBS.fromStrict (renderSimpleQuery False [("name", name), ("accountType", accountType), ("accountIban", iban)]))
    )

archiveAccount :: Application -> CsrfToken -> BS.ByteString -> IO SResponse
archiveAccount app csrf accId =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost ("/accounts/" <> accId <> "/archive") [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        ""
    )

createCategoryGroup :: Application -> CsrfToken -> BS.ByteString -> IO SResponse
createCategoryGroup app csrf name =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost "/category-groups" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        (LBS.fromStrict (renderSimpleQuery False [("name", name)]))
    )

createCategory :: Application -> CsrfToken -> BS.ByteString -> BS.ByteString -> IO SResponse
createCategory app csrf categoryName groupId =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost "/categories" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        (LBS.fromStrict (renderSimpleQuery False [("categoryName", categoryName), ("groupId", groupId)]))
    )

-- * Multipart body construction

boundary :: BS.ByteString
boundary = "----BucktrackerTestBoundary"

multipartContentType :: Header
multipartContentType = (hContentType, "multipart/form-data; boundary=" <> boundary)

fieldPart :: (BS.ByteString, BS.ByteString) -> BS.ByteString
fieldPart (name, value) =
  BS.concat
    [ "--"
    , boundary
    , "\r\n"
    , "Content-Disposition: form-data; name=\""
    , name
    , "\"\r\n\r\n"
    , value
    , "\r\n"
    ]

filePart :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
filePart name filename content =
  BS.concat
    [ "--"
    , boundary
    , "\r\n"
    , "Content-Disposition: form-data; name=\""
    , name
    , "\"; filename=\""
    , filename
    , "\"\r\n"
    , "Content-Type: text/plain\r\n\r\n"
    , content
    , "\r\n"
    ]

closingBoundary :: BS.ByteString
closingBoundary = "--" <> boundary <> "--\r\n"

multipartBody :: [(BS.ByteString, BS.ByteString)] -> LBS.ByteString
multipartBody fields = LBS.fromStrict (BS.concat (map fieldPart fields ++ [closingBoundary]))

multipartBodyWithFile :: [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> LBS.ByteString
multipartBodyWithFile fields fileContent =
  LBS.fromStrict (BS.concat (map fieldPart fields ++ [filePart "statementFile" "statement.tab" fileContent, closingBoundary]))

previewRequest :: [Header] -> [(BS.ByteString, BS.ByteString)] -> SRequest
previewRequest headers fields = SRequest (mkRequest methodPost "/import/preview" (multipartContentType : headers)) (multipartBody fields)

previewRequestWithFile :: [Header] -> [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> SRequest
previewRequestWithFile headers fields fileContent =
  SRequest (mkRequest methodPost "/import/preview" (multipartContentType : headers)) (multipartBodyWithFile fields fileContent)

commitRequest :: [Header] -> [(BS.ByteString, BS.ByteString)] -> SRequest
commitRequest headers fields = SRequest (mkRequest methodPost "/import/commit" (multipartContentType : headers)) (multipartBody fields)

commitRequestWithFile :: [Header] -> [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> SRequest
commitRequestWithFile headers fields fileContent =
  SRequest (mkRequest methodPost "/import/commit" (multipartContentType : headers)) (multipartBodyWithFile fields fileContent)

-- * Small request helpers (mirrors "Api.SecuritySpec"'s own local helpers)

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = headers
    , requestHeaderHost = lookup hHost headers
    }

get1 :: Application -> BS.ByteString -> [Header] -> IO SResponse
get1 app path headers = srequest' app (SRequest (mkRequest methodGet path headers) "")

srequest' :: Application -> SRequest -> IO SResponse
srequest' app sreq = runSession (srequest sreq) app

hostHeader :: BS.ByteString -> Header
hostHeader h = (hHost, h)

cookieHeader :: CsrfToken -> Header
cookieHeader csrf = (hCookie, "bt_csrf=" <> tokenBytes csrf)

csrfHeader :: CsrfToken -> Header
csrfHeader csrf = ("X-CSRF-Token", tokenBytes csrf)

-- | Same length as the real token (so the constant-time comparison
-- runs its byte-by-byte path instead of short-circuiting on length),
-- but never equal to it.
wrongToken :: CsrfToken -> BS.ByteString
wrongToken csrf = BS8.map (const '0') (tokenBytes csrf)

tokenBytes :: CsrfToken -> BS.ByteString
tokenBytes = TextEncoding.encodeUtf8 . (.unCsrfToken)
