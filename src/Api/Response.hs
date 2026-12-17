-- | Track 9 Step API-1: the @PageResponse a@ envelope every primary UI
-- route (@\/budget@, @\/transactions@, @\/reports@, @\/accounts@, and
-- @GET \/recurring@) now returns, content-negotiated between
-- 'Servant.HTML.Lucid.HTML' and 'Servant.API.JSON' from one value
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §2) — replacing the
-- old per-handler @Maybe Text@ \"HX-Request\" header dispatch and
-- plain-'Text' @err@\/@successMsg@ pair, and letting a mutating
-- 'Servant.API.UVerb.UVerb' route tag a failed 'Api.Monad.ActionM'
-- pipeline with an honest @422 Unprocessable Entity@ instead of always
-- a bare @200@ with an error banner.
--
-- 'RenderHtmlPage' is the one typeclass a page's own rich payload type
-- implements: 'renderMainHtml' is that page's existing @Api.View.*@
-- content function (only its @csrf@\/@err@\/@successMsg@ arguments move
-- up into the envelope, as 'csrf'\/'flash'); 'pageJson' projects the
-- same rich value down onto the lean, already-'Autodocodec.HasCodec'
-- wire DTO "Api.V1.Dto" defines for the exact same data under
-- @\/api\/v1\/*@ — reused via its own 'Data.Aeson.ToJSON' instance,
-- never re-derived here. One manual 'Data.Aeson.ToJSON' instance on
-- 'PageResponse' itself (never on the rich payload type, which carries
-- HTML-only data like 'Domain.Category.CategoryGroup' values no API
-- caller needs, and so has no sound decode direction to speak of) is
-- what then strictly omits 'csrf'\/'renderMode' from the JSON body
-- (§2.1); @'Servant.API.MimeRender' 'Servant.API.JSON'@ for a
-- 'PageResponse' derives automatically from that one instance,
-- servant-server's own generic @ToJSON a => MimeRender JSON a@.
--
-- @RenderMode@ takes the place of the plain @HX-Request@ 'Maybe' 'Text'
-- header every handler used to branch on directly: 'FullPage' and
-- 'HxFragment' are the ordinary non-HTMX\/HTMX split every page
-- already had; 'HxStripOnly' is the persistent Accounts Strip's own
-- inline reconcile drawer (Track UX Step UX-2,
-- 'Api.Accounts.reconcileAccountHandler' with @returnTo = Just
-- "accounts-strip"@), whose response has to *be* the @\<aside\>@ itself
-- rather than a sibling of it — handled generically below, straight off
-- 'strip'\/'flash', without ever calling 'renderMainHtml' at all;
-- 'HxQuickAdd' is the global @+Transaction@ quick-add dialog's own
-- panel ('Api.Transactions.quickAddPageFrom') — the one mode
-- a page's own 'renderMainHtml' instance has to branch on itself (see
-- 'Api.Transactions'\'s own 'RenderHtmlPage' instance).
module Api.Response
  ( RenderMode (..)
  , FlashBanner (..)
  , PageResponse (..)
  , RenderHtmlPage (..)
  , PageOutcome
  , respondOutcome
  , flashErrorText
  , flashOkText
  ) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Text (Text)
import Lucid (Html, ToHtml (..))
import Lucid.Base (relaxHtmlT)
import Servant.API.UVerb (Union, WithStatus (..))
import Servant.Server.UVerb (respond)

import Api.Assets (AssetManifest)
import Api.Middleware (CsrfToken)
import Api.V1.Dto (toAccountDto)
import Api.View.Common (StripPlacement (InlineStrip, OobStrip), accountsStripAside, accountsStripAsideWithBanner, pageWithStrip)
import Domain.Account (AccountStripItem)
import Domain.Settings (UserSettings (..))

-- | Which shape 'MimeRender' 'HTML' should actually assemble for a
-- given 'PageResponse' — see the module header.
data RenderMode
  = FullPage
  | HxFragment
  | HxStripOnly
  | HxQuickAdd
  deriving stock (Eq, Show)

-- | One banner, carried in the envelope instead of a bare 'Maybe' 'Text'
-- @err@\/@successMsg@ pair. 'FlashWarning' renders with the same
-- styling as 'FlashSuccess' ('Api.Html.successBanner') — no page on
-- this site has ever needed a third, visually distinct banner tone, so
-- this doesn't invent one; it exists purely so a handler can say
-- "succeeded, but with a caveat" (e.g. 'Api.Budget.coverOverspentMessage')
-- without reusing 'FlashError'\'s wording or styling for what is still,
-- for status-code purposes, a success.
data FlashBanner
  = FlashSuccess Text
  | FlashWarning Text
  | FlashError Text
  deriving stock (Eq, Show)

-- | "Error: ..." text, or 'Nothing' — see 'Api.Html.errorBanner'.
flashErrorText :: Maybe FlashBanner -> Maybe Text
flashErrorText (Just (FlashError t)) = Just t
flashErrorText _ = Nothing

-- | "OK: ..." text for either a success or a warning banner, or
-- 'Nothing' — see 'Api.Html.successBanner'.
flashOkText :: Maybe FlashBanner -> Maybe Text
flashOkText (Just (FlashSuccess t)) = Just t
flashOkText (Just (FlashWarning t)) = Just t
flashOkText _ = Nothing

flashToJSON :: FlashBanner -> Value
flashToJSON (FlashSuccess t) = object ["type" .= ("success" :: Text), "message" .= t]
flashToJSON (FlashWarning t) = object ["type" .= ("warning" :: Text), "message" .= t]
flashToJSON (FlashError t) = object ["type" .= ("error" :: Text), "message" .= t]

-- | The class every page's own rich payload type
-- ('Api.Budget.BudgetPageDto', 'Api.Transactions.TransactionsPageDto',
-- ...) implements once: 'renderMainHtml' is that page's existing
-- @Api.View.*@ content function, 'pageJson' is the same value projected
-- down onto the lean "Api.V1.Dto" wire shape for the exact same data —
-- most instances ignore the 'RenderMode' argument entirely (only
-- 'Api.Transactions'\'s own branches on 'HxQuickAdd').
class RenderHtmlPage a where
  pageTitle :: a -> Text
  renderMainHtml :: RenderMode -> CsrfToken -> Maybe FlashBanner -> a -> Html ()
  pageJson :: a -> Value

-- | Every field 'MimeRender' 'HTML'\/'Data.Aeson.ToJSON' need to
-- assemble either representation from one value — see the module
-- header. @settings@\/@manifest@ are only ever read by the 'HTML'
-- rendering path ('Api.Html.pageShell''s own theme\/density\/asset-hash
-- needs); the 'Data.Aeson.ToJSON' instance below never touches them.
data PageResponse a = PageResponse
  { csrf :: CsrfToken
  , renderMode :: RenderMode
  , strip :: [AccountStripItem]
  , flash :: Maybe FlashBanner
  , payload :: a
  , settings :: UserSettings
  , manifest :: AssetManifest
  }

-- | Goes through 'servant-lucid''s own extension point ('Lucid.ToHtml')
-- instead of writing a second, directly-competing @'MimeRender' 'HTML'
-- a@ instance (Track 9 Step API-1, `API1-01`): servant-lucid's blanket
-- @'Lucid.ToHtml' a => 'MimeRender' 'HTML' a@ then picks this instance
-- up on its own — the exact same pattern 'Data.Aeson.ToJSON' below
-- already uses for servant-server's blanket @'ToJSON' a => 'MimeRender'
-- 'JSON' a@ — with no instance-priority pragma of any kind needed.
-- @toHtmlRaw = toHtml@ is sound here because 'pageWithStrip',
-- 'accountsStripAsideWithBanner'\/'accountsStripAside', and every
-- page's own 'renderMainHtml' already return escaped 'Html' (), never a
-- raw, unescaped user string. 'relaxHtmlT' is the standard way to lift
-- that already-concrete @'Html' ()@ (@'Lucid.HtmlT' 'Data.Functor.Identity.Identity'
-- ()@) into 'toHtml''s own @'Monad' m => 'Lucid.HtmlT' m ()@ — nothing
-- here ever runs an effect in @m@ itself.
instance RenderHtmlPage a => ToHtml (PageResponse a) where
  toHtml pr = relaxHtmlT $ case pr.renderMode of
    FullPage -> pageWithStrip pr.manifest pr.csrf pr.settings (pageTitle pr.payload) pr.strip mainHtml
    HxStripOnly -> accountsStripAsideWithBanner pr.settings.numberLocale InlineStrip pr.csrf (flashErrorText pr.flash) (flashOkText pr.flash) pr.strip
    HxFragment -> mainHtml <> accountsStripAside pr.settings.numberLocale OobStrip pr.csrf pr.strip
    HxQuickAdd -> mainHtml <> accountsStripAside pr.settings.numberLocale OobStrip pr.csrf pr.strip
    where
      mainHtml = renderMainHtml pr.renderMode pr.csrf pr.flash pr.payload
  toHtmlRaw = toHtml

-- | @{ "flash": ..., "accountsStrip": [...], "data": ... }@ — strictly
-- never 'csrf' or 'renderMode' (§2.1): a JSON caller gets the same
-- CSRF-free shape regardless of which 'RenderMode' the triggering
-- request's own @HX-Request@ header would have picked for HTML.
instance RenderHtmlPage a => ToJSON (PageResponse a) where
  toJSON pr =
    object
      [ "flash" .= (flashToJSON <$> pr.flash)
      , "accountsStrip" .= map (toJSON . toAccountDto) pr.strip
      , "data" .= pageJson pr.payload
      ]

-- | Every mutating route's own return type (§2.2): @200@ on success, an
-- honest @422 Unprocessable Entity@ — never a bare @200@ with an error
-- banner — on a validation\/'Api.Monad.AppError' failure, for both HTMX
-- and JSON callers alike.
type PageOutcome a = Union '[WithStatus 200 (PageResponse a), WithStatus 422 (PageResponse a)]

-- | Builds a mutating handler's 'PageOutcome' from the already-rendered
-- error\/success 'PageResponse' — call with 'Left' for a failed
-- 'Api.Monad.ActionM' pipeline, 'Right' for a successful one.
respondOutcome :: Applicative m => Either (PageResponse a) (PageResponse a) -> m (PageOutcome a)
respondOutcome (Left errPage) = respond (WithStatus @422 errPage)
respondOutcome (Right okPage) = respond (WithStatus @200 okPage)
