-- | Minimal, pure-integer inline-@\<svg\>@ combinators, built directly
-- on 'Lucid.Base.makeElement'\/'Lucid.Base.makeAttribute' rather than
-- pulling in a charting library: zero new Cabal dependencies, and every
-- coordinate is computed with 'Integer' arithmetic alone (CLAUDE.md
-- "Total functions only" — no 'Double'\/'Float' anywhere, see
-- @docs\/phases\/track-d-reporting-spec.md@ §1). Presentation is always
-- a CSS class (styled in @\/static\/app.css@ against Pico's
-- @--pico-*@ tokens), never an inline @style=\"...\"@ attribute, so a
-- strict @style-src 'self'@ CSP never has anything to block here.
--
-- Deliberately generic (no 'Domain.Types.Cents'\/'Domain.Report' in
-- sight): 'Api.Reports' projects its own domain values onto this
-- module's plain 'Integer' coordinate space via 'scaleToRange' before
-- calling down into it, so a later Track F (@\/forecast@) chart can
-- reuse every combinator here unchanged.
module Api.Svg
  ( -- * Elements

    -- | 'Lucid.svg_' (plain 'Lucid', re-used rather than redefined — it
    -- already supports @svg_ [attrs] children@) is the root element;
    -- everything below it is this module's own.
    g_
  , rect_
  , line_
  , polyline_
  , text_
  , desc_

    -- * Attributes
  , viewBox_
  , x_
  , y_
  , x1_
  , y1_
  , x2_
  , y2_
  , rx_
  , points_
  , ariaLabelledBy_

    -- * Geometry
  , scaleToRange
  ) where

import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid (Html)
import Lucid.Base (Attribute, makeAttribute, makeElement, with)

elementWith :: Text -> [Attribute] -> Html () -> Html ()
elementWith name attrs = with (makeElement name) attrs

leafElement :: Text -> [Attribute] -> Html ()
leafElement name attrs = elementWith name attrs mempty

g_ :: [Attribute] -> Html () -> Html ()
g_ = elementWith "g"

rect_ :: [Attribute] -> Html ()
rect_ = leafElement "rect"

line_ :: [Attribute] -> Html ()
line_ = leafElement "line"

polyline_ :: [Attribute] -> Html ()
polyline_ = leafElement "polyline"

text_ :: [Attribute] -> Html () -> Html ()
text_ = elementWith "text"

-- | The accessible long description paired with a chart's @\<title\>@
-- (plain 'Lucid.title_' works fine inside an @\<svg\>@ too, so this
-- module doesn't redefine it) — together they're what
-- @role=\"img\" aria-labelledby=\"...\"@ on 'svg_' points at. Takes
-- attributes (unlike a bare leaf element) so callers can give it the
-- @id@ that 'ariaLabelledBy_' needs to reference.
desc_ :: [Attribute] -> Html () -> Html ()
desc_ = elementWith "desc"

viewBox_ :: Integer -> Integer -> Integer -> Integer -> Attribute
viewBox_ minX minY w h = makeAttribute "viewBox" (Text.intercalate " " (map showInt [minX, minY, w, h]))

x_ :: Integer -> Attribute
x_ = intAttr "x"

y_ :: Integer -> Attribute
y_ = intAttr "y"

x1_ :: Integer -> Attribute
x1_ = intAttr "x1"

y1_ :: Integer -> Attribute
y1_ = intAttr "y1"

x2_ :: Integer -> Attribute
x2_ = intAttr "x2"

y2_ :: Integer -> Attribute
y2_ = intAttr "y2"

-- | Corner radius, e.g. a rounded stacked-bar segment.
rx_ :: Integer -> Attribute
rx_ = intAttr "rx"

-- | A @\<polyline\>@'s @points@ list, built from typed coordinate pairs
-- instead of a hand-assembled string — there's no way to build a
-- malformed @points@ attribute through this.
points_ :: [(Integer, Integer)] -> Attribute
points_ pts = makeAttribute "points" (Text.pack (intercalate " " [show px <> "," <> show py | (px, py) <- pts]))

-- | @aria-labelledby@ — pairs an 'svg_' with the @id@s of its own
-- @\<title\>@\/'desc_' children (not a built-in Lucid attribute helper).
ariaLabelledBy_ :: Text -> Attribute
ariaLabelledBy_ = makeAttribute "aria-labelledby"

intAttr :: Text -> Integer -> Attribute
intAttr name = makeAttribute name . showInt

showInt :: Integer -> Text
showInt = Text.pack . show

-- | Projects @value@ from the inclusive domain @[domainMin, domainMax]@
-- onto the inclusive range @[rangeMin, rangeMax]@, entirely in
-- 'Integer' arithmetic — the one piece of actual chart math every
-- caller needs (a Cents range onto a pixel-height range, a basis-point
-- share onto a pixel-width range, ...). @value@ is clamped to the
-- domain first, so a point outside the chosen window degrades to
-- drawing at the nearest edge rather than extrapolating off the
-- @viewBox@. A degenerate or empty domain (@domainMax <= domainMin@,
-- e.g. a single-point series) has no meaningful interpolation and
-- always projects to @rangeMin@.
scaleToRange :: (Integer, Integer) -> (Integer, Integer) -> Integer -> Integer
scaleToRange (domainMin, domainMax) (rangeMin, rangeMax) value
  | domainMax <= domainMin = rangeMin
  | otherwise = rangeMin + ((clamped - domainMin) * (rangeMax - rangeMin)) `quot` (domainMax - domainMin)
  where
    clamped = max domainMin (min domainMax value)
