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

    -- * Charts
  , continuationChart
  ) where

import Control.Monad (unless)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid (Attribute, Html, class_, id_, role_, svg_, title_, toHtml)
import Lucid.Base (makeAttribute, makeElement, with)

elementWith :: Text -> [Attribute] -> Html () -> Html ()
elementWith name = with (makeElement name)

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
points_ pts = makeAttribute "points" (Text.pack (unwords [show px <> "," <> show py | (px, py) <- pts]))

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

-- | A trailing-actual-into-projected-future line chart (Track F §5.4):
-- a solid @.chart-line-actual@ polyline (historical, e.g. a trailing
-- 6-12 months of real net worth) joined seamlessly to a dashed
-- @.chart-line-projected@ one (the simulation), plus an optional second
-- dashed @.chart-line-compare@ accent line for a comparison scenario —
-- every actual presentation detail (color, @stroke-dasharray@) lives in
-- a CSS class, never here (module header). Callers project their own
-- domain values onto this module's plain 'Integer' coordinate space via
-- 'scaleToRange' first, same as 'Api.View.Reports.netWorthChart' already
-- does; for the join to read as one continuous line rather than a gap
-- or a double-drawn point, @projectedPts@'s own first point is expected
-- to equal @actualPts@'s last one. Either segment, or the whole chart,
-- degrades to drawing nothing rather than a malformed @points@ attribute
-- when its point list is empty (e.g. a brand new ledger with no
-- historical months yet).
continuationChart
  :: Text
  -> Text
  -> Text
  -> Integer
  -> Integer
  -> [(Integer, Integer)]
  -> [(Integer, Integer)]
  -> Maybe [(Integer, Integer)]
  -> Html ()
continuationChart idPrefix titleText descText chartW chartH actualPts projectedPts mComparePts =
  svg_
    [viewBox_ 0 0 chartW chartH, class_ "chart-forecast", role_ "img", ariaLabelledBy_ (titleId <> " " <> descId)]
    $ do
      title_ [id_ titleId] (toHtml titleText)
      desc_ [id_ descId] (toHtml descText)
      unless (null actualPts) (polyline_ [points_ actualPts, class_ "chart-line-actual"])
      unless (null projectedPts) (polyline_ [points_ projectedPts, class_ "chart-line-projected"])
      maybe mempty (\pts -> unless (null pts) (polyline_ [points_ pts, class_ "chart-line-compare"])) mComparePts
  where
    titleId = idPrefix <> "-title"
    descId = idPrefix <> "-desc"
