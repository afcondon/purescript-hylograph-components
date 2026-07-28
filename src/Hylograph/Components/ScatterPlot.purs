-- | Scatter plot component.
-- |
-- | Second preset in the library. Same contract shape as `BarChart`: typed
-- | Config record, Foldable-polymorphic data, a pure `scatterPlot` function
-- | producing a HATS `Tree`, and a Halogen `Frame` wrapper in a sibling
-- | module.
-- |
-- | Five encoding channels: `x`, `y` (Number), `key` + `tooltip` (String),
-- | and `radius` (Number, per-row point size — use `\_ -> 5.0` for uniform
-- | dots, or a projection to encode a third dimension).
-- |
-- | Axis domains are inferred from data by default; override via
-- | `xDomain` / `yDomain` when you want fixed axes or padded ranges.
module Hylograph.Components.ScatterPlot
  ( Encoding
  , AxisLabels
  , ColorBy
  , Jitter
  , Config
  , Input
  , config
  , scatterPlot
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.Foldable (class Foldable, foldl, maximum, minimum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as StringCU
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Hylograph.HATS
  ( Tree
  , HighlightClass(..)
  , TooltipTrigger(..)
  , elem
  , onCoordinatedHighlightWithTooltip
  , siblings
  , staticNum
  , staticStr
  , withBehaviors
  )
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Scale (applyScale)
import Hylograph.Scale (domain, linear, range) as Scale
import Hylograph.Components.Annotation (Annotation, renderAnnotations)
import Hylograph.Components.Axis (AxisSide(..), continuousAxis)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Mark (MarkShape)
import Hylograph.Components.Mark as Mark
import Hylograph.Components.Series (distinctSeries, seriesColor)
import Hylograph.Components.Theme (Theme)

-- | Continuous colour encoding. When present in `Encoding.colorBy`, each
-- | point's fill colour is derived by normalising `value` against `domain`
-- | and looking the result up in the `interpolator` (e.g.
-- | `Hylograph.Scale.Sequential.interpolateViridis`). Takes precedence over
-- | series-based colouring.
-- |
-- | `domain: Nothing` means auto-derive min/max from the dataset.
type ColorBy r =
  { value :: Record r -> Number
  , interpolator :: Number -> String
  , domain :: Maybe { min :: Number, max :: Number }
  }

type Encoding r =
  { x :: Record r -> Number
  , y :: Record r -> Number
  , series :: Record r -> String
  , shape :: Record r -> MarkShape
  , key :: Record r -> String
  , tooltip :: Record r -> String
  , radius :: Record r -> Number
  , colorBy :: Maybe (ColorBy r)
  }

type AxisLabels = { x :: Maybe String, y :: Maybe String }

-- | Per-axis pixel jitter magnitude. Each point is displaced by a
-- | deterministic value in [-jitter, +jitter] on each axis, seeded from
-- | `encoding.key`. Deterministic means jitter stays put across rerenders.
-- | Set one axis to 0 for a strip-plot effect.
type Jitter = { x :: Number, y :: Number }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , labels :: AxisLabels
  , highlightGroup :: Maybe String
  , xDomain :: Maybe { min :: Number, max :: Number }
  , yDomain :: Maybe { min :: Number, max :: Number }
  , jitter :: Maybe Jitter
  , annotations :: Array Annotation
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with reasonable defaults.
-- |
-- | Caller provides the two essential projections (x, y). `key` defaults to
-- | `show x <> "," <> show y`, `tooltip` to the same, `radius` to 5.0.
-- | Domains auto-computed from data.
config
  :: forall r
   . { x :: Record r -> Number
     , y :: Record r -> Number
     }
  -> Config r
config enc =
  { layout: defaultLayout
  , encoding:
      { x: enc.x
      , y: enc.y
      , series: \_ -> ""
      , shape: \_ -> Mark.Circle
      , key: \row -> show (enc.x row) <> "," <> show (enc.y row)
      , tooltip: \row -> "(" <> show (enc.x row) <> ", " <> show (enc.y row) <> ")"
      , radius: \_ -> 5.0
      , colorBy: Nothing
      }
  , labels: { x: Nothing, y: Nothing }
  , highlightGroup: Nothing
  , xDomain: Nothing
  , yDomain: Nothing
  , jitter: Nothing
  , annotations: []
  }

-- | Build a HATS `Tree` for this scatter plot.
scatterPlot
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
scatterPlot input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout

    rows :: Array (Record r)
    rows = Array.fromFoldable input.dataset

    xs = map enc.x rows
    ys = map enc.y rows

    xMinData = fromMaybe 0.0 (minimum xs)
    xMaxData = fromMaybe 1.0 (maximum xs)
    yMinData = fromMaybe 0.0 (minimum ys)
    yMaxData = fromMaybe 1.0 (maximum ys)

    xMin = fromMaybe xMinData (map _.min cfg.xDomain)
    xMax = fromMaybe xMaxData (map _.max cfg.xDomain)
    yMin = fromMaybe yMinData (map _.min cfg.yDomain)
    yMax = fromMaybe yMaxData (map _.max cfg.yDomain)

    xScale = Scale.linear
      # Scale.domain [ xMin, xMax ]
      # Scale.range [ 0.0, innerW ]

    yScale = Scale.linear
      # Scale.domain [ yMin, yMax ]
      # Scale.range [ innerH, 0.0 ]

    seriesNames = distinctSeries enc.series input.dataset
    nSeries = Array.length seriesNames

    -- Precompute continuous-colour domain if colorBy is active.
    colorByInfo = enc.colorBy <#> \cb ->
      let
        vs = map cb.value rows
        dMin = fromMaybe (fromMaybe 0.0 (minimum vs)) (map _.min cb.domain)
        dMax = fromMaybe (fromMaybe 1.0 (maximum vs)) (map _.max cb.domain)
      in { cb, dMin, dMax }

    colorFor row = case colorByInfo of
      Just info ->
        let v = info.cb.value row
            t = if info.dMax == info.dMin then 0.5
                else (v - info.dMin) / (info.dMax - info.dMin)
        in info.cb.interpolator t
      Nothing ->
        if nSeries > 1
          then
            let
              seriesName = enc.series row
              idx = fromMaybe 0 (Array.findIndex (_ == seriesName) seriesNames)
            in seriesColor theme.categoricalPalette theme.markFill idx
          else theme.markFill

    mkPoint row =
      let
        key = enc.key row
        jx = case cfg.jitter of
          Nothing -> 0.0
          Just j -> j.x * jitterUnit key "x"
        jy = case cfg.jitter of
          Nothing -> 0.0
          Just j -> j.y * jitterUnit key "y"
        behaviour = onCoordinatedHighlightWithTooltip
          { identify: key
          , classify: \hovered -> if hovered == key then Primary else Dimmed
          , group: cfg.highlightGroup
          , tooltip: Just
              { content: enc.tooltip row
              , showWhen: OnHover
              , borderColor: Nothing
              }
          }
      in
        withBehaviors [ behaviour ] $
          Mark.renderMark (enc.shape row)
            { cx: applyScale xScale (enc.x row) + jx
            , cy: applyScale yScale (enc.y row) + jy
            , radius: enc.radius row
            , fill: colorFor row
            , stroke: theme.markStroke
            , strokeWidth: theme.markStrokeWidth
            , className: "point"
            }

    yAxis = continuousAxis
      { side: Left
      , scale: yScale
      , range: { min: 0.0, max: innerH }
      , tickCount: 5
      , label: cfg.labels.y
      , format: show
      } theme

    xAxis = elem Group
      [ staticStr "transform" ("translate(0," <> show innerH <> ")") ]
      [ continuousAxis
          { side: Bottom
          , scale: xScale
          , range: { min: 0.0, max: innerW }
          , tickCount: 5
          , label: cfg.labels.x
          , format: show
          } theme
      ]

    annotationsTree = renderAnnotations
      { xScale, yScale, innerWidth: innerW, innerHeight: innerH, theme }
      cfg.annotations
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "scatter-plot"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ yAxis
          , xAxis
          , annotationsTree
          , siblings (map mkPoint rows)
          ]
      ]

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame scatterPlot

--------------------------------------------------------------------------------
-- Jitter helpers
--------------------------------------------------------------------------------

-- | Deterministic displacement in [-1, 1] from a key + per-axis salt.
-- | Deterministic so jitter stays fixed across rerenders.
jitterUnit :: String -> String -> Number
jitterUnit key salt =
  let
    h = djb2 (key <> ":" <> salt)
    n = ((h `mod` 10000) + 10000) `mod` 10000
  in
    (Int.toNumber n / 5000.0) - 1.0

-- | djb2-ish hash, adequate for dithering. Not cryptographic.
djb2 :: String -> Int
djb2 s = foldl step 5381 (StringCU.toCharArray s)
  where
  step h c = h * 33 + fromEnum c

