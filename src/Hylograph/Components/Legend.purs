-- | Legend — standalone, not a chart decorator.
-- |
-- | A Legend is a `Foldable`-free preset: it takes an explicit
-- | `Array LegendItem` rather than a dataset, because it's purely presentation.
-- | Build items directly, or use the convenience helpers `fromSeries` /
-- | `fromLineSeries` which derive `{ label, color, shape }` from a chart's
-- | `series` projection in exactly the same way the charts themselves do —
-- | so labels + colours are guaranteed to match.
-- |
-- | Layout, Theme, Frame are the same shared pieces every chart uses.
-- |
-- | Coordinated hover between legend entries and chart marks is not wired in
-- | v1 — legends render as static indices. See FUTURE-SESSIONS.md (C1).
module Hylograph.Components.Legend
  ( module LS
  , SwatchShape(..)
  , LegendOrientation(..)
  , LegendItem
  , Config
  , Input
  , config
  , legend
  , fromSeries
  , fromLineSeries
  , frame
  , estimateTextWidth
  -- * Continuous colour ramps
  , Ramp
  , RampConfig
  , RampInput
  , rampConfig
  , rampLegend
  , rampFrame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Ord (between)
import Data.String.CodeUnits as StringCU
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerWidth)
import Hylograph.Components.LineStyle (LineStyle(..), dashArray) as LS
import Hylograph.Components.LineStyle (LineStyle(..), dashArray)
import Hylograph.Components.Mark (MarkShape)
import Hylograph.Components.Mark as Mark
import Hylograph.Components.Series (distinctSeries, seriesColor)
import Hylograph.Components.Theme (Theme)
import Hylograph.HATS (Tree, elem, siblings, staticNum, staticStr)
import Hylograph.Internal.Element.Types (ElementType(..))

-- | Swatch drawn next to a label. `SwatchMark` delegates to
-- | `Hylograph.Components.Mark` — so any ScatterPlot mark shape is a valid
-- | swatch, keeping legend and chart visually consistent. `SwatchLine` is
-- | the distinct case for line-style differentiation (solid / dashed /
-- | dotted / custom), which has no direct mark analogue; its width is the
-- | config's `strokeWidth`. `SwatchStroke` is a line with a width of its own,
-- | for legends whose items differ by line weight.
data SwatchShape
  = SwatchMark MarkShape
  | SwatchLine LineStyle
  | SwatchStroke { style :: LineStyle, width :: Number }

data LegendOrientation = Horizontal | Vertical

type LegendItem =
  { label :: String
  , color :: String
  , shape :: SwatchShape
  }

-- | Layout, orientation, swatch sizing. `itemSpacing` is the gap between
-- | successive items — pixels on the cross-axis for Vertical, pixels between
-- | item-end and next-item-start for Horizontal.
type Config =
  { layout :: Layout
  , orientation :: LegendOrientation
  , itemSpacing :: Number
  , swatchSize :: Number
  , swatchLabelGap :: Number
  , strokeWidth :: Number
  }

type Input =
  { config :: Config
  , items :: Array LegendItem
  , theme :: Theme
  }

config :: Config
config =
  { layout: defaultLayout
      { width = 640.0
      , height = 32.0
      , margin = { top: 8.0, right: 8.0, bottom: 8.0, left: 8.0 }
      }
  , orientation: Horizontal
  , itemSpacing: 18.0
  , swatchSize: 14.0
  , swatchLabelGap: 8.0
  , strokeWidth: 2.0
  }

-- | Items are coloured from `theme.categoricalPalette` using the same index
-- | logic as the charts' multi-series rendering — so plugging the result
-- | into a legend adjacent to a chart yields the same colour per series.
fromSeries
  :: forall t r
   . Foldable t
  => (Record r -> String)
  -> t (Record r)
  -> Theme
  -> Array LegendItem
fromSeries = mkFromSeries (SwatchMark Mark.Square)

fromLineSeries
  :: forall t r
   . Foldable t
  => (Record r -> String)
  -> t (Record r)
  -> Theme
  -> Array LegendItem
fromLineSeries = mkFromSeries (SwatchLine Solid)

mkFromSeries
  :: forall t r
   . Foldable t
  => SwatchShape
  -> (Record r -> String)
  -> t (Record r)
  -> Theme
  -> Array LegendItem
mkFromSeries shape proj dataset theme =
  distinctSeries proj dataset # Array.mapWithIndex \i name ->
    { label: name
    , color: seriesColor theme.categoricalPalette theme.markFill i
    , shape
    }

legend :: Input -> Tree
legend input =
  let
    cfg = input.config
    theme = input.theme
    m = cfg.layout.margin

    placedItems = case cfg.orientation of
      Vertical ->
        input.items # Array.mapWithIndex \i item ->
          let y = Int.toNumber i * cfg.itemSpacing
          in elem Group
               [ staticStr "transform" ("translate(0," <> show y <> ")") ]
               [ renderItem theme cfg item ]
      Horizontal ->
        let
          widths = input.items <#> itemWidth theme cfg
          starts = horizontalStarts cfg.itemSpacing widths
        in
          Array.zipWith
            (\x item ->
               elem Group
                 [ staticStr "transform" ("translate(" <> show x <> ",0)") ]
                 [ renderItem theme cfg item ])
            starts
            input.items
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "legend"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ siblings placedItems ]
      ]

frame
  :: forall query output m
   . MonadAff m
  => H.Component query (FrameInput Input) output m
frame = mkFrame legend

--------------------------------------------------------------------------------
-- Internal helpers
--------------------------------------------------------------------------------

renderItem :: Theme -> Config -> LegendItem -> Tree
renderItem theme cfg item =
  elem Group []
    [ swatch cfg item
    , labelText theme cfg item
    ]

swatch :: Config -> LegendItem -> Tree
swatch cfg item = case item.shape of
  SwatchMark mark ->
    Mark.renderMark mark
      { cx: cfg.swatchSize / 2.0
      , cy: 0.0
      , radius: cfg.swatchSize / 2.0
      , fill: item.color
      , stroke: "none"
      , strokeWidth: 0.0
      , className: "legend-swatch"
      }
  SwatchLine style -> lineSwatch cfg item.color style cfg.strokeWidth
  SwatchStroke stroke -> lineSwatch cfg item.color stroke.style stroke.width

lineSwatch :: Config -> String -> LineStyle -> Number -> Tree
lineSwatch cfg colour style width =
  let
    base =
      [ staticNum "x1" 0.0
      , staticNum "y1" 0.0
      , staticNum "x2" cfg.swatchSize
      , staticNum "y2" 0.0
      , staticStr "stroke" colour
      , staticNum "stroke-width" width
      , staticStr "stroke-linecap" "round"
      ]
    dash = case dashArray style of
      Nothing -> []
      Just s -> [ staticStr "stroke-dasharray" s ]
  in
    elem Line (base <> dash) []

labelText :: Theme -> Config -> LegendItem -> Tree
labelText theme cfg item =
  elem Text
    [ staticNum "x" (cfg.swatchSize + cfg.swatchLabelGap)
    , staticNum "y" (theme.axisFontSize * 0.35)
    , staticStr "text-anchor" "start"
    , staticNum "font-size" theme.axisFontSize
    , staticStr "fill" theme.axisTextColor
    , staticStr "font-family" theme.fontFamily
    , staticStr "textContent" item.label
    ] []

itemWidth :: Theme -> Config -> LegendItem -> Number
itemWidth theme cfg item =
  cfg.swatchSize + cfg.swatchLabelGap + estimateTextWidth theme.axisFontSize item.label

-- | Crude pre-layout text width. SVG measurement requires DOM which we
-- | don't have at render time; this fudge ("avg char ≈ 0.55 × fontSize")
-- | is good enough for short labels and misses on long / proportional-unfair
-- | strings. When horizontal legends start clipping, the caller can widen
-- | `itemSpacing` — or we can add real measurement later. Exported so that
-- | callers can size what sits beside a label (a box behind it, a neighbour
-- | it must not overlap) by the same estimate the legend uses.
estimateTextWidth :: Number -> String -> Number
estimateTextWidth fontSize s =
  fontSize * 0.55 * Int.toNumber (StringCU.length s)

-- | Cumulative start offsets for horizontally-placed items: [0, w0+gap,
-- | w0+w1+2gap, ...].
horizontalStarts :: Number -> Array Number -> Array Number
horizontalStarts gap widths =
  let
    step acc w = acc + w + gap
    scanned = Array.scanl step 0.0 widths
  in
    Array.cons 0.0 (Array.dropEnd 1 scanned)

--------------------------------------------------------------------------------
-- Continuous colour ramps
--------------------------------------------------------------------------------

-- | A continuous colour scale to show: its domain (`low` to `high`), the
-- | colour at each value, and the values to mark with a labelled tick.
-- | `colour` is any function, so a ramp can show `Hylograph.Scale`'s
-- | sequential interpolators, a piecewise scale, or a hand-written one.
-- |
-- | The ramp is an SVG gradient, which the document finds by id:
-- | `gradientId` must be unique in the page (two ramps need two ids).
type Ramp =
  { gradientId :: String
  , low :: Number
  , high :: Number
  , colour :: Number -> String
  , ticks :: Array Number
  , format :: Number -> String
  }

-- | `samples` is how many evenly spaced gradient stops the colour is
-- | sampled at (at least two: the ends); every tick inside the domain adds a
-- | stop of its own, so a ramp whose ticks sit on a piecewise scale's stops
-- | has its corners exactly there. The bar runs across the layout's inner
-- | width, `barHeight` tall, with ticks `tickLength` long below it and their
-- | labels `labelGap` below those.
type RampConfig =
  { layout :: Layout
  , barHeight :: Number
  , tickLength :: Number
  , labelGap :: Number
  , samples :: Int
  }

type RampInput =
  { config :: RampConfig
  , ramp :: Ramp
  , theme :: Theme
  }

rampConfig :: RampConfig
rampConfig =
  { layout: defaultLayout
      { width = 300.0
      , height = 44.0
      , margin = { top: 4.0, right: 16.0, bottom: 4.0, left: 16.0 }
      }
  , barHeight: 10.0
  , tickLength: 5.0
  , labelGap: 12.0
  , samples: 32
  }

rampLegend :: RampInput -> Tree
rampLegend input =
  let
    cfg = input.config
    theme = input.theme
    ramp = input.ramp
    m = cfg.layout.margin
    barWidth = innerWidth cfg.layout
    span = ramp.high - ramp.low
    -- Where a value sits along the ramp, from 0 to 1.
    fraction value = if span == 0.0 then 0.0 else (value - ramp.low) / span
    inDomain = between (min ramp.low ramp.high) (max ramp.low ramp.high)
    ticks = Array.filter inDomain ramp.ticks
    sampleCount = max 2 cfg.samples
    samples = Array.range 0 (sampleCount - 1) <#> \i ->
      ramp.low + span * Int.toNumber i / Int.toNumber (sampleCount - 1)
    stopValues = Array.nubBy (comparing fraction) (Array.sortWith fraction (samples <> ticks))
    gradientStop value =
      elem Stop
        [ staticNum "offset" (fraction value)
        , staticStr "stop-color" (ramp.colour value)
        ]
        []
    tick value =
      let x = barWidth * fraction value
      in
        elem Group []
          [ elem Line
              [ staticNum "x1" x
              , staticNum "y1" cfg.barHeight
              , staticNum "x2" x
              , staticNum "y2" (cfg.barHeight + cfg.tickLength)
              , staticStr "stroke" theme.axisColor
              , staticNum "stroke-width" 1.0
              ]
              []
          , elem Text
              [ staticNum "x" x
              , staticNum "y" (cfg.barHeight + cfg.tickLength + cfg.labelGap)
              , staticStr "text-anchor" "middle"
              , staticNum "font-size" theme.axisFontSize
              , staticStr "fill" theme.axisTextColor
              , staticStr "font-family" theme.fontFamily
              , staticStr "textContent" (ramp.format value)
              ]
              []
          ]
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "legend legend-ramp"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Defs []
          [ elem LinearGradient
              [ staticStr "id" ramp.gradientId
              , staticStr "x1" "0"
              , staticStr "x2" "1"
              , staticStr "y1" "0"
              , staticStr "y2" "0"
              ]
              (map gradientStop stopValues)
          ]
      , elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          ( [ elem Rect
                [ staticNum "x" 0.0
                , staticNum "y" 0.0
                , staticNum "width" barWidth
                , staticNum "height" cfg.barHeight
                , staticStr "fill" ("url(#" <> ramp.gradientId <> ")")
                ]
                []
            ]
              <> map tick ticks
          )
      ]

rampFrame
  :: forall query output m
   . MonadAff m
  => H.Component query (FrameInput RampInput) output m
rampFrame = mkFrame rampLegend

