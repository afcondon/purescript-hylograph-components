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
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as StringCU
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout)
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
-- | dotted / custom), which has no direct mark analogue.
data SwatchShape = SwatchMark MarkShape | SwatchLine LineStyle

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
  SwatchLine style ->
    let
      base =
        [ staticNum "x1" 0.0
        , staticNum "y1" 0.0
        , staticNum "x2" cfg.swatchSize
        , staticNum "y2" 0.0
        , staticStr "stroke" item.color
        , staticNum "stroke-width" cfg.strokeWidth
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
-- | `itemSpacing` — or we can add real measurement later.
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
