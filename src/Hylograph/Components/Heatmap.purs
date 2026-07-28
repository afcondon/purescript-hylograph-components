-- | Heatmap component.
-- |
-- | A grid of rectangular cells laid out on two categorical axes (x, y),
-- | each cell coloured by a continuous `value` via a `Number -> String`
-- | interpolator (defaulting to `interpolateViridis`). Canonical use case:
-- | day-of-week × hour-of-day activity grids, confusion matrices, calendar
-- | heatmaps.
-- |
-- | Unlike the cartesian charts in this library, cell colour does not come
-- | from `series` — it comes from `value` run through `interpolator`.
-- | `series` still lives on the Encoding (defaulting to `\_ -> ""`) so two
-- | heatmaps on the same page can share a `highlightGroup` and coordinate
-- | hover across matching cells.
-- |
-- | Value domain is auto-inferred from the dataset; override via
-- | `valueDomain` when you want a fixed scale (e.g. comparing two heatmaps
-- | side by side).
module Hylograph.Components.Heatmap
  ( Encoding
  , AxisLabels
  , Config
  , Input
  , config
  , heatmap
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, maximum, minimum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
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
  , thunkedNum
  , withBehaviors
  )
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Components.Axis (AxisSide(..), categoricalAxis)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (distinctSeries)
import Hylograph.Components.Theme (Theme)
import Hylograph.Scale.Sequential (interpolateViridis)

type Encoding r =
  { x :: Record r -> String
  , y :: Record r -> String
  , value :: Record r -> Number
  , series :: Record r -> String
  , key :: Record r -> String
  , tooltip :: Record r -> String
  }

type AxisLabels = { x :: Maybe String, y :: Maybe String }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , labels :: AxisLabels
  , highlightGroup :: Maybe String
  , interpolator :: Number -> String
  , valueDomain :: Maybe { min :: Number, max :: Number }
  , cellPadding :: Number
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with reasonable defaults.
-- |
-- | Caller provides the three essential projections (x, y, value). `key`
-- | defaults to `x + "·" + y`, `tooltip` to `"<x>·<y>: <value>"`, `series`
-- | to the empty string. Interpolator defaults to viridis; `valueDomain` is
-- | auto-derived from the dataset when left as `Nothing`.
config
  :: forall r
   . { x :: Record r -> String
     , y :: Record r -> String
     , value :: Record r -> Number
     }
  -> Config r
config enc =
  { layout: defaultLayout
  , encoding:
      { x: enc.x
      , y: enc.y
      , value: enc.value
      , series: \_ -> ""
      , key: \row -> enc.x row <> "·" <> enc.y row
      , tooltip: \row -> enc.x row <> "·" <> enc.y row <> ": " <> show (enc.value row)
      }
  , labels: { x: Nothing, y: Nothing }
  , highlightGroup: Nothing
  , interpolator: interpolateViridis
  , valueDomain: Nothing
  , cellPadding: 1.5
  }

-- | Build a HATS `Tree` for this heatmap.
heatmap
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
heatmap input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout

    rows :: Array (Record r)
    rows = Array.fromFoldable input.dataset

    xCategories = distinctSeries enc.x input.dataset
    yCategories = distinctSeries enc.y input.dataset
    nX = Array.length xCategories
    nY = Array.length yCategories

    cellW = if nX == 0 then 0.0 else innerW / Int.toNumber nX
    cellH = if nY == 0 then 0.0 else innerH / Int.toNumber nY
    pad = cfg.cellPadding

    -- Pre-compute colour domain from dataset / override.
    vs = map enc.value rows
    dMinData = fromMaybe 0.0 (minimum vs)
    dMaxData = fromMaybe 1.0 (maximum vs)
    dMin = fromMaybe dMinData (map _.min cfg.valueDomain)
    dMax = fromMaybe dMaxData (map _.max cfg.valueDomain)

    normalize v =
      if dMax == dMin
        then 0.5
        else
          let t = (v - dMin) / (dMax - dMin)
          in if t < 0.0 then 0.0
             else if t > 1.0 then 1.0
             else t

    colorFor row = cfg.interpolator (normalize (enc.value row))

    mkCell row =
      let
        xLabel = enc.x row
        yLabel = enc.y row
        xIdx = fromMaybe 0 (Array.findIndex (_ == xLabel) xCategories)
        yIdx = fromMaybe 0 (Array.findIndex (_ == yLabel) yCategories)
        cellX = Int.toNumber xIdx * cellW + pad
        cellY = Int.toNumber yIdx * cellH + pad
        cellWi = cellW - 2.0 * pad
        cellHi = cellH - 2.0 * pad
        key = enc.key row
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
          elem Rect
            [ thunkedNum "x" cellX
            , thunkedNum "y" cellY
            , thunkedNum "width" cellWi
            , thunkedNum "height" cellHi
            , staticStr "fill" (colorFor row)
            , staticStr "stroke" theme.markStroke
            , staticNum "stroke-width" theme.markStrokeWidth
            , staticStr "class" "cell"
            ] []

    yAxis = categoricalAxis
      { side: Left
      , labels: yCategories
      , bandWidth: cellH
      , label: cfg.labels.y
      } theme

    xAxis = elem Group
      [ staticStr "transform" ("translate(0," <> show innerH <> ")") ]
      [ categoricalAxis
          { side: Bottom
          , labels: xCategories
          , bandWidth: cellW
          , label: cfg.labels.x
          } theme
      ]
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "heatmap"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ yAxis
          , xAxis
          , siblings (map mkCell rows)
          ]
      ]

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame heatmap
