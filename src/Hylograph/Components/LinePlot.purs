-- | Line plot component.
-- |
-- | Single series: the input rows are visited in iteration order, connected
-- | by a straight-segment Path. For multi-series, compose multiple LinePlot
-- | instances in the same container (different Frames) or wait for a
-- | dedicated `MultiLine` preset.
-- |
-- | Rows aren't sorted internally — the user's dataset order *is* the line's
-- | order. Sort before passing in if that matters.
-- |
-- | Encoding: `x`, `y` (Number), `key`, `tooltip` (String). `showPoints` in
-- | the Config decides whether dots are drawn on top of the line;
-- | coordinated hover is attached to the points, not the line itself.
module Hylograph.Components.LinePlot
  ( Encoding
  , AxisLabels
  , AreaFill
  , Config
  , Input
  , config
  , linePlot
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, maximum, minimum)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Hylograph.HATS
  ( Tree
  , HighlightClass(..)
  , TooltipTrigger(..)
  , elem
  , empty
  , onCoordinatedHighlightWithTooltip
  , siblings
  , staticNum
  , staticStr
  , thunkedNum
  , withBehaviors
  )
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Scale (applyScale)
import Hylograph.Scale (domain, linear, range) as Scale
import Hylograph.Components.Annotation (Annotation, renderAnnotations)
import Hylograph.Components.Axis (AxisSide(..), continuousAxis)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (groupBySeries, seriesColor)
import Hylograph.Components.Theme (Theme)

type Encoding r =
  { x :: Record r -> Number
  , y :: Record r -> Number
  , series :: Record r -> String
  , key :: Record r -> String
  , tooltip :: Record r -> String
  }

type AxisLabels = { x :: Maybe String, y :: Maybe String }

-- | Fill a closed region under each line down to `baseline` (in data
-- | space). `Nothing` on `Config.areaFill` = a plain line chart. `Just _` =
-- | an area chart. The fill colour is always the line's own colour (the
-- | series colour, or `theme.markFill` for single-series) — `opacity`
-- | controls intensity. There is no separate AreaChart module by design.
type AreaFill =
  { opacity :: Number
  , baseline :: Number
  }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , labels :: AxisLabels
  , highlightGroup :: Maybe String
  , xDomain :: Maybe { min :: Number, max :: Number }
  , yDomain :: Maybe { min :: Number, max :: Number }
  , showPoints :: Boolean
  , pointRadius :: Number
  , lineWidth :: Number
  , areaFill :: Maybe AreaFill
  , annotations :: Array Annotation
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with defaults. `key` defaults to stringified `x`;
-- | `tooltip` defaults to `"(x, y)"`. Points are shown (radius 3) on top of
-- | the line by default.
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
      , key: \row -> show (enc.x row)
      , tooltip: \row -> "(" <> show (enc.x row) <> ", " <> show (enc.y row) <> ")"
      }
  , labels: { x: Nothing, y: Nothing }
  , highlightGroup: Nothing
  , xDomain: Nothing
  , yDomain: Nothing
  , showPoints: true
  , pointRadius: 3.0
  , lineWidth: 1.5
  , areaFill: Nothing
  , annotations: []
  }

linePlot
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
linePlot input =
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

    pointPx row =
      { x: applyScale xScale (enc.x row)
      , y: applyScale yScale (enc.y row)
      }

    seriesGroups = groupBySeries enc.series input.dataset
    nSeries = Array.length seriesGroups

    colorForGroup i =
      if nSeries > 1
        then seriesColor theme.categoricalPalette theme.markFill i
        else theme.markFill

    mkPoint color row =
      let
        key = enc.key row
        pt = pointPx row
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
          elem Circle
            [ thunkedNum "cx" pt.x
            , thunkedNum "cy" pt.y
            , staticNum "r" cfg.pointRadius
            , staticStr "fill" color
            , staticStr "stroke" theme.background
            , staticNum "stroke-width" 1.5
            , staticStr "class" "point"
            ] []

    mkSeriesShapes i group =
      let
        color = colorForGroup i
        pts = map pointPx group.rows

        linePart =
          Array.foldl (\acc p -> acc <> " L " <> show p.x <> " " <> show p.y) "" pts

        pathD = case Array.uncons pts of
          Nothing -> ""
          Just { head } ->
            "M " <> show head.x <> " " <> show head.y
              <> Array.foldl (\acc p -> acc <> " L " <> show p.x <> " " <> show p.y) "" (fromMaybe [] (Array.tail pts))

        linePath = elem Path
          [ staticStr "d" pathD
          , staticStr "fill" "none"
          , staticStr "stroke" color
          , staticNum "stroke-width" cfg.lineWidth
          , staticStr "class" "line"
          ] []

        areaShape = case cfg.areaFill, Array.uncons pts, Array.last pts of
          Just fill, Just { head }, Just lastPt ->
            let
              basePx = applyScale yScale fill.baseline
              fullD = "M " <> show head.x <> " " <> show basePx
                <> linePart
                <> " L " <> show lastPt.x <> " " <> show basePx
                <> " Z"
            in
              elem Path
                [ staticStr "d" fullD
                , staticStr "fill" color
                , staticNum "fill-opacity" fill.opacity
                , staticStr "stroke" "none"
                , staticStr "class" "area"
                ] []
          _, _, _ -> empty

        pointsShape =
          if cfg.showPoints
            then siblings (map (mkPoint color) group.rows)
            else empty
      in
        elem Group
          [ staticStr "class" ("series " <> group.name) ]
          [ areaShape, linePath, pointsShape ]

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
      , staticStr "class" "line-plot"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ yAxis
          , xAxis
          , annotationsTree
          , siblings (Array.mapWithIndex mkSeriesShapes seriesGroups)
          ]
      ]

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame linePlot

