-- | Bar chart component.
-- |
-- | Surface style: one preset per Excel-class chart type. Users get a named
-- | component (`BarChart`) with a typed Config record they can edit
-- | field-by-field in Atelier or pass as a literal in code. Underneath the
-- | preset we reach for the grammar-of-graphics primitives HATS already
-- | provides.
-- |
-- | Data is `Foldable t => t (Record r)` — Arrays, Lists, Sets, Maps (by
-- | value), all accepted. Encoding projections pull category + value + key +
-- | tooltip text out of each row; the defaults use `category :: String` and
-- | `value :: Number`, override when your row shape differs.
-- |
-- | Coordinated hover is built in: each bar registers with HATS'
-- | `onCoordinatedHighlightWithTooltip` under a shared `group`. Two bar
-- | charts sharing a group on the same page will highlight together for
-- | matching keys.
module Hylograph.Components.BarChart
  ( Orientation(..)
  , StackMode(..)
  , Encoding
  , AxisLabels
  , Config
  , Input
  , config
  , barChart
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, maximum)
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
import Hylograph.Scale (applyScale)
import Hylograph.Scale (domain, linear, range) as Scale
import Hylograph.Components.Axis (AxisSide(..), categoricalAxis, continuousAxis)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (distinctSeries, seriesColor)
import Hylograph.Components.Theme (Theme)

-- | Bar orientation. Vertical = categories along X, values up Y (default).
data Orientation = Vertical | Horizontal

-- | How multiple rows sharing a category are arranged when there is more
-- | than one series.
-- |
-- | - `Grouped`: bars side-by-side within each category's band.
-- | - `Stacked`: bars stacked on the value axis; axis shows raw totals.
-- | - `Normalized100`: bars stacked and each category normalized to 100%;
-- |   value axis shows percentages. Assumes one row per (category, series).
-- |
-- | Single-series charts render identically under any mode.
data StackMode = Grouped | Stacked | Normalized100

-- | Projections pulling each channel out of a row. `series :: \_ -> ""` in
-- | the default smart-constructor makes single-series usage a degenerate
-- | special case of the multi-series code path.
type Encoding r =
  { category :: Record r -> String
  , value :: Record r -> Number
  , series :: Record r -> String
  , key :: Record r -> String
  , tooltip :: Record r -> String
  }

type AxisLabels = { x :: Maybe String, y :: Maybe String }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , orientation :: Orientation
  , stacking :: StackMode
  , labels :: AxisLabels
  , highlightGroup :: Maybe String
  , barPadding :: Number
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor for a Config with reasonable defaults.
-- |
-- | Pass the two projections that can't be inferred (category, value). `key`
-- | defaults to `category`; `tooltip` defaults to `"<category>: <value>"`.
-- | Everything layout/style-wise has a starter value you can mutate.
config
  :: forall r
   . { category :: Record r -> String
     , value :: Record r -> Number
     }
  -> Config r
config enc =
  { layout: defaultLayout
  , encoding:
      { category: enc.category
      , value: enc.value
      , series: \_ -> ""
      , key: enc.category
      , tooltip: \row -> enc.category row <> ": " <> show (enc.value row)
      }
  , orientation: Vertical
  , stacking: Grouped
  , labels: { x: Nothing, y: Nothing }
  , highlightGroup: Nothing
  , barPadding: 0.15
  }

-- | Build a HATS `Tree` for this bar chart. Pure; rendering is the caller's
-- | concern (see `Hylograph.Components.BarChart.Frame` for a Halogen wrapper
-- | that calls `rerender`).
barChart
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
barChart input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout

    rows :: Array (Record r)
    rows = Array.fromFoldable input.dataset

    categories = distinctSeries enc.category input.dataset
    seriesNames = distinctSeries enc.series input.dataset
    nCategories = Array.length categories
    nSeries = Array.length seriesNames

    -- Sum values for a specific (category, series) pair; robust to rows
    -- that might duplicate a pair (combined by addition).
    valueAt cat ser = Array.foldl step 0.0 rows
      where
      step acc r =
        if enc.category r == cat && enc.series r == ser
          then acc + enc.value r
          else acc

    categorySumOf cat = Array.foldl (\a s -> a + valueAt cat s) 0.0 seriesNames

    -- Rescale raw values when Normalized100 is selected; pass-through
    -- otherwise. Applied to both row values and cumulative priors.
    normalized cat raw = case cfg.stacking of
      Normalized100 ->
        let s = categorySumOf cat
        in if s == 0.0 then 0.0 else raw / s * 100.0
      _ -> raw

    -- Cumulative sum of values for all series *before* serIdx in this
    -- category, already normalized for the current stacking mode.
    cumulativePrior catIdx serIdx =
      let cat = fromMaybe "" (Array.index categories catIdx)
          priorSers = Array.take serIdx seriesNames
          rawSum = Array.foldl (\acc s -> acc + valueAt cat s) 0.0 priorSers
      in normalized cat rawSum

    maxVal = case cfg.stacking of
      Grouped -> fromMaybe 1.0 (maximum (map enc.value rows))
      Stacked -> fromMaybe 1.0 (maximum (map categorySumOf categories))
      Normalized100 -> 100.0

    -- "cross" = category-axis direction; "along" = value-axis direction.
    -- Vertical: cross = x (innerW), along = y (innerH, inverted pixel).
    -- Horizontal: cross = y (innerH), along = x (innerW).
    innerCross = case cfg.orientation of
      Vertical -> innerW
      Horizontal -> innerH
    innerAlong = case cfg.orientation of
      Vertical -> innerH
      Horizontal -> innerW

    bandCross = if nCategories == 0 then 0.0 else innerCross / Int.toNumber nCategories
    padPx = bandCross * cfg.barPadding / 2.0

    alongScale = Scale.linear
      # Scale.domain [ 0.0, maxVal ]
      # Scale.range (case cfg.orientation of
          Vertical -> [ innerAlong, 0.0 ]  -- inverted: 0 at bottom
          Horizontal -> [ 0.0, innerAlong ]) -- forward: 0 at left

    colorForSeries serIdx =
      if nSeries > 1
        then seriesColor theme.categoricalPalette theme.markFill serIdx
        else theme.markFill

    mkBar row =
      let
        cat = enc.category row
        ser = enc.series row
        v = normalized cat (enc.value row)
        catIdx = fromMaybe 0 (Array.findIndex (_ == cat) categories)
        serIdx = fromMaybe 0 (Array.findIndex (_ == ser) seriesNames)
        prior = cumulativePrior catIdx serIdx

        grouped = case cfg.stacking of
          Grouped -> true
          _ -> false

        -- In cross-axis space, where does this bar sit?
        crossOffset =
          if grouped
            then
              let slot = if nSeries == 0 then bandCross else bandCross / Int.toNumber nSeries
              in Int.toNumber catIdx * bandCross + Int.toNumber serIdx * slot + padPx
            else
              Int.toNumber catIdx * bandCross + padPx

        crossSize =
          if grouped
            then
              let slot = if nSeries == 0 then bandCross else bandCross / Int.toNumber nSeries
              in slot - 2.0 * padPx
            else
              bandCross - 2.0 * padPx

        -- In along-axis space, where does this bar start and end?
        alongStart =
          if grouped
            then applyScale alongScale 0.0
            else applyScale alongScale prior
        alongEnd =
          if grouped
            then applyScale alongScale v
            else applyScale alongScale (prior + v)

        -- Map (crossOffset, crossSize, alongStart, alongEnd) to (x, y, w, h)
        -- depending on orientation.
        rect = case cfg.orientation of
          Vertical ->
            { x: crossOffset
            , y: alongEnd         -- smaller pixel y = larger value (scale inverted)
            , width: crossSize
            , height: alongStart - alongEnd
            }
          Horizontal ->
            { x: alongStart
            , y: crossOffset
            , width: alongEnd - alongStart
            , height: crossSize
            }

        key = enc.key row
        color = colorForSeries serIdx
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
            [ thunkedNum "x" rect.x
            , thunkedNum "y" rect.y
            , thunkedNum "width" rect.width
            , thunkedNum "height" rect.height
            , staticStr "fill" color
            , staticStr "stroke" theme.markStroke
            , staticNum "stroke-width" theme.markStrokeWidth
            , staticStr "class" "bar"
            ] []

    -- Axes swap by orientation. `cfg.labels.x` / `.y` stay tied to screen
    -- position (bottom / left), not to role, which is what users expect.
    yAxis = case cfg.orientation of
      Vertical -> continuousAxis
        { side: Left
        , scale: alongScale
        , range: { min: 0.0, max: innerH }
        , tickCount: 5
        , label: cfg.labels.y
        , format: show
        } theme
      Horizontal -> categoricalAxis
        { side: Left
        , labels: categories
        , bandWidth: bandCross
        , label: cfg.labels.y
        } theme

    xAxis = elem Group
      [ staticStr "transform" ("translate(0," <> show innerH <> ")") ]
      [ case cfg.orientation of
          Vertical -> categoricalAxis
            { side: Bottom
            , labels: categories
            , bandWidth: bandCross
            , label: cfg.labels.x
            } theme
          Horizontal -> continuousAxis
            { side: Bottom
            , scale: alongScale
            , range: { min: 0.0, max: innerW }
            , tickCount: 5
            , label: cfg.labels.x
            , format: show
            } theme
      ]
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "bar-chart"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ yAxis
          , xAxis
          , siblings (map mkBar rows)
          ]
      ]

-- | Halogen component wrapping `barChart`. Use with any Foldable container;
-- | the container type is carried through the `FrameInput` alias.
frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame barChart

