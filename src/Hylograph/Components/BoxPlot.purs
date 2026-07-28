-- | Box plot component.
-- |
-- | Shows the distribution of `value` within each `category`: a box spanning
-- | q1 to q3 with a median line; whiskers extending to the farthest
-- | non-outlier value within `whiskerIQRMultiplier × IQR` of the quartiles;
-- | outliers rendered as separate dots.
-- |
-- | Multi-series is analogous to `BarChart` with `Grouped` stacking — each
-- | (category, series) pair gets its own sub-box within the category's
-- | allocated band, coloured from `theme.categoricalPalette`.
-- |
-- | Quartiles are computed via linear interpolation (the usual "type 7"
-- | percentile) on the sorted values within each (category, series) group.
-- |
-- | Key / tooltip channels: unlike per-row marks, a box aggregates many rows.
-- | The Encoding still carries `key` and `tooltip` for API consistency with
-- | the rest of the library, but the box itself uses a synthesized key of
-- | the form `<category>·<series>` and a synthesized tooltip built from the
-- | computed statistics (n, q1, median, q3, whiskers, outlier count). The
-- | per-row `key`/`tooltip` projections are currently unused; they are held
-- | in reserve for future outlier-level interaction.
module Hylograph.Components.BoxPlot
  ( Orientation(..)
  , Encoding
  , AxisLabels
  , Config
  , Input
  , config
  , boxPlot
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
import Hylograph.Components.Axis (AxisSide(..), categoricalAxis, continuousAxis)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (distinctSeries, seriesColor)
import Hylograph.Components.Theme (Theme)

-- | Box orientation. Vertical = categories along X, values up Y (default).
-- | Only `Vertical` is honoured in v1; `Horizontal` is declared so downstream
-- | Config-editing tools (Atelier) can offer it as a toggle, but the render
-- | path currently ignores it.
data Orientation = Vertical | Horizontal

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
  , labels :: AxisLabels
  , highlightGroup :: Maybe String
  , whiskerIQRMultiplier :: Number
  , boxFraction :: Number
  , outlierRadius :: Number
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with reasonable defaults.
-- |
-- | Caller provides the two essential projections (category, value). `series`
-- | defaults to `\_ -> ""`; `key` defaults to `category`; `tooltip` defaults
-- | to `"<category>: <value>"`. Note these per-row projections are unused
-- | for the box itself (see module-level note); they are defaulted for API
-- | consistency.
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
  , labels: { x: Nothing, y: Nothing }
  , highlightGroup: Nothing
  , whiskerIQRMultiplier: 1.5
  , boxFraction: 0.6
  , outlierRadius: 3.0
  }

-- | Summary statistics for one (category, series) group.
type BoxStats =
  { q1 :: Number
  , median :: Number
  , q3 :: Number
  , whiskerLow :: Number
  , whiskerHigh :: Number
  , outliers :: Array Number
  , n :: Int
  }

-- | Type-7 percentile (linear interpolation) on a pre-sorted array.
-- | `p` is in [0, 1]. Degenerate cases (empty / singleton) fall back to 0.0
-- | / the sole value.
percentile :: Number -> Array Number -> Number
percentile p sorted =
  let
    n = Array.length sorted
  in
    if n == 0 then 0.0
    else if n == 1 then fromMaybe 0.0 (Array.head sorted)
    else
      let
        -- h is the rank in [0, n-1]
        h = p * Int.toNumber (n - 1)
        lo = Int.floor h
        hi = Int.ceil h
        frac = h - Int.toNumber lo
        vLo = fromMaybe 0.0 (Array.index sorted lo)
        vHi = fromMaybe vLo (Array.index sorted hi)
      in
        vLo + frac * (vHi - vLo)

-- | Compute box statistics for an unsorted array of values, given the
-- | whisker IQR multiplier.
computeStats :: Number -> Array Number -> BoxStats
computeStats whiskerMult values =
  let
    sorted = Array.sort values
    n = Array.length sorted
    q1 = percentile 0.25 sorted
    median = percentile 0.5 sorted
    q3 = percentile 0.75 sorted
    iqr = q3 - q1
    lowerFence = q1 - whiskerMult * iqr
    upperFence = q3 + whiskerMult * iqr
    -- whiskerLow = smallest value >= lowerFence; whiskerHigh = largest value <= upperFence.
    -- If no non-outlier points exist (pathological), fall back to q1 / q3.
    nonOutlierLow = Array.filter (\v -> v >= lowerFence) sorted
    nonOutlierHigh = Array.filter (\v -> v <= upperFence) sorted
    whiskerLow = fromMaybe q1 (minimum nonOutlierLow)
    whiskerHigh = fromMaybe q3 (maximum nonOutlierHigh)
    outliers = Array.filter (\v -> v < lowerFence || v > upperFence) sorted
  in
    { q1, median, q3, whiskerLow, whiskerHigh, outliers, n }

-- | Build a HATS `Tree` for this box plot. Pure; rendering is the caller's
-- | concern (see `frame`).
boxPlot
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
boxPlot input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    _ = cfg.orientation -- v1: only Vertical is honoured; stub the field so callers can set it without a warning
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout

    rows :: Array (Record r)
    rows = Array.fromFoldable input.dataset

    categories = distinctSeries enc.category input.dataset
    seriesNames = distinctSeries enc.series input.dataset
    nCategories = Array.length categories
    nSeries = Array.length seriesNames

    -- Values for a specific (category, series) pair.
    valuesAt cat ser =
      Array.mapMaybe
        (\r -> if enc.category r == cat && enc.series r == ser
                 then Just (enc.value r)
                 else Nothing)
        rows

    -- One set of stats per (catIdx, serIdx) — lazy/structural; recomputed
    -- inside `mkGroup` below. Also used to derive the value-axis domain.
    allStats :: Array { catIdx :: Int, serIdx :: Int, cat :: String, ser :: String, stats :: BoxStats }
    allStats = do
      catIdx <- Array.range 0 (nCategories - 1)
      serIdx <- Array.range 0 (nSeries - 1)
      let cat = fromMaybe "" (Array.index categories catIdx)
          ser = fromMaybe "" (Array.index seriesNames serIdx)
          vals = valuesAt cat ser
      if Array.null vals then []
      else [ { catIdx, serIdx, cat, ser, stats: computeStats cfg.whiskerIQRMultiplier vals } ]

    -- Value-axis domain: min of min(whiskerLow, min outlier), max of
    -- max(whiskerHigh, max outlier). Fall back to 0..1 for an empty dataset.
    allValues = map enc.value rows
    dataMin = fromMaybe 0.0 (minimum allValues)
    dataMax = fromMaybe 1.0 (maximum allValues)
    -- Pad the axis a touch beyond extremes so outlier dots aren't clipped.
    pad = if dataMax == dataMin then 1.0 else (dataMax - dataMin) * 0.05
    yMin = dataMin - pad
    yMax = dataMax + pad

    bandW = if nCategories == 0 then 0.0 else innerW / Int.toNumber nCategories
    slotW = if nSeries == 0 then bandW else bandW / Int.toNumber nSeries

    yScale = Scale.linear
      # Scale.domain [ yMin, yMax ]
      # Scale.range [ innerH, 0.0 ] -- inverted: 0 at bottom

    colorForSeries serIdx =
      if nSeries > 1
        then seriesColor theme.categoricalPalette theme.markFill serIdx
        else theme.markFill

    fmt :: Number -> String
    fmt n = show n

    mkGroup entry =
      let
        cat = entry.cat
        ser = entry.ser
        catIdx = entry.catIdx
        serIdx = entry.serIdx
        stats = entry.stats

        slotCenterX =
          Int.toNumber catIdx * bandW + Int.toNumber serIdx * slotW + slotW / 2.0
        boxW = slotW * cfg.boxFraction
        halfBox = boxW / 2.0
        capW = boxW * 0.5  -- whisker cap is half the box width, centered on the line
        halfCap = capW / 2.0

        yQ1 = applyScale yScale stats.q1
        yQ3 = applyScale yScale stats.q3
        yMedian = applyScale yScale stats.median
        yWhiskerLow = applyScale yScale stats.whiskerLow
        yWhiskerHigh = applyScale yScale stats.whiskerHigh

        color = colorForSeries serIdx

        -- Synthesized key + tooltip: the box aggregates rows, so neither
        -- enc.key nor enc.tooltip makes sense per-row. See module note.
        boxKey =
          if ser == ""
            then cat
            else cat <> "·" <> ser
        tooltipText =
          (if ser == "" then cat else cat <> " · " <> ser)
            <> " · n=" <> show stats.n
            <> " · q1=" <> fmt stats.q1
            <> " · med=" <> fmt stats.median
            <> " · q3=" <> fmt stats.q3
            <> " · whiskers[" <> fmt stats.whiskerLow <> ", " <> fmt stats.whiskerHigh <> "]"
            <> (if Array.length stats.outliers == 0
                  then ""
                  else " · " <> show (Array.length stats.outliers) <> " outliers")

        behaviour = onCoordinatedHighlightWithTooltip
          { identify: boxKey
          , classify: \hovered -> if hovered == boxKey then Primary else Dimmed
          , group: cfg.highlightGroup
          , tooltip: Just
              { content: tooltipText
              , showWhen: OnHover
              , borderColor: Nothing
              }
          }

        -- The interactive rect: q3 at the top (smaller pixel y), height = q1-q3 in pixel space.
        boxRect = elem Rect
          [ thunkedNum "x" (slotCenterX - halfBox)
          , thunkedNum "y" yQ3
          , thunkedNum "width" boxW
          , thunkedNum "height" (yQ1 - yQ3)
          , staticStr "fill" color
          , staticStr "stroke" theme.strokeStrong
          , staticNum "stroke-width" 1.0
          , staticStr "class" "box"
          ] []

        medianLine = elem Line
          [ thunkedNum "x1" (slotCenterX - halfBox)
          , thunkedNum "y1" yMedian
          , thunkedNum "x2" (slotCenterX + halfBox)
          , thunkedNum "y2" yMedian
          , staticStr "stroke" theme.background
          , staticNum "stroke-width" 1.5
          , staticStr "class" "box-median"
          ] []

        whiskerUpper = elem Line
          [ thunkedNum "x1" slotCenterX
          , thunkedNum "y1" yQ3
          , thunkedNum "x2" slotCenterX
          , thunkedNum "y2" yWhiskerHigh
          , staticStr "stroke" theme.strokeStrong
          , staticNum "stroke-width" 1.0
          , staticStr "class" "box-whisker"
          ] []

        whiskerLower = elem Line
          [ thunkedNum "x1" slotCenterX
          , thunkedNum "y1" yQ1
          , thunkedNum "x2" slotCenterX
          , thunkedNum "y2" yWhiskerLow
          , staticStr "stroke" theme.strokeStrong
          , staticNum "stroke-width" 1.0
          , staticStr "class" "box-whisker"
          ] []

        capUpper = elem Line
          [ thunkedNum "x1" (slotCenterX - halfCap)
          , thunkedNum "y1" yWhiskerHigh
          , thunkedNum "x2" (slotCenterX + halfCap)
          , thunkedNum "y2" yWhiskerHigh
          , staticStr "stroke" theme.strokeStrong
          , staticNum "stroke-width" 1.0
          , staticStr "class" "box-whisker-cap"
          ] []

        capLower = elem Line
          [ thunkedNum "x1" (slotCenterX - halfCap)
          , thunkedNum "y1" yWhiskerLow
          , thunkedNum "x2" (slotCenterX + halfCap)
          , thunkedNum "y2" yWhiskerLow
          , staticStr "stroke" theme.strokeStrong
          , staticNum "stroke-width" 1.0
          , staticStr "class" "box-whisker-cap"
          ] []

        outlierMarks = stats.outliers <#> \v ->
          elem Circle
            [ thunkedNum "cx" slotCenterX
            , thunkedNum "cy" (applyScale yScale v)
            , thunkedNum "r" cfg.outlierRadius
            , staticStr "fill" color
            , staticStr "stroke" theme.strokeStrong
            , staticNum "stroke-width" 0.5
            , staticStr "class" "box-outlier"
            ] []

        -- Whiskers + caps + outliers sit outside the interactive behaviour
        -- so only the box itself is the hover target (keeps the contract
        -- simple; the brief explicitly asks for behaviour on the box, not
        -- the outliers).
        interactiveBox = withBehaviors [ behaviour ] boxRect
      in
        elem Group [ staticStr "class" "box-group" ]
          [ whiskerLower
          , whiskerUpper
          , capLower
          , capUpper
          , interactiveBox
          , medianLine
          , siblings outlierMarks
          ]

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
      [ categoricalAxis
          { side: Bottom
          , labels: categories
          , bandWidth: bandW
          , label: cfg.labels.x
          } theme
      ]

    groupTrees = if Array.null allStats then [ empty ] else map mkGroup allStats
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "box-plot"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform" ("translate(" <> show m.left <> "," <> show m.top <> ")") ]
          [ yAxis
          , xAxis
          , siblings groupTrees
          ]
      ]

-- | Halogen component wrapping `boxPlot`. One-line mkFrame delegation.
frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame boxPlot
