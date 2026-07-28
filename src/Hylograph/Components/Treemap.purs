-- | Treemap component.
-- |
-- | Packs rectangular cells into the chart's inner area, each cell sized
-- | proportionally to a numeric `value`. One row per cell — flat data only
-- | in v1; hierarchy is a future concern.
-- |
-- | Uses the **squarify** algorithm (Bruls, Huijsen, van Wijk 2000), which
-- | greedily adds cells to alternating rows/columns, picking the axis that
-- | keeps the aspect ratio closest to 1. D3's default. Implemented inline
-- | here rather than in `Hylograph.Shape` so this component ships without
-- | a workspace retarget of `hylograph-selection` (see report at PR time);
-- | promoting `squarify` upstream is a clean follow-up once there's a
-- | second consumer.
-- |
-- | `series` drives colour in the multi-series case (palette lookup by
-- | distinct series name). Single-series (the default) cycles the palette
-- | by cell index so individual cells are distinguishable without
-- | requiring the caller to supply a fake `series` projection.
-- |
-- | Labels are centred in cells whose area meets `labelMinArea`; smaller
-- | cells rely on the tooltip alone to avoid text overflow.
module Hylograph.Components.Treemap
  ( Encoding
  , Config
  , Input
  , config
  , treemap
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, sum)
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
  , withBehaviors
  )
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (distinctSeries, seriesColor)
import Hylograph.Components.Theme (Theme)

type Encoding r =
  { value :: Record r -> Number
  , label :: Record r -> String
  , series :: Record r -> String
  , key :: Record r -> String
  , tooltip :: Record r -> String
  }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , highlightGroup :: Maybe String
  , cellPadding :: Number
  , showLabels :: Boolean
  , labelMinArea :: Number
  , borderColor :: String
  , borderWidth :: Number
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with reasonable defaults.
-- |
-- | Caller provides the two essential projections (value, label). `key`
-- | defaults to `label`; `tooltip` to `"<label>: <value>"`; `series` to
-- | `\_ -> ""` so the default is a single-series treemap where each cell
-- | gets its own palette colour by index.
config
  :: forall r
   . { value :: Record r -> Number
     , label :: Record r -> String
     }
  -> Config r
config enc =
  { layout: defaultLayout
  , encoding:
      { value: enc.value
      , label: enc.label
      , series: \_ -> ""
      , key: enc.label
      , tooltip: \row -> enc.label row <> ": " <> show (enc.value row)
      }
  , highlightGroup: Nothing
  , cellPadding: 2.0
  , showLabels: true
  , labelMinArea: 800.0
  , borderColor: "#ffffff"
  , borderWidth: 1.0
  }

-- | Rectangle produced by the packing algorithm. `datum` is the original
-- | row, threaded through so rendering can look up label / series / etc.
type PackedCell a =
  { x :: Number
  , y :: Number
  , width :: Number
  , height :: Number
  , datum :: a
  }

-- | Input to the packer: a positive numeric weight plus the caller's datum.
type Weighted a = { value :: Number, datum :: a }

-- | Squarify a set of weighted items into a rectangle. Input items are
-- | assumed non-empty with strictly positive values and sorted descending
-- | by value (the call site enforces both).
squarify
  :: forall a
   . { x :: Number, y :: Number, width :: Number, height :: Number }
  -> Array (Weighted a)
  -> Array (PackedCell a)
squarify rect items =
  let
    totalValue = sum (map _.value items)
    totalArea = rect.width * rect.height
    scale = if totalValue <= 0.0 then 0.0 else totalArea / totalValue
    scaled = map (\it -> { area: it.value * scale, datum: it.datum }) items
  in
    go rect scaled []
  where
  -- Greedy squarify: accumulate a "row" of cells along the shorter side of
  -- the remaining rectangle; flush the row when adding the next cell would
  -- worsen the worst aspect ratio.
  go
    :: { x :: Number, y :: Number, width :: Number, height :: Number }
    -> Array { area :: Number, datum :: a }
    -> Array { area :: Number, datum :: a }
    -> Array (PackedCell a)
  go r remaining row =
    case Array.uncons remaining of
      Nothing ->
        if Array.null row then []
        else layoutRow r row (shortSide r)
      Just { head: next, tail: rest } ->
        let
          s = shortSide r
          candidate = Array.snoc row next
          currentWorst = worstRatio row s
          candidateWorst = worstRatio candidate s
        in
          if Array.null row || candidateWorst <= currentWorst
            then go r rest candidate
            else
              let
                placed = layoutRow r row s
                r' = consumeRow r row s
              in
                placed <> go r' remaining []

  shortSide r = min r.width r.height

  -- worstRatio: max_{c in row} max(wc^2*s / c.area, c.area / (wc^2*s))
  -- where wc = sum(row.areas) / s. Lower is better.
  worstRatio row s =
    let
      total = sum (map _.area row)
    in
      if Array.null row || total <= 0.0 || s <= 0.0
        then 1.0e9
        else
          let
            w = total / s
            ratios = row # map \c ->
              let
                a = c.area
                long = (w * w * s) / a
                short = a / (w * w * s)
              in max long short
          in fromMaybe 1.0e9 (Array.head (Array.reverse (Array.sort ratios)))

  -- Lay out a completed row inside rect r along its short side. The row
  -- occupies a strip of width = rowTotal / s, positioned on the left (if
  -- width >= height) or top (if height > width).
  layoutRow r row s =
    let
      rowTotal = sum (map _.area row)
      strip = if s <= 0.0 then 0.0 else rowTotal / s
      horizontal = r.width >= r.height
      -- strip runs along the short side; each cell's extent on the short
      -- side is area / strip.
      buildCells _ acc queue = case Array.uncons queue of
        Nothing -> Array.reverse acc
        Just { head: c, tail: rest } ->
          let
            extent = if strip <= 0.0 then 0.0 else c.area / strip
            cell =
              if horizontal
                then
                  { x: r.x
                  , y: _
                  , width: strip
                  , height: extent
                  , datum: c.datum
                  }
                else
                  { x: _
                  , y: r.y
                  , width: extent
                  , height: strip
                  , datum: c.datum
                  }
          in
            case Array.uncons acc of
              Nothing ->
                let first = cell (if horizontal then r.y else r.x)
                in buildCells (extent) [ first ] rest
              Just { head: prev } ->
                let
                  offset = if horizontal
                    then prev.y + prev.height
                    else prev.x + prev.width
                  this = cell offset
                in buildCells extent (Array.cons this acc) rest
    in
      buildCells 0.0 [] row

  -- Remaining rectangle after consuming the laid-out row.
  consumeRow r row s =
    let
      rowTotal = sum (map _.area row)
      strip = if s <= 0.0 then 0.0 else rowTotal / s
      horizontal = r.width >= r.height
    in
      if horizontal
        then
          { x: r.x + strip
          , y: r.y
          , width: max 0.0 (r.width - strip)
          , height: r.height
          }
        else
          { x: r.x
          , y: r.y + strip
          , width: r.width
          , height: max 0.0 (r.height - strip)
          }

-- | Build a HATS `Tree` for this treemap.
treemap
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
treemap input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout
    pad = cfg.cellPadding

    rowsAll :: Array (Record r)
    rowsAll = Array.fromFoldable input.dataset

    -- Drop zero / negative values; squarify's geometry only makes sense
    -- for strictly-positive weights.
    rowsPositive = Array.filter (\r -> enc.value r > 0.0) rowsAll

    sortedDesc = Array.reverse (Array.sortWith enc.value rowsPositive)

    weighted = map (\r -> { value: enc.value r, datum: r }) sortedDesc

    seriesNames = distinctSeries enc.series rowsPositive
    multiSeries = Array.length seriesNames > 1

    packed = squarify
      { x: 0.0, y: 0.0, width: innerW, height: innerH }
      weighted

    fontSize = max 9.0 (min 14.0 (theme.axisFontSize + 1.0))

    colorFor idx row =
      if multiSeries
        then
          let serIdx = fromMaybe 0 (Array.findIndex (_ == enc.series row) seriesNames)
          in seriesColor theme.categoricalPalette theme.markFill serIdx
        else
          seriesColor theme.categoricalPalette theme.markFill idx

    mkCell idx cell =
      let
        row = cell.datum
        innerX = cell.x + pad
        innerY = cell.y + pad
        innerCw = max 0.0 (cell.width - 2.0 * pad)
        innerCh = max 0.0 (cell.height - 2.0 * pad)
        key = enc.key row
        fill = colorFor idx row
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
        rect = withBehaviors [ behaviour ] $
          elem Rect
            [ staticNum "x" innerX
            , staticNum "y" innerY
            , staticNum "width" innerCw
            , staticNum "height" innerCh
            , staticStr "fill" fill
            , staticStr "stroke" cfg.borderColor
            , staticNum "stroke-width" cfg.borderWidth
            , staticStr "class" "cell"
            ] []
        area = innerCw * innerCh
        labelVisible = cfg.showLabels && area >= cfg.labelMinArea
        label =
          elem Text
            [ staticNum "x" (innerX + innerCw / 2.0)
            , staticNum "y" (innerY + innerCh / 2.0 + fontSize / 3.0)
            , staticStr "text-anchor" "middle"
            , staticNum "font-size" fontSize
            , staticStr "fill" "#ffffff"
            , staticStr "font-family" theme.fontFamily
            , staticStr "pointer-events" "none"
            , staticStr "textContent" (enc.label row)
            , staticStr "class" "cell-label"
            ] []
      in
        if labelVisible
          then siblings [ rect, label ]
          else rect
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "treemap"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform"
              ("translate(" <> show m.left <> "," <> show m.top <> ")")
          ]
          [ siblings (Array.mapWithIndex mkCell packed) ]
      ]

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame treemap
