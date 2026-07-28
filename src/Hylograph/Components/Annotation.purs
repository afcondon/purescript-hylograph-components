-- | Chart annotations — reference lines, shaded regions, text callouts.
-- |
-- | Annotations are *not* a chart: they live as an `Array Annotation` on
-- | the Config of any chart that has continuous x+y axes (ScatterPlot,
-- | LinePlot for now — BarChart's categorical x needs a different model).
-- | The chart threads its scales through `renderAnnotations` and splices
-- | the result into its own Tree alongside marks.
-- |
-- | Every Annotation constructor wraps a record spec. Smart-constructor
-- | helpers (`hline`, `vline`, `hband`, `vband`, `callout`) produce those
-- | records with sensible defaults; callers use record-update syntax to
-- | override:
-- |
-- | ```
-- | annotations =
-- |   [ HLine ((hline 50.0) { label = Just "target", style = Dashed })
-- |   , HBand (hband 40.0 60.0) { color = Just "#2563eb" }
-- |   , Callout (callout 15.0 45.0 "Q1 spike")
-- |   ]
-- | ```
-- |
-- | Layer order inside a chart: annotations render *after* axes and
-- | *before* marks, so marks draw on top of bands/lines — with one
-- | exception: annotation text labels come *last* so they stay readable
-- | over everything else. That's handled inside `renderAnnotations`.
module Hylograph.Components.Annotation
  ( Annotation(..)
  , HLineSpec
  , VLineSpec
  , HBandSpec
  , VBandSpec
  , CalloutSpec
  , ChartContext
  , hline
  , vline
  , hband
  , vband
  , callout
  , renderAnnotations
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Hylograph.Components.LineStyle (LineStyle(..), dashArray)
import Hylograph.Components.Theme (Theme)
import Hylograph.HATS (Tree, elem, empty, siblings, staticNum, staticStr)
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Scale (Scale, Continuous, applyScale)

--------------------------------------------------------------------------------
-- ADT + per-shape record specs
--------------------------------------------------------------------------------

type HLineSpec =
  { y :: Number
  , label :: Maybe String
  , color :: Maybe String
  , style :: LineStyle
  , strokeWidth :: Number
  }

type VLineSpec =
  { x :: Number
  , label :: Maybe String
  , color :: Maybe String
  , style :: LineStyle
  , strokeWidth :: Number
  }

type HBandSpec =
  { y1 :: Number
  , y2 :: Number
  , label :: Maybe String
  , color :: Maybe String
  , opacity :: Number
  }

type VBandSpec =
  { x1 :: Number
  , x2 :: Number
  , label :: Maybe String
  , color :: Maybe String
  , opacity :: Number
  }

type CalloutSpec =
  { x :: Number
  , y :: Number
  , text :: String
  , color :: Maybe String
  }

data Annotation
  = HLine HLineSpec
  | VLine VLineSpec
  | HBand HBandSpec
  | VBand VBandSpec
  | Callout CalloutSpec

--------------------------------------------------------------------------------
-- Smart constructors with defaults
--------------------------------------------------------------------------------

hline :: Number -> HLineSpec
hline y = { y, label: Nothing, color: Nothing, style: Solid, strokeWidth: 1.0 }

vline :: Number -> VLineSpec
vline x = { x, label: Nothing, color: Nothing, style: Solid, strokeWidth: 1.0 }

hband :: Number -> Number -> HBandSpec
hband y1 y2 = { y1, y2, label: Nothing, color: Nothing, opacity: 0.12 }

vband :: Number -> Number -> VBandSpec
vband x1 x2 = { x1, x2, label: Nothing, color: Nothing, opacity: 0.12 }

callout :: Number -> Number -> String -> CalloutSpec
callout x y text = { x, y, text, color: Nothing }

--------------------------------------------------------------------------------
-- Render
--------------------------------------------------------------------------------

-- | Everything an annotation renderer needs from its host chart.
type ChartContext =
  { xScale :: Scale Number Number Continuous
  , yScale :: Scale Number Number Continuous
  , innerWidth :: Number
  , innerHeight :: Number
  , theme :: Theme
  }

-- | Draw all annotations into a single Group. Bands and lines render first
-- | (so marks drawn *after* in the host chart end up on top); labels render
-- | last within this group so they remain legible.
renderAnnotations :: ChartContext -> Array Annotation -> Tree
renderAnnotations ctx anns =
  elem Group [ staticStr "class" "annotations" ]
    [ siblings (map (renderShape ctx) anns)
    , siblings (Array.mapMaybe (renderLabel ctx) anns)
    ]

renderShape :: ChartContext -> Annotation -> Tree
renderShape ctx = case _ of
  HLine spec ->
    let
      py = applyScale ctx.yScale spec.y
      color = fromMaybe ctx.theme.axisColor spec.color
      base =
        [ staticNum "x1" 0.0
        , staticNum "y1" py
        , staticNum "x2" ctx.innerWidth
        , staticNum "y2" py
        , staticStr "stroke" color
        , staticNum "stroke-width" spec.strokeWidth
        ]
      dash = case dashArray spec.style of
        Nothing -> []
        Just s -> [ staticStr "stroke-dasharray" s ]
    in
      elem Line (base <> dash) []

  VLine spec ->
    let
      px = applyScale ctx.xScale spec.x
      color = fromMaybe ctx.theme.axisColor spec.color
      base =
        [ staticNum "x1" px
        , staticNum "y1" 0.0
        , staticNum "x2" px
        , staticNum "y2" ctx.innerHeight
        , staticStr "stroke" color
        , staticNum "stroke-width" spec.strokeWidth
        ]
      dash = case dashArray spec.style of
        Nothing -> []
        Just s -> [ staticStr "stroke-dasharray" s ]
    in
      elem Line (base <> dash) []

  HBand spec ->
    let
      pyA = applyScale ctx.yScale spec.y1
      pyB = applyScale ctx.yScale spec.y2
      yMin = min pyA pyB
      height = abs (pyB - pyA)
      color = fromMaybe ctx.theme.axisColor spec.color
    in
      elem Rect
        [ staticNum "x" 0.0
        , staticNum "y" yMin
        , staticNum "width" ctx.innerWidth
        , staticNum "height" height
        , staticStr "fill" color
        , staticNum "fill-opacity" spec.opacity
        , staticStr "stroke" "none"
        ] []

  VBand spec ->
    let
      pxA = applyScale ctx.xScale spec.x1
      pxB = applyScale ctx.xScale spec.x2
      xMin = min pxA pxB
      width = abs (pxB - pxA)
      color = fromMaybe ctx.theme.axisColor spec.color
    in
      elem Rect
        [ staticNum "x" xMin
        , staticNum "y" 0.0
        , staticNum "width" width
        , staticNum "height" ctx.innerHeight
        , staticStr "fill" color
        , staticNum "fill-opacity" spec.opacity
        , staticStr "stroke" "none"
        ] []

  Callout _ -> empty  -- callouts are labels only; rendered in renderLabel

renderLabel :: ChartContext -> Annotation -> Maybe Tree
renderLabel ctx = case _ of
  HLine spec -> spec.label <#> \lab ->
    let
      py = applyScale ctx.yScale spec.y
      color = fromMaybe ctx.theme.axisTextColor spec.color
    in
      elem Text
        [ staticNum "x" (ctx.innerWidth - 4.0)
        , staticNum "y" (py - 4.0)
        , staticStr "text-anchor" "end"
        , staticNum "font-size" ctx.theme.axisFontSize
        , staticStr "fill" color
        , staticStr "font-family" ctx.theme.fontFamily
        , staticStr "textContent" lab
        ] []

  VLine spec -> spec.label <#> \lab ->
    let
      px = applyScale ctx.xScale spec.x
      color = fromMaybe ctx.theme.axisTextColor spec.color
    in
      elem Text
        [ staticNum "x" (px + 4.0)
        , staticNum "y" (ctx.theme.axisFontSize + 2.0)
        , staticStr "text-anchor" "start"
        , staticNum "font-size" ctx.theme.axisFontSize
        , staticStr "fill" color
        , staticStr "font-family" ctx.theme.fontFamily
        , staticStr "textContent" lab
        ] []

  HBand spec -> spec.label <#> \lab ->
    let
      pyA = applyScale ctx.yScale spec.y1
      pyB = applyScale ctx.yScale spec.y2
      mid = (pyA + pyB) / 2.0
      color = fromMaybe ctx.theme.axisTextColor spec.color
    in
      elem Text
        [ staticNum "x" (ctx.innerWidth - 4.0)
        , staticNum "y" (mid + ctx.theme.axisFontSize * 0.35)
        , staticStr "text-anchor" "end"
        , staticNum "font-size" ctx.theme.axisFontSize
        , staticStr "fill" color
        , staticStr "font-family" ctx.theme.fontFamily
        , staticStr "textContent" lab
        ] []

  VBand spec -> spec.label <#> \lab ->
    let
      pxA = applyScale ctx.xScale spec.x1
      pxB = applyScale ctx.xScale spec.x2
      mid = (pxA + pxB) / 2.0
      color = fromMaybe ctx.theme.axisTextColor spec.color
    in
      elem Text
        [ staticNum "x" mid
        , staticNum "y" (ctx.theme.axisFontSize + 2.0)
        , staticStr "text-anchor" "middle"
        , staticNum "font-size" ctx.theme.axisFontSize
        , staticStr "fill" color
        , staticStr "font-family" ctx.theme.fontFamily
        , staticStr "textContent" lab
        ] []

  Callout spec -> Just $
    let
      px = applyScale ctx.xScale spec.x
      py = applyScale ctx.yScale spec.y
      color = fromMaybe ctx.theme.axisTextColor spec.color
    in
      elem Text
        [ staticNum "x" px
        , staticNum "y" py
        , staticStr "text-anchor" "middle"
        , staticNum "font-size" ctx.theme.axisFontSize
        , staticStr "fill" color
        , staticStr "font-family" ctx.theme.fontFamily
        , staticStr "textContent" spec.text
        ] []

abs :: Number -> Number
abs x = if x < 0.0 then -x else x
