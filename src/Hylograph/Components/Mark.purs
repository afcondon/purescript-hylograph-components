-- | Point-mark shapes for scatter-style charts.
-- |
-- | One ADT, one pure render function. Each shape is drawn centered on
-- | `{cx, cy}` with a notional `radius` — meaning the distance from centre to
-- | the farthest vertex / edge. No attempt is made to equalise perceived
-- | *area* across shapes (a triangle with the same circumscribed radius as a
-- | circle looks smaller by area). That is D3's behaviour too; if it matters
-- | for a given chart, adjust `encoding.radius` per shape on the caller side.
-- |
-- | `Cross` is a plus sign. Bar thickness is a fixed 35% of radius; if and
-- | when a caller wants a configurable bar width or an "×" variant, extend
-- | the ADT (MarkCrossAt, MarkEx, etc.) rather than retrofitting a second
-- | parameter on Cross.
-- |
-- | All shapes ultimately resolve to a single HATS `Tree` element — `Circle`,
-- | `Rect`, or `Polygon`. The caller wraps in `withBehaviors` for hover /
-- | tooltip; this module has no opinion on interactivity.
module Hylograph.Components.Mark
  ( MarkShape(..)
  , MarkProps
  , renderMark
  ) where

import Prelude

import Data.Foldable (intercalate)
import Hylograph.HATS (Attr, Tree, elem, staticNum, staticStr, thunkedNum, thunkedStr)
import Hylograph.Internal.Element.Types as ET
import Hylograph.Shape.Polygon (diamondPoints, starPoints, trianglePoints)

data MarkShape = Circle | Square | Triangle | Diamond | Cross | Star

type MarkProps =
  { cx :: Number
  , cy :: Number
  , radius :: Number
  , fill :: String
  , stroke :: String
  , strokeWidth :: Number
  , className :: String
  }

renderMark :: MarkShape -> MarkProps -> Tree
renderMark shape p = case shape of
  Circle ->
    elem ET.Circle
      ( [ thunkedNum "cx" p.cx
        , thunkedNum "cy" p.cy
        , thunkedNum "r" p.radius
        ] <> commonAttrs p
      ) []

  Square ->
    let side = p.radius * 2.0
    in elem ET.Rect
      ( [ thunkedNum "x" (p.cx - p.radius)
        , thunkedNum "y" (p.cy - p.radius)
        , thunkedNum "width" side
        , thunkedNum "height" side
        ] <> commonAttrs p
      ) []

  Triangle ->
    polygon (trianglePoints p.cx p.cy p.radius) p

  Diamond ->
    polygon (diamondPoints p.cx p.cy p.radius) p

  Cross ->
    polygon (crossPoints p.cx p.cy p.radius) p

  Star ->
    -- 5-pointed; inner radius 40% of outer is the classic D3 ratio.
    polygon (starPoints p.cx p.cy p.radius (p.radius * 0.4) 5) p

polygon :: String -> MarkProps -> Tree
polygon pts p =
  elem ET.Polygon
    ( [ thunkedStr "points" pts ] <> commonAttrs p ) []

commonAttrs :: MarkProps -> Array Attr
commonAttrs p =
  [ staticStr "fill" p.fill
  , staticStr "stroke" p.stroke
  , staticNum "stroke-width" p.strokeWidth
  , staticStr "class" p.className
  ]

-- | Plus-sign as a 12-vertex polygon. Bar half-thickness fixed at 35% of
-- | radius — visually balanced against the other shapes at equal radii.
crossPoints :: Number -> Number -> Number -> String
crossPoints cx cy r =
  let
    b = r * 0.35
    vs =
      [ { x: cx - b, y: cy - r }
      , { x: cx + b, y: cy - r }
      , { x: cx + b, y: cy - b }
      , { x: cx + r, y: cy - b }
      , { x: cx + r, y: cy + b }
      , { x: cx + b, y: cy + b }
      , { x: cx + b, y: cy + r }
      , { x: cx - b, y: cy + r }
      , { x: cx - b, y: cy + b }
      , { x: cx - r, y: cy + b }
      , { x: cx - r, y: cy - b }
      , { x: cx - b, y: cy - b }
      ]
  in intercalate " " (map (\v -> show v.x <> "," <> show v.y) vs)
