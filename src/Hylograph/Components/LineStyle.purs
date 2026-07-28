-- | Shared line-style vocabulary. Used by both `Legend` (swatch line
-- | patterns) and `Annotation` (reference-line dashes). A cross-cutting
-- | module so the two consumers don't each carry their own copy.
module Hylograph.Components.LineStyle
  ( LineStyle(..)
  , dashArray
  ) where

import Data.Maybe (Maybe(..))

-- | SVG `stroke-dasharray` patterns as an ADT. `CustomDash` takes the raw
-- | string so unusual patterns remain expressible without combinatorial
-- | ADT growth.
data LineStyle = Solid | Dashed | Dotted | CustomDash String

-- | Produce the `stroke-dasharray` attribute value for non-solid styles.
-- | `Solid` returns `Nothing` so the caller can skip emitting the attribute.
dashArray :: LineStyle -> Maybe String
dashArray = case _ of
  Solid -> Nothing
  Dashed -> Just "6 4"
  Dotted -> Just "2 3"
  CustomDash s -> Just s
