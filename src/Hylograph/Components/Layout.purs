-- | Shared layout types for every chart component.
-- |
-- | A `Layout` is just the canvas: outer width/height plus a `Margin`
-- | around the plot area. Chart-specific knobs (bar padding, point radius,
-- | line width, inner radius on a donut) live on the chart's own Config,
-- | not here.
-- |
-- | `defaultLayout` has Swiss-ish proportions (640×400, generous left for
-- | numeric y-axis labels, extra bottom for a rotated-free x-axis label).
module Hylograph.Components.Layout
  ( Margin
  , Layout
  , defaultMargin
  , defaultLayout
  , innerWidth
  , innerHeight
  ) where

import Prelude

type Margin = { top :: Number, right :: Number, bottom :: Number, left :: Number }

type Layout = { width :: Number, height :: Number, margin :: Margin }

defaultMargin :: Margin
defaultMargin = { top: 20.0, right: 20.0, bottom: 48.0, left: 60.0 }

defaultLayout :: Layout
defaultLayout = { width: 640.0, height: 400.0, margin: defaultMargin }

innerWidth :: Layout -> Number
innerWidth l = l.width - l.margin.left - l.margin.right

innerHeight :: Layout -> Number
innerHeight l = l.height - l.margin.top - l.margin.bottom
