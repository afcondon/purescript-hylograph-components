-- | Pie / Donut chart component.
-- |
-- | First non-cartesian preset. Two channels: `value` (Number) drives the
-- | slice angle; `category` (String) is the semantic label (used for keys
-- | and tooltips by default). `innerRadius > 0` turns a pie into a donut.
-- |
-- | Categorical colors come from `Hylograph.Scale.ColorSchemes` — default
-- | palette is `schemeCategory10`, cycled modulo length. Override via
-- | `colors` in the Config for a themed palette.
-- |
-- | No axes. Layout's margin still applies — the slices center inside the
-- | inner area. `outerRadius: Nothing` auto-sizes to the smaller inner
-- | dimension.
module Hylograph.Components.PieChart
  ( Encoding
  , Config
  , Input
  , config
  , pieChart
  , frame
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (pi)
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
import Hylograph.Shape.Arc (arcPath)
import Hylograph.Shape.Pie (pieWithConfig)
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (seriesColor)
import Hylograph.Components.Theme (Theme)

type Encoding r =
  { value :: Record r -> Number
  , category :: Record r -> String
  , key :: Record r -> String
  , tooltip :: Record r -> String
  }

type Config r =
  { layout :: Layout
  , encoding :: Encoding r
  , highlightGroup :: Maybe String
  , innerRadius :: Number
  , outerRadius :: Maybe Number
  , padAngle :: Number
  , startAngle :: Number
  , endAngle :: Number
  }

type Input t r =
  { config :: Config r
  , dataset :: t (Record r)
  , theme :: Theme
  }

-- | Smart-constructor with defaults: full circle, no padding, pie (not
-- | donut — `innerRadius: 0`), auto outerRadius, schemeCategory10 palette.
-- | `key` defaults to `category`; `tooltip` defaults to
-- | `"<category>: <value>"`.
config
  :: forall r
   . { value :: Record r -> Number
     , category :: Record r -> String
     }
  -> Config r
config enc =
  { layout: defaultLayout
  , encoding:
      { value: enc.value
      , category: enc.category
      , key: enc.category
      , tooltip: \row -> enc.category row <> ": " <> show (enc.value row)
      }
  , highlightGroup: Nothing
  , innerRadius: 0.0
  , outerRadius: Nothing
  , padAngle: 0.0
  , startAngle: 0.0
  , endAngle: 2.0 * pi
  }

pieChart
  :: forall t r
   . Foldable t
  => Input t r
  -> Tree
pieChart input =
  let
    cfg = input.config
    theme = input.theme
    enc = cfg.encoding
    m = cfg.layout.margin
    innerW = innerWidth cfg.layout
    innerH = innerHeight cfg.layout

    centerX = innerW / 2.0
    centerY = innerH / 2.0

    autoR = (min innerW innerH) / 2.0 - 4.0
    outerR = fromMaybe autoR cfg.outerRadius

    rows :: Array (Record r)
    rows = Array.fromFoldable input.dataset

    slices = pieWithConfig
      { startAngle: cfg.startAngle
      , endAngle: cfg.endAngle
      , padAngle: cfg.padAngle
      , sort: identity
      } enc.value rows

    colorFor i = seriesColor theme.categoricalPalette theme.markFill i

    mkSlice slice =
      let
        d = arcPath
              { innerRadius: cfg.innerRadius, outerRadius: outerR }
              { startAngle: slice.startAngle, endAngle: slice.endAngle }
        row = slice.data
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
          elem Path
            [ staticStr "d" d
            , staticStr "fill" (colorFor slice.index)
            , staticStr "stroke" theme.background
            , staticNum "stroke-width" 1.0
            , staticStr "class" "slice"
            ] []
  in
    elem SVG
      [ staticNum "width" cfg.layout.width
      , staticNum "height" cfg.layout.height
      , staticStr "class" "pie-chart"
      , staticStr "style" ("background:" <> theme.background)
      ]
      [ elem Group
          [ staticStr "transform"
              ( "translate("
                  <> show (m.left + centerX)
                  <> ","
                  <> show (m.top + centerY)
                  <> ")"
              )
          ]
          [ siblings (map mkSlice slices) ]
      ]

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame pieChart

