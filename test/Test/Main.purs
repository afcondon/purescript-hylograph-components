-- | Tests for the legend: what it draws, read off the HATS tree it returns.
-- | The tree is plain data, so no DOM is needed; `drawn` flattens it to the
-- | elements in document order with their attributes.
module Test.Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, lookup)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Hylograph.Components.Legend as Legend
import Hylograph.Components.Theme (defaultTheme)
import Hylograph.HATS (Tree(..), attrName, attrValue, runLazy)
import Hylograph.Internal.Element.Types (ElementType(..))
import Test.Assert (assert')

type Drawn = { elemType :: ElementType, attributes :: Array (Tuple String String) }

drawn :: Tree -> Array Drawn
drawn = case _ of
  Elem spec ->
    Array.cons { elemType: spec.elemType, attributes: map attribute spec.attrs } (Array.concatMap drawn spec.children)
  Fragment trees -> Array.concatMap drawn trees
  MkLazy someLazy -> drawn (runLazy someLazy)
  -- A legend is drawn without folds.
  MkFold _ -> []
  Empty -> []
  where
  attribute attr = Tuple (attrName attr) (attrValue attr)

ofType :: ElementType -> Array Drawn -> Array Drawn
ofType elemType = Array.filter (\element -> element.elemType == elemType)

attributeOf :: String -> Drawn -> Maybe String
attributeOf name element = lookup name element.attributes

expectEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
expectEqual label actual expected = do
  assert' (label <> ": expected " <> show expected <> ", got " <> show actual) (actual == expected)
  log ("  ok " <> label <> ": " <> show actual)

main :: Effect Unit
main = do
  log "Legend"
  testEstimateTextWidth
  testStrokeSwatches
  testRamp
  log "All legend tests passed."

-- Gap B: the width estimate the legend lays itself out with is public, so a
-- caller can size what sits beside a label the same way.
testEstimateTextWidth :: Effect Unit
testEstimateTextWidth =
  expectEqual "estimateTextWidth 10 \"abcd\"" (Legend.estimateTextWidth 10.0 "abcd") 22.0

-- Gap C: a line swatch with its own weight and dash pattern.
testStrokeSwatches :: Effect Unit
testStrokeSwatches = do
  let
    item label width style = { label, color: "#333333", shape: Legend.SwatchStroke { style, width } }
    tree = Legend.legend
      { config: Legend.config
      , theme: defaultTheme
      , items:
          [ item "safe" 1.0 Legend.Solid
          , item "warning" 3.0 Legend.Solid
          , item "open" 2.0 (Legend.CustomDash "7 5")
          ]
      }
    lines = ofType Line (drawn tree)
  expectEqual "stroke swatches: their widths" (map (attributeOf "stroke-width") lines) [ Just "1.0", Just "3.0", Just "2.0" ]
  expectEqual "stroke swatches: their dashes" (map (attributeOf "stroke-dasharray") lines) [ Nothing, Nothing, Just "7 5" ]
  -- The existing swatch keeps the config's width.
  let
    plain = ofType Line $ drawn $ Legend.legend
      { config: Legend.config { strokeWidth = 4.0 }
      , theme: defaultTheme
      , items: [ { label: "a", color: "#000000", shape: Legend.SwatchLine Legend.Dashed } ]
      }
  expectEqual "SwatchLine: the config's width" (map (attributeOf "stroke-width") plain) [ Just "4.0" ]

-- Gap C: a continuous colour ramp with ticks.
testRamp :: Effect Unit
testRamp = do
  let
    colour value = if value < 50.0 then "#000000" else "#ffffff"
    input =
      { config: Legend.rampConfig
          { layout = Legend.rampConfig.layout
              { width = 220.0, margin = { top: 0.0, right: 10.0, bottom: 0.0, left: 10.0 } }
          , samples = 3
          }
      , theme: defaultTheme
      , ramp:
          { gradientId: "loading-ramp"
          , low: 0.0
          , high: 100.0
          , colour
          , ticks: [ 0.0, 25.0, 100.0, 140.0 ]
          , format: \value -> show value <> "%"
          }
      }
    elements = drawn (Legend.rampLegend input)
    gradients = ofType LinearGradient elements
    stops = ofType Stop elements
    bars = ofType Rect elements
    tickLines = ofType Line elements
    labels = ofType Text elements
  expectEqual "ramp: one gradient, by its id" (map (attributeOf "id") gradients) [ Just "loading-ramp" ]
  -- Three even samples (0, 50, 100) and the ticks inside the domain (0, 25,
  -- 100), merged: a stop wherever the colour is sampled or ticked.
  expectEqual "ramp: gradient stop offsets" (map (attributeOf "offset") stops)
    [ Just "0.0", Just "0.25", Just "0.5", Just "1.0" ]
  expectEqual "ramp: gradient stop colours" (map (attributeOf "stop-color") stops)
    [ Just "#000000", Just "#000000", Just "#ffffff", Just "#ffffff" ]
  expectEqual "ramp: the bar is filled from the gradient" (map (attributeOf "fill") bars) [ Just "url(#loading-ramp)" ]
  expectEqual "ramp: the bar spans the inner width" (map (attributeOf "width") bars) [ Just "200.0" ]
  -- 140 is outside the domain and is not drawn.
  -- (Along the bar, which is drawn in a group moved in by the left margin.)
  expectEqual "ramp: tick positions along the bar" (map (attributeOf "x1") tickLines) [ Just "0.0", Just "50.0", Just "200.0" ]
  expectEqual "ramp: tick labels" (map (attributeOf "textContent") labels) [ Just "0.0%", Just "25.0%", Just "100.0%" ]
  for_ labels \label -> expectEqual "ramp: labels centred on their tick" (attributeOf "text-anchor" label) (Just "middle")
