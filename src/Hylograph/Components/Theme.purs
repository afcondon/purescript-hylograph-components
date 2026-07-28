-- | Shared visual theme for every component in this library.
-- |
-- | A Theme is a plain record so it can be edited field-by-field in a form
-- | surface like Atelier. `defaultTheme` follows a Swiss / International
-- | Typographic aesthetic: restrained palette, sans-serif, clean grid. A
-- | component can shrug and accept `defaultTheme`; a caller with house style
-- | passes its own.
module Hylograph.Components.Theme
  ( Theme
  , defaultTheme
  ) where

import Prelude

import Hylograph.Scale.ColorSchemes (schemeCategory10)

type Theme =
  { background :: String
  , markFill :: String
  , markStroke :: String
  , markStrokeWidth :: Number
  -- | Colour for strokes that carry *information* (box-plot whiskers,
  -- | range bars, error whiskers, etc.). Distinct from `markStroke`, which
  -- | is decorative and often `"none"`.
  , strokeStrong :: String
  , axisColor :: String
  , axisTextColor :: String
  , axisFontSize :: Number
  , fontFamily :: String
  , hoverStrokeColor :: String
  , hoverStrokeWidth :: Number
  , dimmedOpacity :: Number
  , categoricalPalette :: Array String
  }

defaultTheme :: Theme
defaultTheme =
  { background: "#ffffff"
  , markFill: "#1f2937"
  , markStroke: "none"
  , markStrokeWidth: 0.0
  , strokeStrong: "#374151"
  , axisColor: "#9ca3af"
  , axisTextColor: "#374151"
  , axisFontSize: 11.0
  , fontFamily: "Inter, \"Helvetica Neue\", Helvetica, Arial, sans-serif"
  , hoverStrokeColor: "#b91c1c"
  , hoverStrokeWidth: 2.0
  , dimmedOpacity: 0.3
  , categoricalPalette: schemeCategory10
  }
