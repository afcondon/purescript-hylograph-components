-- | Multi-series machinery shared across chart presets.
-- |
-- | Every chart's `Encoding r` carries `series :: Record r -> String`. When
-- | all rows project to the same series name (typically `""` from the
-- | default smart-constructor), charts render as a single monochrome
-- | series. When rows project to multiple distinct names, each series gets
-- | a colour from `Theme.categoricalPalette` and charts handle the
-- | multi-series layout in a chart-specific way (one line per series,
-- | points coloured per series, stacked/grouped bars, etc.).
-- |
-- | This module is the one source of truth for "how do rows partition by
-- | series and in what order."
module Hylograph.Components.Series
  ( distinctSeries
  , groupBySeries
  , seriesColor
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (class Foldable, foldl)
import Data.Maybe (fromMaybe)

-- | Distinct series names in encounter order (first appearance wins).
distinctSeries
  :: forall t r
   . Foldable t
  => (Record r -> String)
  -> t (Record r)
  -> Array String
distinctSeries proj = foldl step []
  where
  step acc row =
    let s = proj row
    in if Array.elem s acc then acc else Array.snoc acc s

-- | Group rows by series, preserving within-series order and series
-- | encounter order in the outer array.
groupBySeries
  :: forall t r
   . Foldable t
  => (Record r -> String)
  -> t (Record r)
  -> Array { name :: String, rows :: Array (Record r) }
groupBySeries proj dataset =
  let
    rows = Array.fromFoldable dataset
    names = distinctSeries proj dataset
  in
    names <#> \name ->
      { name, rows: Array.filter (\r -> proj r == name) rows }

-- | Look up a colour for a series index, cycling the palette. Falls back
-- | to the caller-supplied `fallback` when the palette is empty.
seriesColor :: Array String -> String -> Int -> String
seriesColor palette fallback i =
  let n = Array.length palette
  in if n == 0 then fallback
     else fromMaybe fallback (Array.index palette (i `mod` n))
