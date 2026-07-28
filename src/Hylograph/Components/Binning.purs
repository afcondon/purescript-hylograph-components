-- | Histogram binning preprocessor.
-- |
-- | Pure functions over `Array Number` producing `Array Bin`. There is no
-- | `Histogram` chart module by design: a histogram is a `BarChart` whose
-- | categories are bin ranges and whose `barPadding` is set to 0 so the
-- | bars touch. That makes this module the entire taxonomy cost of adding
-- | "histogram" to the library.
-- |
-- | `equalWidth` — fixed-width bins over [min, max]. Classic histogram.
-- | `equalCount` — quantile bins: each bin holds roughly the same number of
-- | samples. Widths vary; useful for skewed data.
-- |
-- | Values exactly equal to the upper bound of the dataset are assigned to
-- | the final bin (half-open [lo, hi) in the interior, closed on the right
-- | end — D3's behaviour).
module Hylograph.Components.Binning
  ( Bin
  , equalWidth
  , equalCount
  , defaultLabel
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))

type Bin =
  { binStart :: Number
  , binEnd :: Number
  , count :: Int
  }

-- | n equal-width bins covering `[min values, max values]`. Empty input or
-- | `n <= 0` returns `[]`. A degenerate run (all values equal) returns one
-- | bin containing every sample.
equalWidth :: Int -> Array Number -> Array Bin
equalWidth n values
  | n <= 0 = []
  | Array.null values = []
  | otherwise =
      let
        lo = fromMaybe 0.0 (minimum values)
        hi = fromMaybe 1.0 (maximum values)
      in
        if lo == hi
          then [ { binStart: lo, binEnd: lo, count: Array.length values } ]
          else
            let
              width = (hi - lo) / Int.toNumber n
              boundaries = Array.range 0 n <#> \i -> lo + Int.toNumber i * width
              edges =
                Array.zip
                  (fromMaybe [] (Array.init boundaries))
                  (fromMaybe [] (Array.tail boundaries))
            in
              edges # Array.mapWithIndex \i (Tuple start end) ->
                { binStart: start
                , binEnd: end
                , count: Array.length (Array.filter (inBin i n start end) values)
                }
  where
  -- Half-open [start, end) except for the last bin, which includes its upper
  -- bound so the max value isn't orphaned.
  inBin i n' start end v =
    if i == n' - 1
      then v >= start && v <= end
      else v >= start && v < end

-- | n quantile bins: each bin holds roughly `length values / n` samples,
-- | so widths reflect the distribution's shape. Ties are resolved in sort
-- | order (same sample may shift by one bin depending on sort stability —
-- | matches D3's `d3.bin().thresholds` for quantile thresholds).
equalCount :: Int -> Array Number -> Array Bin
equalCount n values
  | n <= 0 = []
  | Array.null values = []
  | otherwise =
      let
        sorted = Array.sort values
        len = Array.length sorted
        perBin = len / n
        remainder = len `mod` n
        -- Bin i gets `perBin + 1` samples for i < remainder, else `perBin`.
        sizes = Array.range 0 (n - 1) <#> \i ->
          if i < remainder then perBin + 1 else perBin
        starts = Array.scanl (+) 0 sizes
        offsets = Array.cons 0 (fromMaybe [] (Array.init starts))
      in
        Array.zipWith (mkBin sorted len) offsets sizes
          # Array.filter (\b -> b.count > 0)
  where
  mkBin sorted len start size =
    let
      end = start + size
      startVal = fromMaybe 0.0 (Array.index sorted start)
      endVal = fromMaybe startVal (Array.index sorted (min (end - 1) (len - 1)))
    in
      { binStart: startVal, binEnd: endVal, count: size }

-- | Default bin label: "start–end" with one decimal place. Many callers
-- | want a custom format (integers, units, currency); bypass this and
-- | build the label per bin directly on the chart's `encoding.category`.
defaultLabel :: Bin -> String
defaultLabel b = round1 b.binStart <> "–" <> round1 b.binEnd
  where
  round1 x =
    let scaled = Int.round (x * 10.0)
    in show (Int.toNumber scaled / 10.0)
