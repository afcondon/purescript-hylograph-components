# Authoring a chart preset for `hylograph-components`

This library is a set of preset chart components built on HATS. Every preset is
one PureScript module, one typed `Config` record, one pure `Input → Tree`
render function, and one Halogen `frame` wired via `Frame.mkFrame`. No other
per-preset wiring — the shared infrastructure does the rest.

Read this before touching any chart module. Four existing modules follow this
template and are your primary references: `BarChart.purs`, `ScatterPlot.purs`,
`LinePlot.purs`, `PieChart.purs`.

## The architectural template

```purescript
module Hylograph.Components.FooChart
  ( Encoding
  , Config
  , Input
  , config
  , fooChart
  , frame
  ) where

import Prelude
import Data.Array as Array
import Data.Foldable (class Foldable, ...)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Hylograph.HATS (Tree, HighlightClass(..), TooltipTrigger(..),
  elem, onCoordinatedHighlightWithTooltip, siblings, staticNum, staticStr,
  thunkedNum, withBehaviors)
import Hylograph.Internal.Element.Types (ElementType(..))
import Hylograph.Scale (applyScale)
import Hylograph.Scale (domain, linear, range) as Scale
import Hylograph.Components.Axis (...)     -- if the chart has axes
import Hylograph.Components.Frame (FrameInput, mkFrame)
import Hylograph.Components.Layout (Layout, defaultLayout, innerHeight, innerWidth)
import Hylograph.Components.Series (distinctSeries, seriesColor, groupBySeries)
import Hylograph.Components.Theme (Theme)

type Encoding r = { ...channel projections... }
type Config r = { layout :: Layout, encoding :: Encoding r, ... }
type Input t r = { config :: Config r, dataset :: t (Record r), theme :: Theme }

config :: forall r. { ...minimum required projections... } -> Config r
config enc = { layout: defaultLayout, encoding: { ...defaults... }, ... }

fooChart :: forall t r. Foldable t => Input t r -> Tree
fooChart input = ...

frame
  :: forall query output t r m
   . MonadAff m
  => Foldable t
  => H.Component query (FrameInput (Input t r)) output m
frame = mkFrame fooChart
```

## What's shared (don't reinvent)

- **`Hylograph.Components.Theme`** — `Theme` record. Fields every chart uses:
  `markFill`, `markStroke`, `markStrokeWidth`, `axisColor`, `axisTextColor`,
  `axisFontSize`, `fontFamily`, `background`, `categoricalPalette :: Array String`.
  `defaultTheme` ships a Swiss palette.
- **`Hylograph.Components.Layout`** — `type Layout = { width, height, margin }`,
  `defaultLayout`, `innerWidth`, `innerHeight`. No per-chart `Margin` or
  `Layout` types.
- **`Hylograph.Components.Axis`** — `continuousAxis` (Left, Bottom honoured)
  and `categoricalAxis` (Bottom, Left honoured). Both take the `Theme`. Both
  render at local (0,0); the caller wraps in a Group with a transform to
  place them.
- **`Hylograph.Components.Series`** — `distinctSeries`, `groupBySeries`,
  `seriesColor`. Use these for every chart that supports multi-series.
- **`Hylograph.Components.Frame`** — `mkFrame :: (input -> Tree) -> H.Component _ (FrameInput input) _ _`.
  One source of truth for Halogen lifecycle. Every chart's `frame` is **one
  line**: `frame = mkFrame fooChart`.

## Encoding channels

Required in every `Encoding r`:
- `key :: Record r -> String` — identity for coordinated-hover.
- `tooltip :: Record r -> String` — content shown on hover.

Required if the chart supports multi-series (all cartesian charts do; PieChart
opts out by design):
- `series :: Record r -> String` — defaults to `\_ -> ""` in the smart
  constructor. Single-series is a degenerate case of multi-series.

Chart-specific projections (x/y, category/value, radius, …) as appropriate.

## Config fields (minimum)

- `layout :: Layout`
- `encoding :: Encoding r`
- `highlightGroup :: Maybe String` — coordinated-hover group. Multiple charts
  sharing a non-empty group coordinate on hover.
- Chart-specific knobs (stacking, innerRadius, showPoints, etc.).

No `colors :: Array String` field per chart. Palettes come from
`theme.categoricalPalette`.

## Rendering rules

- **Pure.** `Input → Tree`. No `Effect`, no `IO`. Rendering to the DOM is the
  `Frame`'s job (it calls `rerender` internally).
- **Foldable.** `rows = Array.fromFoldable input.dataset`. Every chart
  accepts any `Foldable t`.
- **Scales.** Use `Hylograph.Scale` (`linear # domain [...] # range [...]`,
  `applyScale`, `ticks`). Don't hand-roll scale arithmetic.
- **Marks.** `elem <ElementType> [attrs] children` where `ElementType` comes
  from `Hylograph.Internal.Element.Types`.
- **Attributes.** `staticStr` / `staticNum` when the value doesn't depend on
  the datum; `thunkedStr` / `thunkedNum` when it does (most positional attrs).
- **Behaviours.**
  ```purescript
  withBehaviors
    [ onCoordinatedHighlightWithTooltip
        { identify: enc.key row
        , classify: \hovered -> if hovered == enc.key row then Primary else Dimmed
        , group: cfg.highlightGroup
        , tooltip: Just { content: enc.tooltip row, showWhen: OnHover, borderColor: Nothing }
        }
    ] $ elem Rect [...] []
  ```
- **Colour.** Single-series: `theme.markFill`. Multi-series:
  `seriesColor theme.categoricalPalette theme.markFill seriesIdx`, where
  `seriesIdx = fromMaybe 0 (Array.findIndex (_ == enc.series row) seriesNames)`.
  For continuous colour (scatter and friends), use `Maybe ColorBy` pattern —
  see `ScatterPlot.purs`.

## What NOT to do

- **Don't create per-preset Halogen wrappers.** Use `mkFrame`. Every `frame` is
  one line.
- **Don't add vendor-named modules** (StackedBarChart, DonutChart, AreaChart,
  GroupedBarChart, Normalized100BarChart …). These are Config variants of
  existing primitives, not new modules. A new module only when the mark type
  itself is genuinely new (a new HATS geometry — Heatmap's cells, Sankey's
  flow paths, Treemap's recursive rectangles).
- **Don't add `colors :: Array String` to a Config.** Palette is in Theme.
- **Don't define local `Margin` or `Layout` types.** Import from Layout.
- **Don't hand-roll axis rendering.** Use Axis module.
- **Don't branch single-series vs multi-series.** Let `groupBySeries` with
  `\_ -> ""` give you one group. One code path.

## Distillation licence

If the Hylograph upstream
(`hylograph-libs/purescript-hylograph-selection/src/Hylograph/{Shape,Scale,…}/`)
is missing a primitive that would make your component thin, **add it
upstream** rather than papering over the gap in the component. This is
explicitly licensed. The test: if your component is doing coordinate geometry
a user wouldn't want to reason about, it probably belongs in `Shape`.

## Reference implementations

- `ScatterPlot.purs` — simplest. Continuous × continuous, circle marks,
  multi-series via colour, optional continuous-colour `ColorBy`.
- `LinePlot.purs` — multi-mark (Path + Circles), `Maybe AreaFill` knob
  demonstrating the taxonomy principle (no AreaChart module exists).
- `BarChart.purs` — most complex. `Orientation`, `StackMode`, cross/along
  coordinate abstraction, categorical axis on variable side.
- `PieChart.purs` — non-cartesian. Uses `Hylograph.Shape.Pie.pieWithConfig`
  and `Hylograph.Shape.Arc.arcPath`. Single-series by design (no `series`
  field in `Encoding`).

## Demo wiring

**Don't edit `Demo/Main.purs` directly.** Create `Demo/FooChart.purs`
exporting:

```purescript
module Demo.FooChart (sampleData, inputs, htmlBlocks) where

-- sample dataset
sampleData :: Array { ... }
sampleData = [...]

-- one or more FrameInputs, exported individually
fooInput :: FrameInput (FooChart.Input Array { ... })

-- the HTML to display them; returns a list of HH nodes the driver splices in
htmlBlocks :: forall m. Array (H.ComponentHTML Void Slots m)
htmlBlocks = [...]
```

The driver agent will splice these into `Demo/Main.purs`.

## Building

From `purescript-hylograph-libs/purescript-hylograph-demos/`:

```
spago build -p hylograph-demo-components
spago bundle -p hylograph-demo-components   # writes components/public/bundle.js
```

The demo is served via `python3 -m http.server 8777` from
`components/public/`. Reload the browser after a rebundle.
