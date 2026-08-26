# Future sessions — backlog for `hylograph-components`

Living list. Add, remove, reorder freely. Organised by category. Each entry
is a candidate session or sub-session; most are small enough to fit in an
hour or two.

## A. Honest gaps in what we shipped

Things that should arguably exist before declaring "basics covered."

- **A1. `Legend` component.** *Shipped 2026-04-22.* Standalone preset
  (`Hylograph.Components.Legend`) with same Config/Input/Frame shape as
  the charts. `SwatchShape = SwatchSquare | SwatchCircle | SwatchLine
  LineStyle`; `LineStyle = Solid | Dashed | Dotted | CustomDash String`.
  Convenience `fromSeries` / `fromLineSeries` build items from a dataset +
  series projection so colours line up with the paired chart.
  Remaining work split out:
  - Inline variant: a `Tree`-returning function (no SVG wrapper, no
    Layout) that a chart can place inside its own SVG rather than in a
    sibling Frame. Shared internals; thin signature.
  - Hover coordination between legend entry and chart series — belongs
    with C1, needs a series-level hover group chart marks don't emit yet.
  - Legend entry click-to-toggle-series — also C1 territory.
- **A2. `Histogram`.** *Shipped 2026-04-22.* Went with option (a): no
  Histogram module. `Hylograph.Components.Binning` provides `equalWidth`
  (classic) and `equalCount` (quantile) as pure `Int -> Array Number ->
  Array Bin` functions; callers feed the binned rows into `BarChart` with
  `barPadding = 0.0`. One honest limitation: BarChart's x-axis is
  categorical, so on-screen bar widths are uniform even for
  variable-width `equalCount` bins. True continuous-x BarChart is
  flagged as the follow-up (ties to A3 + B2).
- **A3. Axis polish.** Current `Axis.continuousAxis` hand-generates ticks
  via `Hylograph.Scale.ticks` and formats with `show`. Gaps:
  - Log / pow scale support (`Hylograph.Scale.Pure.log` / `.pow` exist).
  - Time/date tick generation and formatting.
  - Customisable tick formatter on the Config (partly there — `format ::
    Number -> String` — but not surfaced on the chart Configs that wrap
    `Axis`).
  - Top / Right axis sides (currently stubbed to `empty`).
  - Horizontal tick-label rotation for long category names.
- **A4. Annotations.** *Shipped 2026-04-22 (ScatterPlot + LinePlot).*
  `Hylograph.Components.Annotation` with `data Annotation = HLine _ |
  VLine _ | HBand _ | VBand _ | Callout _` and smart constructors
  (`hline`, `vline`, `hband`, `vband`, `callout`). Charts with continuous
  x+y grew an `annotations :: Array Annotation` Config field and thread
  their scales through `renderAnnotations`. Layer order: axes → bands
  → lines → marks → labels (labels last so they stay readable). Also
  factored `LineStyle` out of Legend into `Hylograph.Components.LineStyle`
  so Annotation reuses it for dash patterns. **Follow-up:** extend to
  BarChart / Heatmap — needs a different `ChartContext` since their x
  (and sometimes y) is categorical. Separate ADT variant `CategoryLine`
  / `CategoryBand` keyed by category name rather than Number is the
  likely shape. Also: label-placement is naive — overlapping annotations
  (HLine inside HBand) produce overlapping labels; a `labelOffset` or
  explicit anchor/side field on each spec would fix that, or per-chart
  de-overlap logic. Low priority until it bites a real user.
- **A5. BoxPlot horizontal orientation.** Stubbed now. Small session.
- **A6. Theme variants.** Dark mode, high-contrast, colourblind-friendly
  palettes (Viridis is already colourblind-safe; we should verify all
  defaults and add a `defaultDarkTheme`).

## B. Deep dives per chart

Each of these is a focused session on one primitive.

- **B1. ScatterPlot marks.** *Shipped 2026-04-22.* New module
  `Hylograph.Components.Mark` with `data MarkShape = Circle | Square |
  Triangle | Diamond | Cross | Star` and a pure `renderMark` that
  delegates to `Hylograph.Shape.Polygon` where possible. ScatterPlot's
  `Encoding` gained `shape :: Record r -> MarkShape`; `Config` gained
  `jitter :: Maybe { x, y }` seeded deterministically from `encoding.key`
  (djb2-ish hash, stable across rerenders). Legend's `SwatchShape` was
  refactored to `SwatchMark MarkShape | SwatchLine LineStyle` so legends
  share Mark's render path — swatches and chart marks stay visually
  identical. Deferred: equal-area shape sizing (radius is currently
  circumscribed-radius across all shapes), "×" mark variant (Cross is a
  plus sign), categorical x-axis (would replace the current numeric-index
  workaround in the strip-plot demo).
- **B2. BarChart labels and polish.** Value labels on bars (number text
  inside/outside each bar). Long category names with rotation. Proper
  domain-padding options (`niceDomain :: Boolean`). Log-scale value axis.
- **B3. LinePlot curves.** Curve interpolation — step (before/after),
  cardinal, monotone, basis. Missing-data handling (`NaN`? `Maybe
  Number`?). Auto-smoothing via LOESS or moving average. Horizon chart
  mode (layered min/max band).
- **B4. PieChart labels + legend integration.** Labels inside slices,
  outside with leader lines, or none. Percentage formatting in tooltip.
  Integrate with A1 Legend.
- **B5. BoxPlot advanced features.** Notched boxes (confidence intervals
  around the median). Half-box (single-side) layout for denser views.
  Individual-value strip alongside the box.
- **B6. Heatmap labels + binning.** Value text inside cells (when cell
  large enough, like Treemap). Continuous x/y via binning preprocessor
  (ties to A2).
- **B7. Treemap hierarchy.** Migrate to `DataViz.Layout.Hierarchy.Treemap`
  when the sibling library exists; rewrite input shape to `Tree a`.
  Possibly moves out of this library (see C).

## C. Cross-cutting infrastructure

- **C1. Interaction beyond hover.** Click-to-select marks. Brush (range
  selection) via `Hylograph.Brush`. Coordinated selection across multiple
  charts (currently only hover coordinates). This probably needs a new
  `Hylograph.Components.Interaction` module and lightweight shared-state
  helpers.
- **C2. Transitions.** HATS' interpreter is tick-driven; components could
  opt-in to animated transitions when Input changes. Requires reworking
  `Frame.mkFrame` to compute diffs or delegate to HATS' GUP (general
  update pattern).
- **C3. Accessibility.** ARIA labels on marks, keyboard navigation of
  hover-eligible elements, text summary alternatives (e.g., `aria-label`
  on the SVG root describing "bar chart with 4 categories").
- **C4. Export.** Download as SVG, rasterise to PNG, copy-to-clipboard.
  Mostly pure browser plumbing but worth doing once in `Frame`-ish land.
- **C5. Internationalisation.** Locale-aware number and date formatting
  in axis labels. Probably just a Theme field `formatNumber :: Number ->
  String` that defaults to `show`.
- **C6. Performance pass.** Benchmark each chart at 1k / 10k / 100k
  rows. HATS' thunked attrs should scale, but things like our
  `valueAt`/`cumulativePrior` in BarChart are O(n·m²) — fine for hundreds
  but not for tens of thousands. Introduce pre-indexing once a bottleneck
  shows up.

## D. Form-cells & Atelier integration

- **D1. Config editability metadata.** A class / codec-like mechanism so
  each Config declares "these fields are form-editable; these function
  fields want sub-cells typed as `Record r -> Number`; these are
  code-only."
- **D2. Default form rendering.** Sigil form-cells over a Config
  automatically generated from the record shape. Named Maybe handling
  (toggle + expand). Enums rendered as radio/select.
- **D3. Projection sub-cells.** The headline ask. When a form field's
  type is `Record r -> X`, open a small CodeMirror strip with `r` as
  context. Ties to D1.
- **D4. Atelier cell rendering.** New `PlaygroundValue` ctor for HATS
  Trees; Atelier frontend detects and rerenders into a per-cell div. Full
  write-up in `project_atelier_charts_integration.md` memory.

## E. Sibling library: `hylograph-layout-components`

See `docs/SIBLING-LIBRARY.md`. Key sessions:

- **E1. Scaffold + Sankey reference implementation.** *Shipped 2026-08-26.*
  Package is `purescript-hylograph-layout-components`; demo at
  `purescript-hylograph-demos/layout-components/`. Backlog for the sibling
  now lives in its own `docs/ROADMAP.md`, not here.
- **E2. Agent-author Sunburst, Chord, BubblePack, Dendrogram in parallel.**
- **E3. `Network` / force-directed graph.** Requires Simulation-aware
  Frame variant.
- **E4. AdjacencyMatrix + StateDiagram.**
- **E5. ParallelCoordinates + Radar** (might stay in this library — both
  are synthesisable from basic elements + polar math; revisit scope).

## F. Documentation & developer experience

- **F1. Gallery / cookbook.** A hylograph.net companion page with every
  chart + Config variant rendered + a code snippet. Agent-generatable
  once the library is stable.
- **F2. "Where's X in Excel?" cheatsheet.** Maps vendor chart names to
  our Configs. "StackedBarChart = `BarChart.frame` with `stacking:
  Stacked`." Directly confronts the taxonomy principle.
- **F3. API reference site.** Generated from purs doc strings. Blocked
  on Pursuit / registry publication (G2).
- **F4. Tutorial: dashboard from scratch.** Progressive example —
  single chart → multi-chart → coordinated hover → added scatter with
  continuous colour → polished Theme.
- **F5. Troubleshooting guide.** Common pitfalls: forgotten `series`
  projection, wrong domain, too many/few ticks, etc.

## G. Release & distribution

- **G1. Clean up unused fields in Theme.** `hoverStrokeColor` /
  `hoverStrokeWidth` / `dimmedOpacity` are declared but no chart uses
  them. Either wire them up or delete.
- **G2. Publish to registry.** Versioning strategy. CI. `spago publish`
  once.
- **G3. Migrate `hylograph-simulation-halogen` style.** Audit if any
  chart should use `simulation-halogen` instead of our simple Frame
  (probably none in this library; relevant for sibling).
- **G4. Monorepo CI.** Build all chart + demo packages on every commit.

## H. Upstream contributions

Things this project has learned that might belong upstream in Hylograph:

- **H1. `Hylograph.Shape.Treemap` (squarify).** Currently local in
  `Hylograph.Components.Treemap`. Promote when second consumer appears
  (e.g., sibling library's hierarchical treemap).
- **H2. `Hylograph.Stats.BoxStats`.** Percentile + box statistics.
  Currently local in `BoxPlot`. Small but could belong in a `Stats`
  module.
- **H3. `Hylograph.Scale.Band`.** Our `bandWidth` / band-index arithmetic
  is reinvented in BarChart, BoxPlot, Heatmap. D3 has a `band` scale.
  Could live in `Hylograph.Scale`.
- **H4. More axis sides.** Add Top / Right support to `categoricalAxis`
  and `continuousAxis` (currently stubbed). Lift axis rendering upstream
  if a clean general version emerges.
- **H5. `Frame` promotion.** `Hylograph.Components.Frame.mkFrame` is
  generic over any `input -> Tree`. Could live in `hylograph-selection`
  alongside `HATS.InterpreterTick.rerender`, since it's purely about the
  lifecycle, not chart-specific. Would let non-chart HATS producers
  share the Halogen wrapper.

## I. Integration — downstream consumers

- **I1. Atelier × charts.** Separate project. See memory.
- **I2. Minard.** CodeExplorer's code-cartography surface could use these
  charts for exploration panels. Evaluation question: does Minard's
  typed-element architecture benefit from our Encoding shape, or is it
  too rigid?
- **I3. Polyglot blog / hylograph-guide showcase.** Rewrite existing
  showcases (GroupedBarChart in hylograph-guide) to use this library
  instead of hand-rolled HATS. Size comparison as a validation exercise.
- **I4. ShapedSteer.** Eventually the typed-node outputs in ShapedSteer
  will want chart rendering. Our Encoding + Frame shape maps cleanly onto
  "typed node output → chart of that type."

## J. Speculative / research

- **J1. Compile-time encoding safety.** Row-typed proofs that a chart's
  Encoding matches the dataset's fields. Currently row polymorphism
  handles a lot of this, but no compile-time check that `series`
  projection's output is drawn from a *closed* set of known series names.
- **J2. Streaming data.** `Foldable t` allows any container, but what
  about charts that should update incrementally? Probably outside this
  library's scope (belongs in an analytics/observability layer).
- **J3. 3D.** Out of scope for HATS-on-SVG. Would need a different
  rendering target. Maybe `hylograph-wasm-kernel` could carry 3D.
- **J4. Narrative charts.** Scrollytelling-style chart sequences with
  transitions between states. Combines C2 (transitions) with a scroll
  driver.
