# Proposal: `hylograph-layout-components` (sibling library)

> **Status: no longer a proposal.** The package exists at
> `purescript-hylograph-layout-components`, with Sankey as its reference
> implementation and a demo at `purescript-hylograph-demos/layout-components/`.
> The live roadmap and the corrections to what follows are in that repo's
> `docs/ROADMAP.md` and `AUTHORING.md`; this file is kept as the record of
> what was proposed, and of the three things the build settled:
>
> - The `Foldable t => t (Record r)` contract did **not** need to relax for
>   Sankey — one row is one link, which is genuinely flat. It will need to
>   relax for the hierarchy charts, and that is a per-chart decision.
> - ParallelCoordinates and Radar stay in `hylograph-components`. Revisited as
>   the file suggested: neither has a layout dependency.
> - Treemap stays here too. Taking on `hylograph-layout` for the flat-data
>   case would be a bad trade.

Sibling to `hylograph-components`. Holds chart primitives whose geometry
is computed by a `hylograph-layout` algorithm rather than hand-packed from
basic HATS elements.

## Scope boundary

In `hylograph-components` (this library):
- Geometry expressible from `elem Rect/Circle/Line/Path/Text/Group` plus
  trivial math (cross/along, domain scaling, local squarify).
- `Hylograph.Shape` helpers (Pie, Arc) are fair game — they're still
  single-chart geometry.

In `hylograph-layout-components` (the proposed sibling):
- Any chart whose positions come from a `DataViz.Layout.*` algorithm.
- Any chart backed by `hylograph-simulation` (force-directed networks).

## Inventory — layout primitives available upstream

Confirmed by `find src -name '*.purs'` in `purescript-hylograph-layout`:

| Chart preset | Layout primitive | Notes |
|---|---|---|
| `Sankey` | `DataViz.Layout.Sankey.Compute` | Has Types, Path, CSV adapter. Complete. |
| `ChordDiagram` | `DataViz.Layout.Chord` | Has Layout + Types. |
| `Treemap` (hierarchical) | `DataViz.Layout.Hierarchy.Treemap` | Supersedes the flat squarify in this library when the user has a tree. |
| `Sunburst` | `DataViz.Layout.Hierarchy.Partition` | Hierarchical concentric arcs. Pairs with `Hylograph.Shape.Arc`. |
| `BubblePack` | `DataViz.Layout.Hierarchy.Pack` | Hierarchical circle packing. |
| `Dendrogram` / `TreeChart` | `DataViz.Layout.Hierarchy.Tree` + `Cluster` | Two layout variants (fixed vs equal-leaves). |
| `RadialCluster` | `DataViz.Layout.Hierarchy.EdgeBundle.RadialCluster` | Circular hierarchy with edge bundling. |
| `AdjacencyMatrix` | `DataViz.Layout.Adjacency.Layout` | Matrix view of graph edges. |
| `StateDiagram` | `DataViz.Layout.StateMachine.Layout` | Directed state graph. |
| `Network` / `ForceGraph` | `hylograph-simulation` | Already used by `hylograph-guide` showcase. |
| `ParallelCoordinates` | (probably synthesizable from basics — reconsider scope) | Multiple axes + lines. No strict layout dep. Could actually stay in `hylograph-components`. |
| `Radar` | (no specific layout dep — polar math) | Same: candidate for `hylograph-components` instead. |

Note: ParallelCoordinates and Radar might not need the sibling library at all
— they're just polar-math / multi-axis variants. Revisit when we get there.

## Package structure

Mirror `hylograph-components` exactly:

```
purescript-hylograph-layout-components/
  AUTHORING.md              # pointer to the main AUTHORING.md + sibling-specific addenda
  spago.yaml                # deps: hylograph-components, hylograph-layout, hylograph-selection, hylograph-simulation (optional)
  src/Hylograph/LayoutComponents/
    Sankey.purs
    ChordDiagram.purs
    Sunburst.purs
    Dendrogram.purs
    BubblePack.purs
    Network.purs           # force-directed; imports hylograph-simulation
    AdjacencyMatrix.purs
    StateDiagram.purs
    RadialCluster.purs
    ...
```

Demo counterpart lives in `purescript-hylograph-demos/layout-components/`
mirroring `purescript-hylograph-demos/components/`.

## Architectural reuse

Everything in `Hylograph.Components.{Theme, Layout, Axis, Series, Frame}` is
shared unchanged. The authoring template is the same: `Config`, `Encoding r`,
`Input t r`, `config` smart-constructor, pure render → `Tree`, `frame =
mkFrame <render>`.

The only differences:
- Imports add `DataViz.Layout.*` for the specific layout algorithm.
- Encoding channels reflect layout inputs (source/target/value for Sankey,
  parent/child for hierarchy charts, etc.) rather than x/y.
- `AUTHORING.md` in the sibling repo points at this library's `AUTHORING.md`
  and adds a short section on layout-driven encoding shapes.

## Migration candidates

- `Hylograph.Components.Treemap` (flat squarify) could be **rewritten** to
  delegate to `DataViz.Layout.Hierarchy.Treemap` — or kept here if the
  flat-data case is judged simple enough to avoid the dep on `hylograph-layout`.
  Decide when the sibling library lands.

## Kickoff session plan — done

All six steps completed. Sankey was the right choice: its source/target/value
shape did stress the Encoding pattern, and the answer was that the pattern
holds unchanged.

One thing the plan did not anticipate: `hylograph-components` itself needs no
path pin from the sibling. Package set 80.8.0 carries it at 0.1.0, so the
sibling depends on the *published* parent, and only `hylograph-layout` and
`hylograph-graph` are pinned — and only until those two are republished.

Second session onward: agent-author the rest of the presets in parallel
(same pattern as Heatmap/BoxPlot/Treemap agents for this library). The
layout primitives do the hard work; each component becomes thin.

## Open questions

- **Package naming.** `hylograph-layout-components` is fine but long. Maybe
  `hylograph-compositions` or `hylograph-layout-charts`. Bikeshed on first
  commit.
- **Simulation-dependent charts.** `Network` / force-directed graph needs
  imperative simulation. Our current Frame pattern works for one-shot
  `Tree` renders; animated force layouts need the `simulation-halogen`
  emitter pattern (see `purescript-hylograph-demos/sigil-hats`). Might need
  a `Frame.mkSimulationFrame` variant — or that's `Network.frame`'s own
  business.
- **Hierarchical data shape.** Most hierarchy charts want `Tree a` input,
  not `Foldable t => t (Record r)`. The `Foldable` contract may need to
  relax to "data shape the chart declares" per chart. Worth thinking
  through before writing Sunburst.
