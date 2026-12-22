# 0019. Views are optimized before coordinators run them

- **Status:** Proposed
- **Date:** 2026-12-21
- **Supersedes:** —
- **Superseded by:** —

## Context

A view's crop steps were evaluated one at a time: every cell's centroid was
projected into the step's frame and tested with `spatRelate()`. On a
disk-backed object that reads all of `@coordinates` into terra before any
test, so a crop narrowed the result but not the read, and stacked crops each
paid that cost. A crop region was always recorded as WKT, which cannot hold
an infinite bound, so a crop could not leave a side open.

How fast a crop runs depends on the engine and on the region's shape,
measured on 20M centroids in parquet (16 cores): axis ranges on a spatially
sorted file 0.009 s (row-group pruning), four half-planes 0.041 s, DuckDB
`ST_Intersects(ST_Point(x, y), polygon)` 2.6 s without a bounding-box
prefilter and 0.037 s with one. DuckDB half-planes grow about 0.3 ms per
side; sedona's were slower than its spatial test from 8 sides. Those choices
belong to whoever runs the step. Knowing the final region before the read
does not.

## Decision

Reads take a view through `.read_view()`, which runs an ordered list of
rewrite rules over its steps before any coordinator sees them. The rules are
storage-agnostic and return ordinary steps, so every coordinator runs the
same steps and picks its own predicates; the recorded view is left as
written. Later rules (filters, other step types) join the same pass.

The first rule moves each crop into the native frame when its space is the
same affine for every sample, then intersects centroid crops that share a
relation into one step. A box region (numeric(4), `SpatExtent`) is recorded
as its numbers, infinite for an open side, and stays a box through an
axis-preserving affine and through intersection with other boxes.

## Consequences

- A coordinator sees one native-frame crop where there were several, with
  its final shape known: a box (ranges), a convex polygon, or anything else.
  The engine-specific lowering (half-planes, spatial predicates, pruning)
  lives with each coordinator.
- In memory the existing `spatRelate()` path already answers a box with
  vectorized comparisons, so no new in-memory code is needed.
- On a multi, a space with sample-scoped steps maps one region to a different
  native region per sample. Those crops stay as recorded, unfolded. Crops on
  a multi should later require per-sample or combined-space scoping, with an
  exported way to crop every sample in its own native frame.
- Polygon crops never fold: a cell touching A and touching B need not touch
  their overlap.
- A box is now numeric on the step. Consumers that read `step$region`
  directly must accept both forms; GiottoDisk's crop evaluation is updated
  with this.

## Alternatives considered

- **A lowering structure per step type handed to coordinators** (a crop
  "plan" of ranges and half-planes): fixes one engine format in the
  storage-agnostic layer, and needs a new structure per step type.
- **Fold at record time** — wrong: a recipe is re-resolved against the spaces
  as they are at read time.
- **Boxes as WKT with clamped bounds** — loses the open side, and every
  consumer would have to recognise a clamp.

## References

- `R/methods-view-optimize.R`; `.surviving_cell_ids()` in
  `R/methods-resolver.R`.
- GiottoDisk ADR 0021 (crop selects by centroid; culls are optimizer steps).
