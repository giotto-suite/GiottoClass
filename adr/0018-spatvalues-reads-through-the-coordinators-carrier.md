# 0018. `spatValues()` reads through the coordinator's carrier; units join on shared IDs

- **Status:** Proposed
- **Date:** 2026-12-18
- **Supersedes:** —
- **Superseded by:** —

## Context

GiottoVisuals' plot specs hand their data to engines outside R (fastplotR's
Rust renderer) as Arrow streams. What such an engine needs at scale is the
polygon geometry of the cells it draws, joined with the per-cell values a plot
colours by. `spatValues()` read values only, always into a `data.table`, and
never read geometry.

On a disk-backed project (Atera, 170k cells) spatial locations and cell
metadata are in memory; expression, polygons and points are stores. Lazy
output for values alone therefore saves nothing; it does once geometry, the
large part, is readable.

A disk-backed polygon store holds its geometry in on-disk coordinates, with a
space's transforms pending in `@post_ops`. Its `"query"` output stays in those
coordinates (GiottoDisk#209); its `"duckdb"` and `"sedona"` outputs apply the
transform with `ST_Affine`.

`spatValues()` refused key lists across spatial units, because cell IDs are
not shared in general. Cells and nuclei, and z-layers, do share them (the
vizgen mini's z0 and z1 share 497 of 498), and drawing one unit's outlines
coloured by another's values is a common plot.

## Decision

`"geom"` names a polygon's geometry in polygon info, read as WKB in the frame
of `space`. `spatValues()` reads into a carrier that `valuesCarrier()` picks
from the object's view coordinator: a `data.table` for an object held in
memory, whatever `output` asks; GiottoDisk's lazy queries for a backed one.
A list of keys may span units: each unit's keys are full-joined, the units are
joined by `unit_join`, at least half of the smaller unit's IDs must match, and
a view resolves on one unit and narrows the rest.

## Consequences

- The carrier is chosen where the coordinator is, so value reads and view
  resolution agree on whether an object is backed, and no code in
  `spatValues()` branches on storage.
- Geometry with a pending transform is correct only on `"duckdb"` and
  `"sedona"`. The arrow carrier has to refuse it.
- A view recorded on one unit narrows the others by ID, which is only sound
  because the overlap check passed. A view's own unit wins over `unit_join`
  as the unit it resolves on.
- Revisit `output` when metadata and locations move to disk (10M+ cells):
  the carrier then carries all of a plot's data, not only its geometry.

## Alternatives considered

- **A separate geometry stream generic beside `spatValues()`** — duplicates
  the view, space and key handling `spatValues()` already has, and the join
  with the values would live in every caller.
- **An `output` option read inside `spatValues()`** — hidden state in a
  getter; the caller (GiottoVisuals) reads its own option and passes `output`.
- **A `join` argument applying within a unit too** — a unit's contents are
  one set of cells, so full is the only meaningful join there.
- **Keys named to pick the join's rows** — unnecessary once each unit's keys
  are joined first: a unit name is unambiguous.
- **`wk::wkb` for in-memory geometry** — terra writes the WKB the stores hold,
  with no new dependency.

## References

- `R/methods-valuesCarrier.R`, `spatValues()` and `.sv_key_list()` in
  `R/slot_accessors.R`.
- GiottoDisk#209 (pending-transform output rule).
- GiottoVisuals `vignettes/articles/design.Rmd`, Plot Spec.
