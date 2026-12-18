# 0014. A `giottoMulti`'s spatial reads return one object in one frame unless asked for a list; spatial networks merge

- **Status:** Proposed
- **Date:** 2026-12-14
- **Supersedes:** —
- **Superseded by:** —

## Context

GiottoClass #438 (2026-11-24) settled what `getSpatialLocations(mg)` returns:
IDs are always `sample::cell_ID`, and the shape follows the space. In native
frames or a `perSampleSpace` the result was a named list with one entry per
sample, and a `combinedSpace` folded its members into one object.
`getPolygonInfo()`, `getFeatureInfo()`, `getGiottoImage()` and the per-sample
path of `getSpatialNetwork()` returned the same per-sample list. The list was
there as a guard: each sample's coordinates are in its own frame, and folding
them into one table invites geometry across frames that do not share one.

A seam audit of the suite on 2026-12-09 (GiottoClass 0.8.8, Giotto and
GiottoDisk) found the list reaching code that expects one object:

- About 15 Giotto spatial functions read a network with `output =` and got
  `"sample 'a' returned more than one network, or not a spatialNetworkObj"`, or
  a list where a `data.table` was expected: cell proximity enrichment, cell-cell
  communication, `findNetworkNeighbors`, `binSpect`, the spatial
  autocorrelation and coexpression functions, `spatialSplitCluster`, HMRF,
  neighbourhood PCA, misty, cross sections and spatial motifs. On a joint
  network, `output = "networkDT"` was ignored.
- Giotto's cell-cell communication and ICF read locations as a table and got a
  list. GiottoDisk's view resolver read `sl@coordinates` off the list.
- `samples = "a"` still returned a list of length one, so a caller asking for
  one sample still had to unwrap it.

Only the error messages were affected: no caller in Giotto, GiottoVisuals,
GiottoDisk or GiottoLens used the list deliberately. GiottoVisuals' panels read
each sample through a resolved per-panel view.

A spatial network is not frame-bearing. It stores edges and nothing else
(adr/0004), and the frame guard already acts when one is built:
`createSpatialNetwork()` builds each sample in its own frame, or once over a
declared `combinedSpace` into the multi's own slot (adr/0006). Per-sample
networks read through the multi already carry `sample::` IDs, and none of
their edges cross samples.

## Decision

- Every read of a multi returns one object by default.
- Locations, polygons, points and images carry coordinates, so a read returns
  one sample's content in that sample's frame. Name the sample with
  `samples =` or `"sample::name"`. Asking for several samples is refused, not
  returned as a list.
  - A `combinedSpace` is the one shared frame: through it, locations,
    polygons and points fold their members into one object.
  - Images do not fold, so they are always one sample per read.
  - With no `samples =`, a read visits only the samples that hold the item.
    That is decided from the multi's per-sample manifest records (adr/0011),
    which list each sample's tags and read no data. A sample the mapping
    skips holds nothing, and neither does one that carries the spatial unit
    but has no such content. A subset or view that empties a sample also
    leaves it out. A multi of one sample, or a view keeping one, needs no
    selector. A sample named with `samples =` that holds nothing is an
    error naming the samples that do.
- `per_sample = TRUE` on these getters, and on `getSpatialNetwork()`,
  returns a named list with one entry per visited sample. The shape follows
  the argument, never how many samples matched. The visited samples are
  decided the same way in both modes, so the flat read and the list share
  one discovery step.
- Spatial networks are read one sample or several. Several samples' networks
  merge into one `spatialNetworkObj`, a disjoint union of their graphs, and
  `output =` is honoured on every path.

## Consequences

- Putting samples' frames side by side takes `per_sample = TRUE` or a
  `combinedSpace`. It is never something a getter does unasked.
- The old list getter skipped samples the mapping marks `NA`, but read every
  sample that carries the spatial unit, so a sample with the unit and no
  locations failed the whole read. Discovery from the manifest skips it.
- `spatValues()` is the one read that puts every sample's locations in one
  table. Each row holds one cell's own coordinates and nothing is computed
  across rows, so no frames are compared. It reads them with
  `per_sample = TRUE` and folds the list.
- A function that runs once over a merged network pools the samples. Local
  measures do not change: neighbour lists, local autocorrelation,
  coexpression and proximity counts. Statistics that compare against a pooled
  null are a different matter. A label-permutation test, global Moran's I and
  contingency tables all mix sample composition into the null. Those should
  stratify by sample, using the ID prefix, or run per sample.
- Distances and weights in a merged network keep each sample's units.
- `annotateSpatialNetwork(coordinates = TRUE)` on a multi reads locations
  through the getter, so it needs one sample or a `combinedSpace`.
- A merged network keeps the first sample's `@parameters`. Its `outputObj`,
  `cellShapeObj` and cross sections are dropped, since each is per sample, and
  `output = "outputObj"` needs one sample.
- Disk-backed networks of several samples merge on disk: their class
  combines them through `rbind2()` (GiottoDisk's lazy union edge store, like
  `unionParquetExprStore`), and none is read into memory. A class with no such
  method, or in-memory and disk-backed networks mixed, is refused. Their
  stacked edge table is always allowed, since reading a table already
  materializes it.
- A merged graph is rebuilt on every read; it is not cached. Measured at 8
  samples of 200k cells (4.8M edges) a merged `spatialNetworkObj` read takes
  seconds, almost all of it building the graph, while the stacked edge table
  takes well under one. A cache would double the memory (255 MB there) and go
  stale on every per-sample network write.
- Revisit if a consumer needs several samples' coordinates in one object
  without a shared frame. The answer then is a `combinedSpace`, not a list.

## Alternatives considered

- **Keep the per-sample list as the default.** It guards no better than a
  refusal, because the list is still a set of frames side by side, and every
  caller had to branch on its shape. It survives as `per_sample = TRUE`.
- **One sample unwrapped, several as a list.** The return type would depend on
  how many samples were asked for, so code written against one sample would
  break on two.
- **Require `samples =` but keep returning lists.** Callers would still unwrap
  a list of length one, and the refusal would buy nothing.
- **A separate helper that lists or maps over the samples a read would
  visit.** Reading every sample in its own frame would cost the caller a
  second function and the same bookkeeping the old list getter did for it.
  A parameter on the getter keeps one discovery step and one place to look.
- **Discover samples from `@mapping` alone, as the old list getter did.** The
  mapping is per spatial unit, not per slot, so it cannot tell a sample with
  no locations from one with them.
- **Networks as a per-sample list too, for symmetry with locations.** The
  guard has nothing to protect in a network, and merging lets a multi-sample
  analysis run once over one edge table instead of once per sample. A single
  sample's network is still reachable with `samples =`, and each sample's
  own with `per_sample = TRUE`.
- **Fold every frame-bearing read regardless of space.** That removes the
  guard the list existed for.

## References

- GiottoClass #438: the earlier shape, from the 2026-11-24 decision.
- adr/0004 (networks store edges), adr/0006 (spaces size jobs), adr/0008
  (`samples =` narrows the multi's own output).
- `R/gmulti.R`: `.gm_holding_samples()`, `.gm_spatial_samples()`,
  `.gm_spatial_result()`, `.gm_merge_networks()`.
- `R/slot_accessors.R`: `.SV_MULTI_FOLD`.
- `R/manifest.R`: `.gm_manifest_sample()`, the per-sample records both read
  modes use.
- `vignettes/articles/design_gmulti.Rmd`, *The access layer*.
