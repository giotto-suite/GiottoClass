# 0014. A `giottoMulti`'s spatial reads return one object in one frame; spatial networks merge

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

- Every read of a multi returns one object.
- Locations, polygons, points and images carry coordinates, so a read returns
  one sample's content in that sample's frame. Name the sample with
  `samples =` or `"sample::name"`. Asking for several samples is refused, not
  returned as a list.
  - A `combinedSpace` is the one shared frame: through it, locations,
    polygons and points fold their members into one object.
  - Images do not fold, so they are always one sample per read.
  - With no `samples =`, samples that the mapping skips for the handle being
    read are not counted. A multi of one sample, or a view keeping one,
    needs no selector.
- Spatial networks are read one sample or several. Several samples' networks
  merge into one `spatialNetworkObj`, a disjoint union of their graphs, and
  `output =` is honoured on every path.

## Consequences

- Putting samples' frames side by side is a loop the caller writes over
  `samples =`. It is never something a getter does silently.
- `spatValues()` is the one read that puts every sample's locations in one
  table. Each row holds one cell's own coordinates and nothing is computed
  across rows, so no frames are compared. It reads them through
  `.gm_spatlocs_by_sample()`, not the getter.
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
- Disk-backed networks of several samples are refused rather than read into
  memory. Merging them needs a lazy union edge store in GiottoDisk, like
  `unionParquetExprStore`.
- Revisit if a consumer needs several samples' coordinates in one object
  without a shared frame. The answer then is a `combinedSpace`, not a list.

## Alternatives considered

- **Keep the per-sample list.** It guards no better than a refusal, because
  the list is still a set of frames side by side. Every caller had to branch
  on its shape.
- **One sample unwrapped, several as a list.** The return type would depend on
  how many samples were asked for, so code written against one sample would
  break on two.
- **Require `samples =` but keep returning lists.** Callers would still unwrap
  a list of length one, and the refusal would buy nothing.
- **Networks as a per-sample list too, for symmetry with locations.** The
  guard has nothing to protect in a network, and merging lets a multi-sample
  analysis run once over one edge table instead of once per sample. A single
  sample's network is still reachable with `samples =`.
- **Fold every frame-bearing read regardless of space.** That removes the
  guard the list existed for.

## References

- GiottoClass #438: the earlier shape, from the 2026-11-24 decision.
- adr/0004 (networks store edges), adr/0006 (spaces size jobs), adr/0008
  (`samples =` narrows the multi's own output).
- `R/gmulti.R`: `.gm_frame_samples()`, `.gm_frame_result()`,
  `.gm_merge_networks()`.
- `R/slot_accessors.R`: `.sv_multi_spatlocs()`.
- `vignettes/articles/design_gmulti.Rmd`, *The access layer*.
