# 0015. `createNetwork()` on an object builds in a frame and writes; object verbs choose with `output`

- **Status:** Proposed
- **Date:** 2026-12-15
- **Supersedes:** —
- **Superseded by:** —

## Context

After adr/0013 and adr/0014, `createNetwork(<gAny>, param)` read its input with
`key =` and returned the network. Nothing on it knew about frames, so on a
`giottoMulti` a network over spatial locations was refused with a pointer to
`createSpatialNetwork()` (GiottoClass #527). The frame logic lived in that
wrapper: `.csn_multi()` and `.csn_combined()` sized the job by the space
(adr/0006), built per sample or across a `combinedSpace`, and wrote each result
where it belongs. `createNearestNetwork()` held its own copy of the reduction
path: the shared kNN search behind an sNN, the kept kNN, the `nn_input` record,
and the legacy expression input. So the wrappers, not the verb, did the work,
and `createNetwork()`'s own `space =` was a soft-deprecated input selector
(`"expression"` / `"spatial"`) that never reached a release and had no callers.

Object-level verbs also disagreed on how to return. `processData` and
`clusterData` write by default, `analyzeData` returns by default, and
`createNetwork`, HMRF and spatial smoothing never wrote. The switch was
`return_gobject` in some places and `output = "gobject"` in others.

## Decision

- `createNetwork(<gAny>, networkParam)` is the one network builder on an
  object. `key` picks the input, as in adr/0013: spatial locations, a
  reduction or an expression matrix. A slot name alone takes that slot's
  default.
- `space =` is a coordinate frame, as on every reader. It applies only to
  spatial input and is refused otherwise. The old selector meaning is gone.
- For spatial input the space sizes the job inside the method (adr/0006). On a
  `giotto` it is one network in the object's frame or `space`. On a multi a
  `combinedSpace` gives one network across its members, written to the multi.
  Otherwise each sample's network is built in its own frame and written into
  the sample with `setSpatialNetwork(sample =)`. Both read the locations
  through the multi, so a network covers only the cells the frozen subset
  keeps, as the multi's other results do.
- The method writes and returns the object by default. `output =` chooses:
  `"gobject"`, or the network as a `spatialNetworkObj` / `nnNetObj`, `igraph`
  or `data.table`. A returned multi network merges per-sample networks
  (adr/0014). The object-level `output` takes precedence over the param's
  own `output`, which applies when a matrix or subobject is given directly.
- `createSpatialNetwork()`, `createSpatialKNNnetwork()`,
  `createSpatialDelaunayNetwork()` and `createNearestNetwork()` map their
  arguments onto it. Their `return_gobject` is deprecated for `output`.
- Object-level verb methods choose between writing and returning with
  `output`. `"gobject"` writes, and the format the slot fixes then needs no
  further choice. `processData`, `clusterData` and `createNetwork` default to
  `"gobject"`. `analyzeData` defaults to its table.

## Consequences

- Building a spatial network on a multi no longer needs the wrapper, and its
  per-sample writes go through the managed sample write (adr/0009): the
  cell-set check, the mapping and the history.
- A per-sample network built after a subset is stored in the sample but
  covers only the surviving cells, so the raw child (`mg[[s]]`) may hold a
  network over fewer cells than it has. Centroids are not narrowed this way:
  they are the sample's own locations, written for all its cells, and are
  usually built before any subset.
- `setSpatialNetwork()` on a multi takes `sample =` for a sample's own
  network. Without it the write is to the multi, where a `combinedSpace`
  network lives.
- `createNetwork(<giotto>)` returned the network before and writes now. Every
  caller in the suite passed a matrix, so only GiottoClass's own tests
  changed.
- A spatial network's `@parameters` records the param's settings, the
  dimensions and the frame. `@method` keeps the backend spelling the wrappers
  stored.
- History (`update_giotto_params()`) is still recorded by the wrappers. The
  S4 method's frames break the call capture it relies on, as for label
  proportions.
- Giotto's `processData(<gAny>)` still has `return_gobject`, to be moved to
  `output` there.

## Alternatives considered

- **Split the verb into a spatial one and a reduction one.** That repeats the
  same params and algorithms over two inputs, the slot-specific copy adr/0013
  retires. Whether the input has a frame is already said by `key` and `space`.
- **A separate argument for the input kind (`frame =`, `data =`).** It
  duplicates `key` and can disagree with it. `frame` would also overload the
  word for a coordinate system.
- **Keep `return_gobject`.** It avoids a name clash with the param's `output`,
  but lets a caller combine writing with a format that writing ignores. One
  argument says that writing is one of the outputs.
- **Keep the frame logic in `createSpatialNetwork()`.** The verb then cannot
  build on a multi, and the wrapper is the real implementation.

## References

- adr/0006, adr/0009, adr/0013, adr/0014.
- `R/NN_network.R`: `createNetwork(<gAny>, networkParam)`, `.net_spatial()`,
  `.net_feature_space()`.
- `R/gmulti.R`: `setSpatialNetwork(<giottoMulti>, sample =)`,
  `.gm_localize_network()`.
- `R/spatial_structures.R`: `.spatial_network_wrapper()`, `.wrapper_output()`.
