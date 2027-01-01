# 0023. Param and data class choose how a network is built; the setter chooses how it is kept

- **Status:** Proposed
- **Date:** 2026-12-28
- **Supersedes:** part of 0004 (`"auto"` resolves to parquet when a `backend` is supplied)
- **Superseded by:** —

## Context

Two things are meant to decide how a verb runs and what it returns: dispatch on
the param (the task) and the data class (the substrate), and settings of the
data. Data already on disk follows this on its own, since a store dispatches to
methods that return stores.

A network breaks the pattern. Its input, coordinates or an embedding, is in
memory even in a disk-backed project, because neither has a disk class yet, so
nothing about it says the network belongs on disk. adr/0004 filled the gap with
a `backend` argument on `createNetwork(<matrix>)`, and `output = "auto"` on the
params to follow it. No other verb takes a backend and nothing in the suite
passed one.

The output is of the same order as the input: edges grow with cells x k where
the embedding grows with cells x dimensions. If the input fits in memory, so
does the network, and it can wait to be written until it is set.

## Decision

A verb chooses its method and the form of its result from the param and the data
class. In-memory data gives an in-memory result. `createNetwork()` takes no
`backend`, and a param's `output` is `"data.table"` (default), `"igraph"` or
`"parquet"`: the edge table is what the builders make, so the default returns it
without converting.

The setters decide the form a network is kept in, because only there is the
object, and so its source, known (`.net_keep_as()`):

- with a source, the edge table is written by `sourceWrite()`, which dispatches
  on the source's class, so a source controls its own layout and registration;
- without one, it becomes an `igraph`, the in-memory form of adr/0004;
- a store is kept as it is, and adopted on save if it is from elsewhere.

`setNearestNetwork()`, `setSpatialNetwork()` on a `giotto`, and
`setSpatialNetwork()` on a `giottoMulti` for a network over a shared frame all
follow this. A sample's network is set in the sample, so it goes to the sample's
source. `createNetwork()` builds it in the sample's own IDs: the locations are
read through the multi, for its subset and space, but without the `sample::`
prefix. A network that does carry one, such as one read from the multi and
written back, is converted first and then renamed, so only an `igraph` or a store
ever is.

## Consequences

- On an object with a source no `igraph` is built, and the network lands in the
  project and is registered when set, wherever the artifact dump points.
- An `igraph` and a disk store remain the only forms a network has in an object.
  The edge table is a bridge between being built and being set, and nothing but
  the conversion has to read it: a network returned as a subobject holds an
  `igraph`.
- An edge table does not say whether its edges have a direction, so the builders
  record it in the table's `"directed"` attribute. A table without one is read
  as undirected.
- The whole edge table is in memory before it is written. A builder that writes
  as it goes is separate work.
- A substrate too large for memory needs a disk class of its own (an embedding
  store, stored spatial locations). Dispatch on that class is then how a network
  comes to be built on disk, not a new argument.

## Alternatives considered

- **Pass the source down as `backend`** — made `createNetwork()` the one verb
  whose subobject methods know about projects.
- **The object-level method asks for `"parquet"` when the object has a source**
  — saves the same `igraph`, but puts the source in the verb's choice of output,
  and writes to the artifact dump, so where the network lands depends on a
  setting the user has to have made.
- **Dispatch on the source as a third argument** — the source does not change
  how a network is built, only where it is kept, which `sourceWrite()` already
  dispatches on.
- **Default to `"igraph"`** — converts for every caller, including the setters
  that would convert it back to write it.

## References

- `R/NN_network.R`: `.finalize_network()`, `.net_keep_as()`.
- `R/slot_accessors.R`: `setNearestNetwork()`, `setSpatialNetwork()`;
  `R/gmulti.R`: `setSpatialNetwork(<giottoMulti>)`.
- adr/0002 (setters write through), adr/0004, adr/0009, adr/0015.
