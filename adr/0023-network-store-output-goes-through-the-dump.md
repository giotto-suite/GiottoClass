# 0023. A network's store output goes through the artifact dump; a param's `output` defaults to `igraph`

- **Status:** Proposed
- **Date:** 2026-12-28
- **Supersedes:** part of 0004 (`"auto"` resolves to parquet when a `backend` is supplied)
- **Superseded by:** —

## Context

adr/0004 gave each network param an `output` of `"auto"`, `"data.table"`,
`"igraph"` or `"parquet"`, and gave `createNetwork()` on a matrix a `backend`
argument. `"auto"` meant parquet written through `sourceWrite()` into that
backend, and a `data.table` otherwise.

No other verb takes a backend. A store-producing method on a subobject writes to
the artifact dump (`overlapToMatrix()`, `calculateOverlap()` and the streaming
methods all default to `.dump_tempfile()`). A user who wants that output in the
project points the dump at it with `GiottoDisk::setArtifactDumpDir(gsrc)`, and
the store is adopted when the object is saved. Nothing in the suite passed
`backend` to `createNetwork()`: the object-level method (adr/0015) is the only
path the package uses, and it sets the param's `output` itself.

Without a backend, `"auto"` named nothing but `"data.table"`, while
`createNetwork(<matrix>, type =)` defaults to an `igraph` (`as.igraph = TRUE`).
The same request returned two classes depending on whether a param was built.

## Decision

`createNetwork()` takes no `backend`. `output = "parquet"` writes a
`parquetEdgeStore` to the artifact dump, like any other store output. The
object-level method asks for `"parquet"` when the object keeping the network
has a source, and for `"igraph"` otherwise.

A network param's `output` is `"igraph"`, `"data.table"` or `"parquet"`, and
defaults to `"igraph"`, the form adr/0004 stores in `@network`.

## Consequences

- One rule places store output for every verb: the dump. Whether it lands in a
  project depends on where the dump points, not on an argument a verb threads
  through.
- A network built on a sourced object is never held as an `igraph`. The full
  edge table is still built in memory before it is written, so this saves the
  `igraph` conversion only. A builder that writes as it goes is separate work.
- A direct caller of `createNetwork()` on a matrix or subobject that wants
  edges asks for `output = "data.table"`.
- A dump left at `tempdir()` holds the store until the save adopts it into the
  project, which is a move rather than a registration.

## Alternatives considered

- **Pass the object's source down as `backend`** — tried first (#561 before
  rework). It wrote straight into the project, but made `createNetwork()` the
  one verb whose subobject methods know about projects, and duplicated what the
  dump already does.
- **Keep `"auto"` as an alias for `"data.table"`** — a name that chooses
  nothing, with a default that disagrees with the param-less form.
- **Default to `"data.table"`** — cheapest, but not what a network is in the
  object model, and not what the param-less form returns.

## References

- `R/NN_network.R`: `.finalize_network()`, `.net_param_for()`, the network
  param constructors.
- adr/0004, *Decision*; adr/0015.
- GiottoDisk `R/utils.R`: `.dump_tempfile()`, `setArtifactDumpDir()`.
