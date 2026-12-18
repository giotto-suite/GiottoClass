# 0017. Subobjects keep their IDs as names; a central ID registry was rejected

- **Status:** Rejected
- **Date:** 2026-12-17
- **Supersedes:** —
- **Superseded by:** —

## Context

A giotto object names its cells in every subobject: expression matrices,
metadata, spatial locations, reductions, networks and polygons. A proposal
kept each spatial unit's and feature type's IDs once, in an append-only
registry (the idreg package), with each subobject holding the registry key and
an integer map while its payload held positions only. Expected gains were
memory, saved size, faster lookups, and namespaces and renames that rewrite
nothing.

It was built behind an option on branches `feat/idreg` (GiottoClass,
GiottoDisk, Giotto) and measured before going further.

## Decision

Subobjects keep their IDs as names in their payloads. `remapIDs()` namespaces
a subobject's cell IDs and renames cell or feature IDs across a giotto object
by rewriting them. Disk-backed data whose IDs are in its files applies the
namespace or rename as it is read. Expression and edge stores keep their IDs
in memory and are rewritten like in-memory data.

## Consequences

Measured on a 500k-cell object with five subobjects naming its cells:

- **Memory:** R keeps one copy of each string per session, so another
  subobject's copy of the IDs costs only its pointer array (4 MB), against
  2 MB for a map. The best case after fixes was about 8% less memory; as
  built it was 12% more.
- **Saved size:** a copy of the IDs is about 3 MB of the RDS against 1 MB for
  a map. The payloads dominate (the PCA alone was 118 MB), so the best case
  was about 9% smaller.
- **Lookups:** matching 10^7 IDs by integer took 0.40 s, by string 0.62 s.
  duckdb filters ran at the same speed on string and integer keys.
- **Renames:** the one-step rename across an object needs no registry; it
  rewrites each subobject's names.
- **Costs found:** a holder's payload and map line up by position, so a
  payload sorted or written back without names would misalign silently (the
  failure mode of positional layouts this design was meant to avoid);
  `x[]` on metadata became a copy, breaking edits by reference; in-memory
  objects resolved names only after `updateGiottoObject()`.

Analysis time is spent in matrix and graph operations, not ID lookups, and
names keep Giotto's guarantee that IDs cannot be scrambled.

## Alternatives considered

- **Registry codes in polygon, point and overlap files** — the one place
  integers measurably win: on a 170k-cell Xenium project (487M overlaps, 72M
  points), arrow filters about 3x faster, points read into R 10-15x faster and
  duckdb overlap aggregation 6x faster; duckdb filters unchanged and disk
  1-3% smaller, since parquet already dictionary-encodes strings. The win is
  feature IDs repeated across many rows, which a store-local integer column
  with a feature table gets without a registry.
- **Integer codes as matrix dimnames** — Matrix keeps integer `@Dimnames`
  through most operations but outside its contract; `cbind()` errors, and
  conversions turn codes into strings indistinguishable from numeric cell
  IDs.

## References

- Branches `feat/idreg` in GiottoClass, GiottoDisk and Giotto (archived).
- drieslab/idreg.
