# 0020. The verb generics and param families live in GiottoGenerics

- **Status:** Proposed
- **Date:** 2026-12-24
- **Supersedes:** —
- **Superseded by:** —

## Context

0003 put the five analysis verbs (plus `createNetwork()`, 0004) and their
virtual `Param` classes in GiottoClass, and #521 added families inside them
(`spatAutoCorParam`, `markersParam`, `cccParam`, `spatialDomainParam`) so that
any package could add an engine to a family. A package that adds an engine
needs only the generics and the family classes: a `setClass()` and a
`setMethod()`. Getting them from GiottoClass costs it GiottoClass's 50
recursive hard dependencies (terra, igraph, data.table, dbscan, geometry, ...).

The generics are all `function(x, param, ...)` and the families are virtual
classes with one `param = "list"` slot; none of it refers to a GiottoClass
class. Tools that list the engines of a family, such as GiottoLens offering a
step's methods from what is installed, need the same small surface.

No existing package covers it. BiocSingular (`BiocSingularParam`), bluster
(`BlusterParam`) and BiocNeighbors (`BiocNeighborParam`) each hold one family
with heavy dependencies, and a family owned elsewhere cannot grow what the
suite's engines need: HMRF and BayesSpace had to leave `BlusterParam` for
`spatialDomainParam` because they need the spatial context.

## Decision

The six verb generics, the nine family classes and their `$` / `[` accessors
move to a new package, GiottoGenerics, which imports only `methods` and
`utils`. GiottoClass imports and re-exports them, as the same objects, and
keeps its own methods, documented on `processData-methods`,
`analyzeData-methods` and `createNetwork-methods`.

## Consequences

- An engine package can depend on GiottoGenerics alone.
- `GiottoClass::reduceData()` and `contains = "reduceParam"` through
  GiottoClass keep working: the re-exported generic is the same object.
- **Packages with methods on these generics must be rebuilt.** A method
  registers in its generic's table under the generic's package; an installed
  Giotto built against GiottoClass 0.8.23 puts its methods in the
  `GiottoClass` table, which no longer exists, and `reduceData()` finds none of
  them ("multiple methods tables found"). Giotto, GiottoDisk and GiottoConnect
  raise their GiottoClass pin to 0.8.24 so that installing them together
  rebuilds them.
- One more package in the version and pin chain. Its surface should rarely
  change; a change that does is the contract changing for every engine.
- GiottoGenerics carries no methods of the generics, as GiottoClass did not
  for the families, so an engine never inherits another engine's
  implementation.
- What a method on a whole object does (returns its result or writes it back)
  is documented by the package that defines the object's class, not here.

## Alternatives considered

- **Keep them in GiottoClass** — every engine package then pulls in terra and
  the rest of GiottoClass for two classes and a generic.
- **A second package inside the GiottoClass repo** — R has no nested packages,
  so it still needs its own DESCRIPTION, version and pin; Bioconductor takes
  one package per repository root; installing from a subdirectory complicates
  `Remotes:` and CI. It saves only a second repository.
- **Extend Bioconductor families** (`BiocSingularParam`, `BlusterParam`) —
  heavy, one family each, and owned elsewhere (see Context). Methods on our
  verbs can still take their params.
- **S7 generics** — external generics would let engine packages skip the
  dependency, but every family, method and Bioconductor param in use is S4.

## References

- GiottoGenerics 0.1.0: `R/generics.R`, `R/families.R`, `R/access.R`
- `R/reexports-GiottoGenerics.R`
- 0003 (five verbs), 0004 (`createNetwork()`), GiottoClass #521 (families)
