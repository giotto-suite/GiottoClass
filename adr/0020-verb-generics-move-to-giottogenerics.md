# 0020. The verb generics, param families and param declarations live in GiottoGenerics

- **Status:** Proposed
- **Date:** 2026-12-25
- **Supersedes:** —
- **Superseded by:** —

## Context

0003 put the five analysis verbs (plus `createNetwork()`, 0004) and their
virtual `Param` classes in GiottoClass, and #521 added families inside them
(`spatAutoCorParam`, `markersParam`, `cccParam`, `spatialDomainParam`) so
that any package could add a param class to a family.

Tools now need to work with param classes they were not written for.
GiottoLens offers analysis steps from what is installed, agents build calls,
and recorded code must replay. Three things stood in the way:

- **What exists.** 55 concrete param classes are spread across GiottoClass,
  Giotto and GiottoDisk, and nothing lists them with a label or a
  description.
- **How to make one.** Family constructors choose a class from a string in a
  hard-coded `switch` (`normParam("log")`), so nothing links a class back to
  the call that makes it, and only Giotto can add a method name to its
  selectors. The per-class builders are internal and take `...`, with
  defaults set in their bodies, so a class's settings appear in no function
  signature.
- **Where it lives.** The verbs and families are extension API that end users
  rarely call, yet they sit in GiottoClass's namespace, which `library(Giotto)`
  attaches.

The generics are all `function(x, param, ...)` and the families are virtual
classes with one `param = "list"` slot; none of it refers to a GiottoClass
class.

## Decision

- **GiottoGenerics**, a new package importing only `methods` and `utils`,
  holds the six verb generics, the nine family classes and their `$` / `[`
  accessors. GiottoClass imports them for its own methods and **does not
  re-export them**; its methods are documented on `processData-methods`,
  `analyzeData-methods` and `createNetwork-methods`.
- **A param class declares itself** with a `paramInfo()` method returning
  `declareParam()`: its method name under the family's selector, a label, a
  description, its constructor and, optionally, the exported `entry` that
  reaches it and a `spec`. Declarations live in the generic's S4 method
  table, so they exist exactly while their package is loaded; the verb and
  package are looked up, never declared.
- **Constructors take every setting as an argument** and end in
  `newParam()`, which puts the arguments in the `param` list. A family can
  keep its constructors internal: the declaration hands over the function
  itself, from the declaring package's own code (no `:::`), and `entry`
  names the exported family constructor. Giotto's `normParam()` is the
  first: its `switch` became `paramFrom("normParam", method, ...,
  prefer = "Giotto")`.
- `paramFrom()` makes a param by family and method name; `"<pkg>::<method>"`
  loads that package. `paramCall()` writes the call that remakes a param,
  through its entry, with every setting. `availableParams()` lists the
  declarations of installed packages, loading each allowed package once per
  version into a cache. `validateParam()` checks a declaration, including
  settings a constructor holds but does not take as arguments.

## Consequences

- A package that adds a param class depends on GiottoGenerics for the
  contract and needs no exported constructor per class when a family
  constructor reaches it.
- Tools list param classes, read their settings from the constructor's
  arguments, and record `Giotto::normParam("log", base = 10, offset = 1)`.
- **Breaking for scripts:** `library(Giotto)` no longer attaches the verbs.
  Calls are `GiottoGenerics::reduceData()`, or GiottoGenerics is attached.
- **Packages with methods on the verbs must be rebuilt** after upgrading
  GiottoClass: a method registers in its generic's table under the generic's
  package, so an installed Giotto built against 0.8.23 finds none of its
  methods ("multiple methods tables found"). Giotto, GiottoDisk and
  GiottoConnect raise their GiottoClass pin to 0.8.24.
- A bare method name is matched only among loaded packages and in full:
  `normParam("lib")` no longer matches `"library"`.
- One more package in the version and pin chain. Its surface should rarely
  change; a change to it is a change to the contract for every package that
  adds param classes.
- What a method on a whole object does (return its result or write it back)
  is decided by GiottoClass, which defines the object.

## Alternatives considered

- **Keep everything in GiottoClass** — works the same, but leaves about 20
  contributor-only functions in what `library(Giotto)` attaches, and every
  suite package would be loaded to find declarations.
- **Re-export from GiottoClass** — keeps old calls working, but keeps the
  extension API in the user namespace, which is the reason for the move.
- **A second package inside the GiottoClass repository** — R has no nested
  packages, Bioconductor takes one package per repository root, and it saves
  only a repository.
- **A registry filled in `.onLoad`** — the same information, but state kept
  beside S4 that has to be pruned and kept in step; S4 method tables already
  do this.
- **A JSON or YAML manifest per package** — readable without R, but a second
  description that can drift from the code. `availableParams()` can write
  its list as a file if a tool outside R needs one.
- **Exported constructors for every Giotto param class** (as Bioconductor
  does with `IrlbaParam()`) — about 45 new Giotto exports; internal
  constructors handed over in declarations meet the same rule without them.
- **S7** — classes as constructors and typed properties, but every family,
  method and Bioconductor param in use is S4.

## References

- GiottoGenerics: `R/generics.R`, `R/families.R`, `R/access.R`,
  `R/declarations.R`
- `R/imports-GiottoGenerics.R`
- 0003 (five verbs), 0004 (`createNetwork()`), GiottoClass #521 (families)
