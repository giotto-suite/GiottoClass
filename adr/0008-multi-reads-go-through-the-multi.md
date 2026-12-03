# 0008. A `giottoMulti` is read through its own getters; `sample::name` is `samples =` on every one

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

A `giottoMulti` applies its state on the way out of a getter: cell IDs are
translated to `sample::id`, the active narrowing (`@cell_ID` / `@feat_ID`, views)
and the space are applied, and joint content is assembled through `@mapping`.
`mg[["a"]]` returns the raw child with none of that. `design_gmulti.Rmd` calls
it "the documented escape hatch", and `.gm_refuse_per_sample_write()` tells users
to edit the child and put it back.

Reading a child directly gives different answers from reading the multi, and a
result computed from it and written back does not line up: the same failure the
carry-keys discipline turned into errors for positional metadata. For the
joint-result slots a child's own content is not a narrowing of the multi's at
all. Child `a`'s PCA has 624 rows in local IDs and a basis fitted to `a` alone;
the multi's PCA is one basis over every cell. A child's nearest-neighbour
network has only within-sample edges.

`samples =` already narrows the multi's own output, not a child's. Measured on
`giottoMulti(list(a = g, b = g))` (visium mini), every case returns `a::` IDs:

| getter | `samples = "a"` returns |
|---|---|
| `getExpression()`, `getCellMetadata()` | the joint object narrowed to `a` (634 x 624; 624 rows) |
| `getSpatialLocations()`, `getPolygonInfo()`, and the other spatial getters | the per-sample list narrowed to `a` |
| `getDimReduction()`, `getNearestNetwork()`, `getSpatialEnrichment()` | not accepted (`unused argument`) |

The `sample::name` shorthand (`0120cf69`, 2026-09-04) replaced a dropped
paired-vector API, `sample = c("A", "B"), name = c("raw", "filtered")`.
`design_gmulti.Rmd` says it "works wherever a getter has a `name` or `values`
argument". Only `getExpression()` parses it, and only for a single name; tried
with `a::<name>`, `getSpatialLocations()`, `getPolygonInfo()`,
`getSpatialNetwork()`, `getDimReduction()`, `getNearestNetwork()`,
`getSpatialEnrichment()` and `getGiottoImage()` all report the name not found.
Nothing in Giotto, GiottoVisuals, GiottoDisk or GiottoLens calls it; its only
callers are its tests. The paired case it was meant for is now declared once
on the object by the `@mapping` values axis
(`gmultiMapping(mg, "values", "raw") <- c(A = "raw", B = "filtered")`), which
the assembled object's tags then record.

## Decision

A `giottoMulti`'s content is read through the multi's getters. `samples =`
narrows the multi's own output and never returns a child's own content.

- `sample::name` is shorthand for `samples = "sample", name = "name"` on every
  multi getter with a `name` or `values` argument, parsed in one shared helper.
  The prefix may be a `@groups` name. A prefix that contradicts `samples =`
  errors, as it does today.
- Several prefixed entries must share one name: `c("a::raw", "b::raw")` is
  `samples = c("a", "b"), name = "raw"`. Different names per sample error and
  point to the `@mapping` values axis, so a read never returns a mixed shape.
- `::` is reserved in names on a multi: its setters refuse a name containing
  it, and an unknown prefix errors ("no sample or group named ...") rather than
  being looked up as a literal name.
- `getDimReduction()`, `getNearestNetwork()` and `getSpatialEnrichment()` gain
  `samples =`, narrowing the joint result (the multi's PCA rows for `a`'s
  cells; the subgraph of the multi's network on `a`'s cells), before the
  shorthand reaches them.
- `[[` / `[[<-` on a multi stay for construction and internal per-sample work
  (reader fan-out, per-sample network builds, assembly). They are not
  documented as a way to read a multi's content.

## Consequences

- A child's own PCA, nearest-neighbour network or enrichment is not reachable
  through the multi. That is intended: none of them lines up with the multi's
  content. Analysing one sample on its own wants a copy taken out as a
  standalone `giotto`, whose changes never flow back; that verb does not exist
  yet.
- **Writes are not settled by this.** Per-sample spatial content (polygons,
  points, spatial locations, images) has no multi-level setter, and the
  put-back in `.gm_refuse_per_sample_write()` is still the only user route,
  available only until the multi holds joint results or a subset. It stays
  documented as the write route until a managed per-sample write exists: the
  write counterpart of the narrowed read, translating IDs back and
  invalidating what depends on the sample. That is follow-up work and should
  get its own record.
- `design_gmulti.Rmd` changes in two places: the escape-hatch line under
  *The access layer*, and the shorthand claim and paired-vector rationale,
  which point to the `@mapping` values axis instead. Its open question on mixed
  `values = c(...)` output closes.
- Every multi getter must route `name` through the shared parser. A getter that
  parses on its own is how the shorthand drifted to one getter last time.
- Revisit if a reason appears to read a child's own joint-type content as a
  user. The answer then is a copy-out verb, not reopening `[[`.

## Alternatives considered

- **Retire the shorthand.** It was redundant with `samples =` on the one
  getter that had it. Kept because one spelling in the name argument is useful
  across every getter once its meaning is fixed to narrowing.
- **Extend the shorthand to address a child's own subobject.** Would make
  `"a::pca"` mean child `a`'s PCA, a different object from the narrowed joint
  PCA, under the same syntax that narrows everywhere else.
- **Different names per sample through the shorthand.** Needs an output shape
  for mixed reads and is restated on every call; the `@mapping` values axis
  declares it once and the object remembers it.
- **Lock `[[` on a multi.** R cannot make it read-only, and internal code needs
  it. Not documenting it as a read path is the enforceable part.

## References

- `R/gmulti.R`: `.parse_sample_qualified_name()` (the parser; one caller, the
  `getExpression()` method), `.gm_resolve_samples()`,
  `.gm_refuse_per_sample_write()`. Code pointers to this record go at the
  shared parser and at `.gm_refuse_per_sample_write()` when it is implemented.
- `tests/testthat/test-gmulti.R`: the shorthand's only callers (parser test
  and three `getExpression()` tests).
- `vignettes/articles/design_gmulti.Rmd`: *The access layer*, *What does not
  live at the parent* (the decomposition test), *Carry-keys discipline*.
- adr/0006: readers keep `view =` / `space =` / `samples =`; writers take none.
- `vignettes/articles/design_introspection.Rmd` (proposed): `getGiotto()`
  accepts the shorthand on the call; `gkey()` rejects `::` names.
- `0120cf69`: the commit that introduced the shorthand and the access layer.
