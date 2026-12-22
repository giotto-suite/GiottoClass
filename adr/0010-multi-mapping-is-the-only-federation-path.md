# 0010. `@mapping` is the only way content federates; joins are recorded per feature type

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

`@mapping` declares, for each handle on the spatial unit, feature type and values
axes, which child-level name every sample contributes. Its rules were built as a
guard (`.gm_discover_mapping()`, `gmultiMapping<-`): every entry keys every sample,
`NA_character_` marks a deliberate skip, a declared name a child lacks is refused at
assignment, and the values axis is seeded `"raw"` for every sample with expression,
so a sample whose matrix is named differently fails loudly on first read.
Participation is meant to be "the declared key set, never inferred from what
happens to exist."

Two paths still infer it:

- **The scan fallback.** `.gm_resolve_axis()` falls back to scanning the children
  for a handle the mapping does not declare, kept so multis with an empty mapping
  keep working. With `normalized` removed from sample `b`,
  `getExpression(mg, values = "normalized")` returned a 634 x 624 matrix from `a`
  alone, with no error and no warning. The same fallback serves spatial units and
  feature types.
- **`on_missing`** on the multi's `getExpression()`, `getCellMetadata()` and
  `getFeatureMetadata()` decides per call both whether a mapped sample that cannot
  produce the item is dropped, and how differing feature panels or metadata
  columns join (intersect, union with 0-fill or `NA`-fill). The same joint read
  can therefore come back a different shape from call to call. It exists only on
  `gsource` (`0120cf69`), never released.

No multi exists in the wild, so none of this needs a migration.

Differing feature panels are expected rather than exceptional: a targeted imaging
panel federated with whole-transcriptome samples is the common heterogeneous case.
Containers elsewhere keep the union in storage and intersect for joint analysis
(an inner join is the usual default; per-sample layers or per-experiment storage
keep every panel). Their shared weakness is that a union fills absent features with
0, which cannot be told apart from measured zero expression, or with NaN, which
makes sparse data dense.

## Decision

**`@mapping` is the only path by which child content becomes joint content.**

- A requested handle that is neither declared in `@mapping` nor already stored in
  the joint slot errors on every axis, listing the declared handles and how to
  declare one. The scan fallback and every other mapping-less legacy fallback
  (default selection, participation) are removed. Stored joint content is still read
  first, so a joint matrix computed on the multi is never affected.
- `gmultiMapping<-` checks that every entry is character, with `NA_character_` the
  only skip, and says so directly rather than through "not present on that child".
- A mapped sample that cannot produce the item is always an error naming the sample
  and the remedies. It is a mapping problem and is fixed in the mapping.
- Several values handles may be mapped. Child-level normalized or scaled matrices
  are not seeded and are not meant to be federated: each was normalized in its own
  sample's expression space. Joint normalization is computed on the multi from
  joint `raw` and stored there; the documentation says so.

**Joins are recorded, not passed per call.**

- `@mapping` records a join per feature-type handle, `"inner"` or `"outer"`.
  Discovery seeds it `"inner"` for every feature-type handle at construction, as it
  seeds the values axis `"raw"`, so the setting is visible in `gmultiMapping(mg)`
  before anything is read and no read changes the mapping. Construction and every
  mapping edit profile the mapped children's feature IDs per feature type: when
  panels differ, a message gives the shared and union counts, and a warning
  follows when under half the union is shared (a naming mismatch, such as symbols
  against stable IDs, looks like this). Reads stay silent. An assembled result is
  never stored back on the multi, since a getter cannot change the caller's
  object, so a read has no "first" to report on. Identical panels give the same
  result under either join. It is changed with `gmultiMapping()`, which drops that
  spatial unit / feature type pair's joint content as mapping edits already do.
  Feature-type handles added after construction are seeded the same way.
- Joint cell metadata always takes the union of columns, filled with `NA`.
- **An outer join records what was measured.** Absent features keep a sparse 0 in
  the joint matrix, and joint feature metadata gains one logical column per
  contributing sample, `measured_<sample>`, so "not measured" stays distinguishable
  from zero expression without densifying. The name keeps `::` for IDs and the
  `sample::name` shorthand (adr/0008), and stays a plain column name. An inner join adds none: every feature
  it keeps was measured everywhere.
- Joint feature metadata follows the expression join's feature set.
- `on_missing` is removed.

## Consequences

- Every joint read of the same handle returns the same shape until the mapping
  changes; what a federation contains is read from `@mapping` alone, which is what
  the introspection records report.
- A feature measured in only some samples is reachable through the multi only with
  an outer join (adr/0008 closes the child route). Imputation and mosaic
  integration across partly overlapping panels are analysis params over the joint
  object and its measured columns, not substrate rules.
- Anything that adds a handle to a child after construction must add it to the
  mapping. Adding a child already seeds it; a per-sample write that adds a spatial
  unit does the same (adr/0009).
- Analysis code reading an outer-joined matrix has to consult the measured columns
  to tell absence from zero. Nothing enforces that.
- Conflicting per-feature annotations across samples still resolve first child wins
  in feature metadata assembly; unchanged here.
- Revisit the per-feature-type granularity if one feature type ever needs different
  joins for different values handles.

## Alternatives considered

- **Keep `on_missing` per call** — the same read changes shape between calls, and the
  choice is not remembered with the object.
- **Fixed inner join, no setting** — simplest, but panel-only features become
  unreachable once child access is closed.
- **0-fill or NaN for an outer join without flags** — the first conflates absence
  with zero, the second densifies.
- **Keep the scan fallback for convenience** — it infers participation, the one thing
  the mapping's guard exists to prevent.

- **`<sample>::measured` columns, or one list column of measuring samples** — the
  first needs backticks everywhere and reads like a namespaced ID; the second is
  awkward to filter, cannot drive a plot aesthetic, and needs special handling in
  a disk-backed store.

## References

- `R/gmulti.R`: `.gm_discover_mapping()`, `.gm_resolve_axis()`,
  `.gm_resolve_participation()`, `.gm_assemble_expression()`,
  `.gm_assemble_feat_metadata()`, `.gm_on_missing_children()`,
  `.gm_invalidate_joint_for_mapping_change()`, `gmultiMapping<-`.
- `0120cf69` (2026-09-04): `@mapping` federation and `on_missing`.
- `vignettes/articles/design_gmulti.Rmd`, *`@mapping` — federation at the indexing axes*.
- adr/0008 (reads through the multi), adr/0009 (per-sample writes).
- adr/0019 replaces the first-child-wins rule for conflicting feature metadata.
