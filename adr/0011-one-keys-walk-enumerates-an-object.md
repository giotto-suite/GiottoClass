# 0011. One keys walk enumerates an object's content; `list_*()` retire into `objManifest()`

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

Four consumers each find out what an object holds their own way: the `list_*()`
functions walk a slot's nested names, `spatValues()` searches slots in a fixed
order, `objManifest()` runs `as.list()` over the subobjects and keys records by
their tags, and the GiottoLens catalog is built by hand from `list_*()`.

On a `giotto` they mostly agree. On a `giottoMulti` they do not, because joint
slots fill lazily. Measured on `giottoMulti(list(a = g, b = g))` (visium mini):

| call | result |
|---|---|
| `getExpression(mg, values = "raw")` | joint `exprObj`, 634 x 1248 |
| `list_expression(mg)` | `NULL`: `mg@expression` is empty |
| `objManifest(mg)` | error: no `.manifest_build()` method for `giottoMulti` |
| `as.list(mg)` | error: no method |

`objManifest()` fingerprints every payload, so its cost grows with the data. A
keys-only pass built from its internals costs what `list_expression()` does
(median of 5, GiottoData minis):

| object | subobjects | `objManifest()` | keys only | `list_expression()` |
|---|---|---|---|---|
| visium | 20 | 13 ms | 1 ms | 1 ms |
| vizgen | 30 | 166 ms | 2 ms | <1 ms |

Getters fetch a subobject by where it sits in the slot's nesting; the manifest
keys it by its own tags. They differ only after a direct slot assignment under
mismatched keys, which the manifest already warns on as a "duplicate identity".

There are 25 exported `list_*()` functions, 12 of them `_names` variants
returning their sibling's `name` column, with about 250 calls across the suite
and use in tutorials and the website. They are released API.

## Decision

`objManifest()` is the one enumeration, at three levels of detail, and every
consumer reads it.

- `objManifest(x, slots = NULL, <keys>, detail = c("full", "contents",
  "keys"), output = c("gmanifest", "json", "data.table"))`, where the keys
  (`spat_unit`, `feat_type`, `name`, ...) filter the records. `"keys"` reads tags only;
  `"contents"` adds IDs, column names and dims from what is cached and marks
  anything that would need a store query as unread; `"full"` is today's manifest.
  The manifest records its level, and `manifestDiff()` does not compare
  fingerprints across levels.
- Records are keyed by position, the keys a getter fetches by, and flag a record
  whose tags disagree.
- A class with different reading rules states them once, in its method. The
  `giottoMulti` method describes the multi's own content: stored joint records,
  joint records assemblable through `@mapping` (adr/0010), and per-sample spatial
  records. A child's own content in a joint-type slot is not a record of the
  multi (adr/0008). The frozen subset is applied; views are not, since a view is
  a read-time setting.
- `list_*()` become wrappers over the keys walk, then all 25 are deprecated
  together in favour of `objManifest(output = "data.table")`: `deprecate_soft()`,
  `deprecate_warn()` a release later, removal after that.

## Consequences

- `list_*()` on a multi report what its getters return as soon as they become
  wrappers, before any caller moves.
- `spatValues()`'s search and the GiottoLens catalog move onto the `"contents"`
  level; a new class gets introspection by writing its walk.
- Enumeration is one call with more arguments than `list_expression(g)`; the
  table output is the ergonomic form.
- `"contents"` on a disk-backed object can report a field as unread rather than
  run a query.
- The walk never assembles: what a multi can assemble is decided from `@mapping`
  and the children's keys alone.

## Alternatives considered

- **Keep each consumer's enumeration** — they already disagree on a multi, and
  each would need its own multi rules.
- **Key records by tags** — a getter cannot fetch by tags that disagree with
  position.
- **A fingerprint toggle instead of levels** — `"contents"` sits between the two
  and is what `spatValues()` and the catalog need.
- **Keep `list_*()` as permanent API** — 25 exports that are each a slice of one
  table, and a second answer to the same question.
- **A new `listGiotto()` export** — the table output of `objManifest()` does the
  same without another export.

## References

- `R/manifest.R`: `objManifest()`, `.manifest_build()`, `.manifest_items()`,
  `.manifest_keyed()`, `.manifest_leaf_base()`. `R/slot_accessors.R`: the
  `list_*()` functions. `R/gmulti.R`: `.gm_populated_joint_slots()`. Code
  pointers to this record go at `.manifest_items()` and the `list_*()` wrappers.
- `vignettes/articles/design_introspection.Rmd`: the walk, its levels and the
  multi's records.
- adr/0008 (reads through the multi), adr/0010 (mapping).
