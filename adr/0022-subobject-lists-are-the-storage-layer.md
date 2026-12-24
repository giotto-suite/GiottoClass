# 0022. `[[` and `as.list()` are the storage layer; a multi's samples go in through `setGiotto()`

- **Status:** Proposed
- **Date:** 2026-12-23
- **Supersedes:** part of adr/0008 (`mg[["a"]]` as the way samples are edited)
- **Superseded by:** —

## Context

On a `giotto`, `as.list()` flattens the subobjects of its data slots, `[[` is
built on it, and `setGiotto(shell, as.list(g))` puts them back: that is how
`[[ , drop = FALSE]` and `sliceGiotto()` rebuild an object. What is not a
subobject (instructions, history, versions, source, views, spaces) travels in
the shell (`.giotto_shell()`).

When an object held no views, spaces or samples, what it stored was what a read
returned. Now the getters apply the active view and frozen subset, the active
or requested space, and on a `giottoMulti` assemble joint content from the
samples (feature metadata, `sample::` IDs, union expression). `[[` returns the
stored subobject, which is a different answer, given silently.

On a `giottoMulti`, adr/0008 routed every read through the multi's getters and
kept `mg[["a"]]` as the raw sample handle; `mg[["a"]] <- g` adds or replaces a
sample under guards. Nothing walked the multi's own subobjects: `as.list(mg)` had
no method, and GiottoDisk read the slots itself.

Across the suite (2026-12-23), only GiottoClass calls `as.list()` on an object,
and only GiottoClass uses `[[` or `[[<-` on a multi. GiottoVisuals, GiottoDisk and
GiottoLens read samples from `@objects`.

## Decision

- **`[[` and `as.list()` return what an object stores, as stored.** Data is read
  through the getters. The docs of both say so. Neither warns at run time: both
  are used internally for structural work, where a warning would be noise.
- **`setGiotto()` is the one write path.** `setGiotto(mg, g, sample = "a")` adds
  or replaces a sample. `[[<-` and `setGiotto()` share one guard
  (`.gm_put_samples()`): no group of that name, no `sample::` IDs in the sample,
  and no results built over the samples. Joint subobjects refuse any edit. The
  frozen subset is IDs only, so it refuses an edit only when the samples' IDs
  change, which the multi's ID caches already measure.
- **`as.list(mg)` lists the multi's samples, each as a `gmultiSample` (name,
  `giotto` and position), then its joint subobjects.** `samples =` selects
  samples; `slots`, `spat_unit`, `feat_type` and `name` select joint
  subobjects, as the same arguments do on a `giotto`. A list goes back in with
  `setGiotto()`, which sets the samples first, as one edit and in place, then
  the joint subobjects, and initializes once.
- **`.multi_shell(mg)` carries what is not in the list**: mapping, groups, the
  frozen subset with the ID caches it is keyed by, instructions, history,
  versions (and so the uid), source, views and spaces.
  `setGiotto(.multi_shell(mg), as.list(mg))` rebuilds `mg`.

## Consequences

- One write path and one guard for samples, whichever way they arrive. The
  wrapper is not trusted: a hand-built `gmultiSample` passes the same guard.
- A round trip keeps assembled content assembled. `as.list()` never returns what
  the getters would build, so putting it back does not freeze, say, a feature
  metadata column assembled from the samples into a stored joint column.
- Sample order is part of the multi: the cell map lays out each sample's
  `sample::id` globals in sample order, joint results line up with them, and the
  ID signature is compared in order. A `gmultiSample` records its position, so
  samples go back in place whatever the list's order; one without a position is
  added after the others, or keeps its place when it replaces one.
- `[[` still means a sample on a multi and a slot on a `giotto`. Making it mean a
  slot on both needs a named verb for taking a sample out, and a lifecycle
  deprecation of `mg[["a"]]` / `mg[["a"]] <-`. That is the next step, not this
  one.

## Alternatives considered

- **Flatten samples' subobjects into one list with the joint ones** — a sample's
  `pca` and the joint `pca` carry the same kinds of keys, the sample's in local
  IDs, so the list is ambiguous and `setGiotto()` would put sample content at the
  joint level.
- **Nest the levels (`list(joint =, samples = list(a = ...))`)** — keeps identity
  by position, but is a second shape that `setGiotto()` and every list consumer
  would have to know.
- **A table, one row per subobject with level, sample, slot and keys** — the most
  self-describing, but a second structure next to `objManifest()` to maintain.
- **Trust a `gmultiSample` as vetted and skip the guards** — the guards cost
  microseconds, and a skipped guard makes a hand-built wrapper a back door.
- **Warn from `[[` when a view or space is active** — it is called internally
  for structural work, so it would need to tell users from internals, and would
  still nag users who mean it.

## References

- `R/gmulti.R`: `.gm_put_samples()`, `.gm_population_changed()`,
  `.multi_shell()`, `gmultiSample`.
- `R/methods-extract.R`: `as.list(<giottoMulti>)`, `.giotto_shell()`.
- `R/methods-setGiotto.R`: `setGiotto(<giottoMulti>, <giotto>)`, the list method.
- adr/0008: `mg[["a"]]` returns the raw child.
