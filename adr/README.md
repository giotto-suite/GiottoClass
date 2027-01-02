# Architecture Decision Records

One file per architectural decision, dated and immutable. An ADR records *why a
choice was made at a point in time*, including what was rejected and what the
choice costs. It is history, not documentation of current behaviour.

This directory follows the same conventions as GiottoDisk's `adr/`, so a
decision that spans both packages reads the same way in either repo.

## Why these exist alongside the other docs

Keep the boundary sharp — each of these answers a question the others do not:

| Doc | Answers | Tense |
|---|---|---|
| `AGENTS.md` | What invariants hold right now, and where the code is | present, terse |
| `vignettes/articles/design.Rmd` | Why the architecture is shaped the way it is | present, narrative |
| `vignettes/overview.Rmd` | How the object model works and hangs together | present, narrative |
| `NEWS.md` | What changed, per release | past, per-version |
| `adr/` (here) | Why we chose this over the alternatives, and when | past, immutable |

Practical test for where something belongs:

- "Generics go in `R/generics.R`, methods in `R/methods-<topic>.R`" → AGENTS.md
  (a convention a code change must respect).
- "`giotto` slot lists are keyed by `spat_unit` / `feat_type`" → overview.Rmd.
- "The subobject virtuals split into a schema family and a storage family, and
  why" → design.Rmd.
- "`spatialNetworkObj` slots were renamed in 0.6.0" → NEWS.md.
- "We rejected a `gMemSource` null object because an absent backend has no path"
  → ADR.

The overlap is intentional and one-directional: AGENTS.md and the vignettes
state the *outcome* of an ADR without rehearsing the argument; the ADR is where
the argument and the discarded options live. When they disagree, AGENTS.md wins
for current behaviour and the ADR wins for intent — and the disagreement is
itself a signal that a superseding ADR is owed.

## Branch note

This directory was started on `gsource`, the long-running integration branch
where the disk-backed arc is staged before it flows into `dev`. The records here
are not gsource-only history — they describe decisions the merged package
carries, and they travel with the merge. An ADR is still owed for a purely
in-memory decision made on `dev`; number it there and let the branches
reconcile the index.

## Writing one

1. Copy `0000-template.md` to `NNNN-short-kebab-title.md`, taking the next free
   number. Numbers are record order, not decision order — an ADR backfilled
   today for a 2025 decision still takes the next number and carries the older
   date.
2. Fill it in. Keep it to a page; if it needs more, the extra belongs in a
   vignette and the ADR should link to it.
3. Add a row to the index below.

## Amending one

An accepted ADR is not edited, with two exceptions: its `Status` line, and links
added to it (`Superseded by`). Everything else changes by writing a new ADR that
supersedes it. A wrong ADR that got reversed is more useful than no record of
the reversal.

Statuses: **Proposed** · **Accepted** · **Superseded by NNNN** · **Reversed**
(tried, undone, nothing replaced it) · **Deprecated** (still true, no longer
load-bearing).

## Scope — what earns an ADR

Something an outsider (or you in six months) would otherwise change by accident.
Roughly: a decision that constrains future code, was contested or non-obvious,
or has a cost worth remembering.

Not: bug fixes, refactors that preserve behaviour, or naming conventions (those
go in AGENTS.md "Coding Conventions").

## Finding these

The index below is the fallback. The primary path is a pointer **from the code
the decision constrains** — `adr/NNNN` in a comment at the site someone would
edit. That is where an ADR gets read: at the moment you are about to change the
thing, not while browsing.

So when you add one, add the pointer too, and put it where the tempting edit
would be made rather than where the topic is documented.

**0001-0005 do not carry code pointers yet** — they were written as a batch
ahead of the pointer pass. Adding them is owed; the sites are named in each
record's *References*. 0006 onward carry them.

## Index

| # | Title | Status | Date |
|---|---|---|---|
| [0001](0001-source-slot-holds-the-backend.md) | `@source` holds the backend manager; an absent backend is `NULL` | Accepted | 2026-05-17 |
| [0002](0002-setters-write-through-on-backed-gobjects.md) | Setters write through to the vault on backed gobjects | Accepted | 2026-05-03 |
| [0003](0003-five-verb-generics.md) | Five analysis verbs, split by return contract | Accepted | 2026-05-19 |
| [0004](0004-networks-store-igraph-one-constructor.md) | Networks store a graph in `@network`; `createNetwork()` is the one constructor | Accepted | 2026-05-21 |
| [0005](0005-jpeg2000-ome-tiff-reads-through-a-vsisubfile-vrt.md) | JPEG-2000 OME-TIFF reads through a `/vsisubfile` VRT, not a conversion | Accepted | 2026-08-28 |
| [0006](0006-artifact-generators-take-no-view-or-sample-selector.md) | Artifact generators take no `view` and no sample selector; job size comes from the space | Accepted | 2026-09-15 |
| [0007](0007-packed-classes-unmaintained.md) | `packed*` / `wrap()` / `vect()` are unmaintained; serialize by reference | Accepted | 2026-08-11 |
| [0008](0008-multi-reads-go-through-the-multi.md) | A `giottoMulti` is read through its own getters; `sample::name` is `samples =` on every one | Proposed | 2026-12-03 |
| [0009](0009-per-sample-spatial-writes-take-sample.md) | Per-sample spatial content is written through the multi with `sample =` | Proposed | 2026-12-03 |
| [0010](0010-multi-mapping-is-the-only-federation-path.md) | `@mapping` is the only way content federates; joins are recorded per feature type | Proposed | 2026-12-03 |
| [0011](0011-one-keys-walk-enumerates-an-object.md) | One keys walk enumerates an object's content; `list_*()` retire into `objManifest()` | Proposed | 2026-12-03 |
| [0012](0012-getgiotto-resolves-identity-only-keys.md) | `getGiotto()` resolves a key to one subobject through the typed getters; keys are identity only | Proposed | 2026-12-03 |
| [0013](0013-verbs-take-key.md) | The analysis verbs' object-level methods take `key =`; slot-specific copies of a verb retire | Proposed | 2026-12-03 |
| [0014](0014-multi-spatial-reads-return-one-frame.md) | A `giottoMulti`'s spatial reads return one object in one frame unless asked for a list; spatial networks merge | Proposed | 2026-12-14 |
| [0015](0015-createnetwork-builds-and-writes-by-frame.md) | `createNetwork()` on an object builds in a frame and writes; object verbs choose with `output` | Proposed | 2026-12-15 |
| [0016](0016-one-history-recorder-finds-its-call.md) | One history recorder, `recordGiottoStep()`, finds the call it records | Proposed | 2026-12-15 |
| [0017](0017-subobjects-keep-ids-as-names.md) | Subobjects keep their IDs as names; a central ID registry was rejected | Rejected | 2026-12-17 |
| [0018](0018-spatvalues-reads-through-the-coordinators-carrier.md) | `spatValues()` reads through the coordinator's carrier; units join on shared IDs | Proposed | 2026-12-18 |
| [0019](0019-multi-feature-metadata-keeps-agreed-columns.md) | A multi's assembled feature metadata keeps only the columns its samples agree on | Accepted | 2026-12-22 |
| [0020](0020-verb-generics-move-to-giottogenerics.md) | The verb generics, param families and param declarations live in GiottoGenerics; GiottoClass does not re-export them | Proposed | 2026-12-25 |
| [0022](0022-subobject-lists-are-the-storage-layer.md) | `[[` and `as.list()` are the storage layer; a multi's samples go in through `setGiotto()` | Proposed | 2026-12-23 |
| [0023](0023-setters-choose-how-a-network-is-kept.md) | Param and data class choose how a network is built; the setter chooses how it is kept | Proposed | 2026-12-28 |

## Backfill candidates

Decisions already argued out elsewhere in the repo or in commit messages, not
yet written up. Not a queue — write one when it next comes up in conversation,
so the ADR captures the argument while it is fresh.

- **Validators pass store classes through unchanged.**
  `.evaluate_expr_matrix()` lets a `parquetExprStore` through rather than
  coercing it, on the principle that a validator must never materialize its
  input. Constrains every `.evaluate_*` function. (`d08eed64`)
- **`nodeIDs()` generic for polymorphic `@network`.** The gap named in 0004:
  `spatIDs()` and `.evaluate_*_network()` each got their own `dataStore` branch,
  and the general accessor that would retire those branches has not been chosen
  yet. (`411105d4`, `b343cfd4`)
- **Complete `spatIDs<-` / add `featIDs<-`.** The replacement generic exists
  (`generics.R`) with exactly one method (`giottoPolygon`) and nothing calls it.
  Five sites do fetch -> promote IDs -> bind with three different promotion
  spellings, two of which hand-paste `"::"` instead of consulting `@id_map` via
  `.gm_global_cell_ids()`. The class -> ID-carrier mapping is already enumerated
  twice (`gmulti.R`, `auxilliary.R`). Same shape as the `nodeIDs()` entry above,
  and the same reason it is a candidate rather than done: the accessor that
  would retire the hand-pasting has not been chosen.
- **`spatRelate()` generic lives in GiottoClass, engines live in GiottoDisk.**
  Why the generic and the `giottoSpatial` method sit here while the
  sedona/duckdb/terra dispatch sits downstream. (`0c8588b5`, `b1e74a13`)
- **`saveGiotto()` / `loadGiotto()` change meaning under a `gsource`.**
  `foldername` and related arguments are ignored when the project is managed,
  because the vault owns layout. Constrains anything that computes a save path.
- **Setter `verbose` defaults are `NULL`, not `TRUE`.** So `vmsg()` can resolve
  verbosity from instructions rather than having it pinned at the call site.
  (`8e056970`, `5f0140ba`)
- **Accessor generic formals widening + `name = NULL` setter default.** Widening
  a slot-accessor generic forces the method default to `NULL`, because S4
  propagates the generic's default symbolically and breaks
  `is.null(match.call()$name)` detection. Argued out on
  `feature/accessor-generic-formals` (PR #381, on hold) — not on this branch.
- **`@h5_file` removal.** Audited as removable, deliberately kept deprecated for
  one release (0001). The removal itself deserves a line in NEWS.md rather than
  an ADR, unless the deserialization path turns out to need a migration.
