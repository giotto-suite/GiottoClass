# Plan: multi access and introspection

Transient. Tracks the work behind adr/0008-0013 and `design_introspection.Rmd`;
each item is deleted when it lands, and the file goes with the last one. The
decisions and their reasons are in the ADRs, not here.

## Order of work

1. **Mapping rules (adr/0010).** Undeclared handles error on every axis; the scan
   and mapping-less fallbacks go; `gmultiMapping<-` checks types; joins recorded
   per feature type, seeded `"inner"`, with measured columns under `"outer"`;
   panel profile (shared / union counts, warning under half) at construction
   and mapping edits; `on_missing` removed.
2. **Reads (adr/0008).** `samples =` on `getDimReduction()`,
   `getNearestNetwork()` and `getSpatialEnrichment()`, narrowing the joint
   result; one shared `sample::name` parser for every multi getter; `::` reserved
   in multi names; group prefixes; mixed names error.
3. **Writes (adr/0009).** `sample =` on the four per-sample spatial setters; ID
   translation; additions allowed, cell-set changes refused, same-ID coordinate
   edits warn; a new spatial unit enters `@mapping`.
4. **The walk (adr/0011).** `objManifest(slots =, detail =)` on `giotto`: position
   keys, the tag check, the recorded level, `manifestDiff()` across levels;
   `list_*()` rewired onto it. Then the `giottoMulti` method (needs 1).
5. **`getGiotto()` and `gkey` (adr/0012).** String form agreed with GiottoLens;
   its `.parse_item_key()` and `itemKey()` change in step.
6. **`key =` on the verbs (adr/0013).** One verb per change, each with its
   deprecations; `processData(<gAny>, processParam)` and `processExpression()`
   deprecated (Giotto).
7. **`"contents"` consumers.** `spatValues()`'s search and the GiottoLens catalog
   (`.lens_catalog()`, built today from `list_*()`).
8. **`list_*()` retirement (adr/0011).** `output = "data.table"`; move the calls
   (about 250: GiottoClass ~200, Giotto 22, GiottoLens 20, GiottoConnect 5,
   GiottoVisuals 4, GiottoDisk 1, plus website examples); `deprecate_soft()` on
   all 25, `deprecate_warn()` a release later, then removal.

Items 1-5 are GiottoClass. Item 6 touches Giotto for the methods it owns; 7 and 8
touch every package that calls them, GiottoLens included (20 `list_*()` calls).

Every GiottoClass change a downstream package relies on bumps GiottoClass's
version and raises the `GiottoClass (>= x.y.z)` pin in each package that uses it,
in the same change.

## Documentation owed as items land

- `design_gmulti.Rmd`: the `mg[["a"]]` escape-hatch line and the "edit the child,
  put it back" route (2, 3); the `sample::name` claim, the paired-vector rationale
  and the mixed-`values` open question (2); "Setters keep `object =`" (3); the
  scan fallback and `on_missing` in the mapping section (1).
- The *SPATIAL-DOMAIN METHODS* block comment in `R/gmulti.R` (3).
- `processData()` docs: GiottoClass's "No methods are exported" line, and Giotto's
  matrix-versus-object split (6).
- `AGENTS.md`: a documentation-map row for `design_introspection.Rmd`; under
  conventions, that every `key` argument defaults to `NULL` (a missing `key`
  argument errors in any body that calls `data.table::key()`) and that the
  constructor is `gkey()`, never `key()`; that `::` is reserved in names on a
  multi (2, 5).
- `design.Rmd`: a pointer to `design_introspection.Rmd` (4).
- Code pointers to each ADR at the sites its *References* names.
- NEWS entries with each item.

## Tests owed

- A new spatial unit written with `sample =`, against
  `.gm_assert_no_participation_expansion()` and `initialize(mg)`'s rebuild of
  `@id_map` (3).
- `list_*()` output unchanged on a `giotto` after rewiring (4).
- Round trip: every manifest record, on a `giotto` and a multi, through
  `getGiotto()` and its typed getter (4, 5).
- The shorthand on every multi getter, group prefixes, and the mixed-name error
  (2).

## Outside this work

Recorded so they are not lost; not planned here.

- Single `giotto`: refuse cell-set-changing polygon edits; warn from
  `setSpatialLocations()` when spatial networks exist.
- A verb that copies one sample out of a multi as a standalone `giotto`.
- One source per multi.
