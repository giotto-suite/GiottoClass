# 0012. `getGiotto()` resolves a key to one subobject through the typed getters; keys are identity only

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

`setGiotto()` places any subobject by its own tags; there is no read counterpart,
so code that fetches "whatever this record is" needs a branch per slot.
`as.list(<giotto>, slots, spat_unit, feat_type, name)` already filters subobjects
by tag, but returns a list.

Subobject names collide across slots that mean different things: `raw` is both
an expression matrix and a spatial locations set, and `pca` names a reduction
under each feature type. `spatValues()` resolves value names by searching
expression first, an order kept deliberately (2026-09-30) because values sharing
a name across slots is common.

Two keys exist. `svkey` references values and returns a data.table through
`spatValues()`; its fields are locations, and `view`, `space` and `samples` are
arguments of the `spatValues()` call, applied to every key. GiottoLens writes
item keys as `@slot/feat_type/name/method/item`.

During this design, keys first carried `view`, `space` and `samples` as part of
the address, with a precedence rule for a setting given both in a key and on the
call. That was reversed the same day: views and spaces are named recipes applied
at read time (adr/0006), and keeping them out of keys drops the precedence rule
and keeps one subobject to one key.

## Decision

- `getGiotto(gobject, slot, spat_unit, feat_type, name, ..., key, view, space,
  samples)` runs the keys walk (adr/0011), fills `spat_unit` / `feat_type` from
  the object's defaults, keeps the matching records and fetches **through that
  slot's typed getter**. No match errors, listing what exists. Several matches
  in **one slot** are left to the getter's default, so a key naming no matrix
  reads what `getExpression()` does. Matches in **several slots** error,
  listing the candidates and the key that separates them. One item across a
  multi's samples is one match.
- `key =` takes the place of the separate keys. Separate keys given beside it
  take precedence over its own, as a setter's arguments do over a subobject's
  tags: they are the more likely to be what the caller just typed. A verb
  therefore passes on only the keys its caller supplied, never its defaults,
  which fill only what neither gives.
- `view`, `space` and `samples` are read-time settings, applied as the typed
  getter applies them. `name` accepts the `sample::name` shorthand, parsed into `samples =` before
  resolution (adr/0008).
- `gkey()` builds a subobject key: `slot` plus a manifest record's keys. It is a
  small S4 class like `svkey`, with `as.list()` for JSON. A key is **identity
  only**: it carries no `view`, `space` or `samples`, and refuses a name
  containing `::`.
- The string form is the GiottoLens item key without its last part,
  `@slot/feat_type/name/method`; with the part it stays a value key.
- `svkey` extends `gkey`: one backbone of key fields, plus `feats` to read
  from where it points. `get` stays as a convenience and is not part of the
  JSON form.
- Any key may leave its slot out, to be searched for in every slot. A `gkey`
  names one spatial unit, since a search runs in one; an `svkey` may name
  several, each searched in turn and the values stacked, as `spatValues()`
  always did for `spat_unit = c(...)`.
- **One key, one result; a list of keys, one result per key.** `getGiotto()`
  returns one subobject for a key and a list for a list of keys, as
  `spatValues()` returns one table per `svkey` and joins a list's.
- **One lookup narrows for every consumer**: it keeps
  the records a key matches, in a given slot order. `getGiotto()` needs it to
  leave one; `spatValues()` takes the records of each slot it searches, in its
  order, and only matches `feats` against their names itself.
- In that lookup `spat_unit` and `feat_type` narrow only the records keyed by
  them, given or defaulted, as `spatValues()` always read them: a
  `feat_type` does not rule out spatial locations. The other fields name a
  subobject and rule out records without them. A polygon set's name is its
  `spat_unit`.
- Both are built from the same name params, `spatValues()`'s
  (`expression_values`, `spat_loc_name`, `dim_reduction_name`, ...), each
  implying its slot, and both narrow a lookup the same way. A param given
  beside a key takes precedence field by field; one naming another slot
  replaces the key's slot and the fields that only meant something there.

## Consequences

- Narrowing, `sample::` namespacing, assembly and store handling stay in the
  typed getters, so `getGiotto()` cannot drift from them. Its test is a round
  trip of every manifest record through both. One exception: on a `giotto`,
  the slots in `.GETGIOTTO_VIEWED` are fetched as stored and `getGiotto()`
  applies `view` and `space` with `.apply_view_space()`, the step those getters
  end with, so the keys of one call resolve the view once. A getter that
  changes how it applies them comes off that list.
- `spatValues()` has no slot checks of its own, so its narrowing cannot drift
  from `getGiotto()`'s. Several subobjects matching in one slot, such as raw
  and normalized expression under a key naming neither, are `getGiotto()`'s
  getter default. `spatValues()` has the feats to choose by: it reads the
  match holding the most of them, counted from the contents level without a
  fetch, and the getter default on a tie. A search scoped to a slot returns
  the feats it finds; an unscoped one needs them all from one slot, so a
  partial result never comes from the wrong kind of object.
- Development code passes `slot` and `name`; interactive code that names
  something ambiguous is told which key to add.
- A consumer that must remember how something was read, such as a workflow input,
  stores the key and its read settings side by side. One `spatValues()` call
  cannot read a feature in two frames; two calls joined on `cell_ID` can.
- The five-part GiottoLens key needs no new fields.

## Alternatives considered

- **A priority order across slots, as in `spatValues()`** — subobject collisions
  are between different kinds of object, so the first match would quietly be the
  wrong kind.
- **`getGiotto()` reading slots itself** — duplicates the getters' narrowing and
  assembly, and drifts from them.
- **`view`, `space` and `samples` in the key** — adopted and reversed during this
  design: it needs a precedence rule, breaks one key per subobject, and does not
  fit the five-part string form.
- **`sample::name` as the identity of a per-sample record** — the shorthand
  narrows a read; as identity it would name a child's own content, which adr/0008
  keeps unreachable.
- **Overloading `svkey` to return subobjects** — two return types for one class.
- **Two unrelated key classes** — built first, with `gkey` on the manifest's
  field names and `svkey` on `spatValues()`'s params; their lookups and
  defaults drifted apart within the same change, so `svkey` now extends
  `gkey`.

## References

- `R/methods-setGiotto.R` (`setGiotto()`), `R/methods-extract.R`
  (`as.list(<giotto>)`), `R/getGiotto.R` (`.key_lookup()`),
  `R/slot_accessors.R` (`spatValues()`, `svkey()`), `R/classes-utils.R`
  (the `gkey` and `svkey` classes). Code pointers to this record go at
  `getGiotto()` and `gkey()`.
- GiottoLens `R/catalog.R`: `.item_key()`, `.parse_item_key()`.
- `vignettes/articles/design_introspection.Rmd`: resolution and the key's fields.
- adr/0006, adr/0008, adr/0011.
