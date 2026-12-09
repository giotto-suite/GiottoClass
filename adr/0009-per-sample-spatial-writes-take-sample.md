# 0009. Per-sample spatial content is written through the multi with `sample =`

- **Status:** Proposed
- **Date:** 2026-12-03
- **Supersedes:** —
- **Superseded by:** —

## Context

A `giottoMulti`'s setters write at the multi level only. `.gm_reject_write_selector()`
refuses `object`, `sample`, `samples` and `view` on them, for the reason adr/0006
gives: a setter that could write into one child would let a select-sample artifact
sit beside an all-sample one with nothing recording which is which.

Spatial locations, polygons, points and images have no multi-level slot. They pass
the decomposition test (`design_gmulti.Rmd`, *What does not live at the parent*):
each belongs to exactly one sample. So `setSpatialLocations()`, `setPolygonInfo()`,
`setFeatureInfo()` and `setGiottoImage()` on a multi refuse, and
`.gm_refuse_per_sample_write()` names the way through: read the child, edit it, and
put it back with `mg[["a"]] <- g`.

That put-back is refused once `.gm_multi_level_results()` is non-empty, meaning any
populated joint slot or a frozen subset. After an ordinary workflow (normalize, PCA,
cluster on the multi) nothing can be added to any sample, including content no joint
result depends on: an annotation polygon set drawn on one sample, a second
segmentation, an image or stain added later. The only way out is
`createGiottoMulti(mg@objects)`, which discards the joint results. The put-back also
starts with a child read, the route adr/0008 stops teaching.

Today's checks on a single `giotto` for the same edits are looser.
`initialize()` warns, but does not refuse, when expression matrices of one spatial
unit disagree on cell IDs and when spatial-location IDs are missing from that unit's
polygons. The transform methods (`spatShift()`, `rescale()`, `spin()`, `flip()`,
`affine()`) warn that "relevant spatial networks may need to be regenerated" when
networks exist; `setSpatialLocations()` with changed coordinates does not warn.

Sources: `.gm_resolve_source()` requires every sourced child to use the same backend
class and adopts an explicit source or the first sourced child's. Children keep their
own `@source`, which may be different projects, and `snapshotSave()` on a multi saves
each sourced child into its own vault.

## Decision

Per-sample spatial content is written through the multi, with `sample =` naming the
one child that owns it.

- `setSpatialLocations()`, `setPolygonInfo()`, `setFeatureInfo()` and
  `setGiottoImage()` on a `giottoMulti` take `sample = "<name>"` and write into that
  child. `sample` is one child, not a group: it is a **write target**, not the sample
  selector adr/0006 keeps off artifact generators. The content is owned by that
  sample by definition, so no all-sample version can exist at the same key and the
  ambiguity adr/0006 guards against does not arise.
- IDs in `sample::id` form, as a read through the multi returns them, are translated
  to local IDs; local IDs are accepted as given; an ID carrying another sample's
  prefix is refused. Read, edit and write back is therefore safe.
- **Additions are allowed** whenever the write leaves an existing spatial unit's cell
  set unchanged: a new name, an image, points (including a new feature type), or
  a new spatial unit. A new spatial
  unit is not narrowed by an existing subset, since `subset()` narrows only the
  spatial unit it is given. A new spatial unit is also added to `@mapping`, keyed
  for that sample and `NA` for the others, as adding a child already seeds it;
  otherwise it could not be read, since unmapped names error (adr/0010).
- **Writes that change an existing spatial unit's cell set are refused**: polygons or
  locations whose IDs differ from that unit's. This is stricter than the warnings
  `initialize()` gives a single `giotto`, deliberately: it is a clearly defined
  addition that keeps joint results and the frozen subset valid.
- **Coordinates replaced for the same IDs are allowed with a warning** when the
  sample has spatial networks of its own, or is a member of a `combinedSpace` whose
  networks are stored on the multi. The warning is the one the transform methods
  give. No content comparison is attempted.
- The write goes to the child's own source when it has one (adr/0002), and is
  recorded in the multi's history with the sample it wrote.
- Joint-type slots keep their multi-level setters and take no `sample =` (adr/0008).
- `[[<-` on a multi stays for construction and internal per-sample work;
  `.gm_refuse_per_sample_write()` and `.gm_reject_write_selector()` point to
  `sample =` for these four setters.

## Consequences

- "Setters write at the multi level only" no longer holds for the four
  per-sample spatial setters. `.gm_reject_write_selector()` still refuses a
  per-sample target on every other setter.
- Children are changed by managed setters as well as by internal network
  creation. Reads still never change them.
- Coordinate edits that matter to networks warn only where a known operation is
  involved, as on a single object. Detecting stale networks in general needs
  content comparison and costs time on every write; revisit if stale networks
  cause real errors.
- The single `giotto` keeps its looser rules. Refusing cell-set changes there, and
  warning from `setSpatialLocations()`, are separate changes.
- A multi whose children live in different projects keeps per-child writes in each
  child's vault. Bringing a multi into one project is a separate decision; children
  shared between multis complicate it.
- A new spatial unit, or points of a new feature type, written this way also
  enter `@mapping`, as a new child's handles do, with a new feature type's join
  seeded (adr/0010); otherwise they cannot be read through the multi.

## Alternatives considered

- **Keep the put-back, with a guard limited to edits that affect joint results.**
  Smaller, but users would still read the child to edit it, against adr/0008.
- **Multi-level slots for spatial content.** Built once and removed
  (`design_gmulti.Rmd`, *What does not live at the parent*): ownership becomes a
  `sample::` prefix convention instead of where the content lives.
- **`object =`.** The older spelling; `sample` is the current argument for one
  sample, and `samples` the selector on reads.
- **General stale-network detection on every coordinate write.** Needs content
  comparison and adds cost to every write, for a problem the single object handles
  with targeted warnings.

## References

- `R/gmulti.R`: `.gm_reject_write_selector()`, `.gm_refuse_per_sample_write()`, the
  `[[<-` method and its `.gm_multi_level_results()` guard, `.gm_resolve_source()`,
  the *SPATIAL-DOMAIN METHODS* block comment. Code pointers to this record go at the
  two refusal helpers when it is implemented.
- `R/methods-spatShift.R` and the other transform methods: the network warning.
- `R/methods-initialize.R`: the cell-ID consistency warnings and
  `.check_spatial_info()`.
- GiottoDisk `R/methods-snapshotSave.R`: `snapshotSave(<gDirSource>, <giottoMulti>)`
  saves each child into its own vault.
- adr/0002 (write-through), adr/0006 (no selectors on artifact generators), adr/0008
  (reads go through the multi).
