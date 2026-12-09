# Plan: multi access and introspection

Transient. Tracks what is left of the work behind adr/0008-0013 and
`design_introspection.Rmd`; each item is deleted when it lands, and the file
goes with the last one. The decisions and their reasons are in the ADRs, not
here.

Items 1-8 of the original order are implemented on local branches, none
pushed:

| package | branch | what |
|---|---|---|
| GiottoClass | `docs/adr-0010-multi-mapping-rules` (0.8.6) | mapping, reads, writes (adr/0008-0010) |
| GiottoClass | `docs/introspection-design` (0.8.7) | the walk, `getGiotto()` / `gkey`, `key =` on `createNetwork()` and smoothing, `spatValues()` pre-check, view / space on `spatValues()` and key-list grouping (#475), `list_*()` deprecated |
| Giotto | `feat/verbs-take-key` | `processData()` / `clusterData()` take `key =`; `processExpression()` deprecated; `list_*()` calls moved |
| GiottoLens | `feat/item-keys-from-gkey` | item keys pinned to `gkey`; Process step on `processData()`; catalog on the contents level; `list_*()` calls moved |
| GiottoConnect | `refactor/objmanifest-not-list` | `list_*()` calls moved |
| GiottoVisuals | `refactor/objmanifest-not-list` | `list_*()` calls moved |
| Giotto_website | `docs/objmanifest-not-list` | examples moved |

## Merge order

GiottoClass 0.8.6, then 0.8.7, before anything that pins it. Giotto next, then
GiottoLens, GiottoConnect and GiottoVisuals in any order. The website waits
for a release carrying `objManifest(output = "data.table")`, since it builds
against released packages.

## Left to do

- `deprecate_warn()` on the 25 `list_*()` functions a release after 0.8.7, and
  removal a release after that; the internal twins in `R/slot_list.R` stay.
- GiottoConnect bundles a contract per GiottoClass version (bundled: 0.7.31,
  0.8.0); its conversions warn on any newer GiottoClass, 0.8.4 included.

## Outside this work

Recorded so they are not lost; not planned here.

- Single `giotto`: refuse cell-set-changing polygon edits; warn from
  `setSpatialLocations()` when spatial networks exist.
- A verb that copies one sample out of a multi as a standalone `giotto`.
- One source per multi.
- `objHistory()` has no method for a `giottoMulti`; its history is recorded
  in `@parameters` but cannot be read back with it.
- Disk-backed polygons read through a multi carry the sample prefix as a read
  op, so `setPolygonInfo(mg, sample = )` refuses them until a store can drop
  it.
