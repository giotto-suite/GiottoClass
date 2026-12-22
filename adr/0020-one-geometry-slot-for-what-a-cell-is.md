# 0020. One geometry slot for what a cell is

- **Status:** Draft (plan)
- **Date:** 2026-12-21
- **Supersedes:** —
- **Superseded by:** —

## Context

A cell's position lives in two places. `spatial_locs` holds `spatLocsObj`s
(`cell_ID`, `sdimx`, `sdimy`, a `data.table`), nested spat_unit → name.
`spatial_info` holds `giottoPolygon`s (a `SpatVector` or a GiottoDisk store in
`@spatVector`, cached centroids, overlaps), flat and keyed by name, where the
name doubles as the spat_unit (`giottoPolygon` has no `@spat_unit`).

What the code does with them (inventory, 2026-12-21, upstream dev):

- **They are one thing written twice.** Readers derive locations from polygon
  centroids (Xenium, MERSCOPE, CosMx, Visium HD, every GiottoDisk reader via
  `centroids_to_spatlocs = TRUE`), or polygons from locations (Visium spots,
  `.visium_spot_poly()`). The spatial transforms (affine, flip, rescale, spin,
  shift, transpose) move both in lockstep under the same name. Crop
  membership reads locations; `crop(giottoPolygon)` reads centroids; the two
  are not guaranteed to agree.
- **Named location sets are vestigial.** Almost every creator writes `"raw"`.
  The only other sets come from `registerGiottoObjectListFiji/Rvision` in
  Giotto (`"unregistered"`, a registered name). Spaces (`@spaces`) now carry
  alternate frames as recipes.
- **One polygon set per unit.** Multi-layer data is already separate units
  (z0..zN, `aggregate`, cell / nucleus).
- **Locations cannot be stored.** `spatLocsObj@coordinates` is typed
  `data.table`, so a disk-backed object materializes every location in
  memory; GiottoDisk code already written for a stored `@coordinates`
  (`methods-resolveSubobject.R`) is unreachable.
- **Overlaps live on `giottoPolygon@overlaps`**, per feat_type and per image.
- **Parametric shapes are already common and implicit.** Visium spots are a
  point plus a radius (`polyStamp`, `circleVertices`); bins are grid squares;
  GiottoLens fits a circle / square / hex mark for location-only cells
  (`marks.R`).
- Scale: about 85 GiottoClass functions touch either slot, 57 direct
  `@spatial_info` and 14 direct `@spatial_locs` accesses; Giotto about 44
  location consumers, GiottoVisuals about 25 plots, mostly through
  `getSpatialLocations()` / `getPolygonInfo()`.

GiottoDisk's polygon stores already hold one row per cell with `x_index`,
`y_index` (the centroid) and `geom` (WKB): the shape this plan proposes for
memory too.

## Proposal

One slot per object, keyed by spat_unit only, holding a cell geometry: what
the unit's cells are and where. Every class holds its data in one slot, a
`data.table` in memory or a store on disk, with the same columns either way:
`cell_ID`, `x_index`, `y_index` (the stores' names, used end to end), and
`geom` (WKB) for polygons.

```
cellGeom (VIRTUAL)            cell_ID + x, y: every geometry has a point
├─ spatLocsObj                centroids only (moves under cellGeom)
└─ giottoPolygon (VIRTUAL)    an area per cell; holds @overlaps
   ├─ wkbPolygon              + geom (WKB), one shape per cell
   └─ stampPolygon            + one template shape, placed at each x, y
```

- **`cellGeom`** promises `cell_ID`, `x_index`, `y_index` and nothing else: enough for
  crops, networks, kNN, plots of points, and spatValues' locations. Absent
  geometry is no slot entry, as today.
- **`giottoPolygon` becomes the virtual area class**, so the many
  `inherits(x, "giottoPolygon")` checks keep meaning "this has outlines".
  Overlaps stay here: they need an area.
- **`wkbPolygon`** is the disk format in memory: centroid + WKB. The stored
  centroid is authoritative (a platform's own cell centre need not be the
  polygon centroid); it is derived from the shape only when a reader has
  none.
- **`stampPolygon`** holds one template, vertices relative to the centroid,
  plus optional per-cell scale and rotation columns. A circle (Visium spot)
  is an n-gon stamp, a bin a square, a hex grid a hexagon; a parallelogram
  is a stamp under a shear. WKB is derived on demand (`polyStamp()` already
  does this), so a million spots cost three columns. This generalises
  "radius" or "sides + slopes" into one form.
- **Alternate coordinate sets go to spaces.** The slot holds one geometry
  per unit. A registered copy becomes a space when the registration is an
  affine; otherwise a second unit, which is what a named set amounts to
  today. Alternate outlines of the same cells can still be drawn from a
  second unit through `spatValues()` (geometry from one unit, values from
  another).
- **Adding geometry to a unit** is by name, as setting any subobject is: a
  new name is a new unit; the unit's own name replaces its geometry (for
  example polygons from a later segmentation over a points-only unit). A
  replacement is checked on set (`initialize()` / validity): cell IDs that
  do not match the unit's, or a different count, are an error.
- `giottoPoints` (feature points, keyed by feat_ID) can sit on the same
  `x, y` base later; it is not a cell geometry and is out of this plan's
  first phases.

The accessors stay: `getSpatialLocations()` returns the geometry's points
(a `spatLocsObj`), `getPolygonInfo()` returns
the `giottoPolygon`. Most consumers are untouched.

## Phases

Staged so each lands and passes on its own: about 170 direct slot reads in
GiottoClass, 69 `spatLocsObj` method signatures and about 840 `sdimx` /
`sdimy` uses across the suite rule out one switch.

1. **`cellGeom`, with `spatLocsObj` under it** (GiottoClass 0.9.0).
   `spatLocsObj` keeps its name, slots and methods, so nothing downstream
   changes and saved objects load as they are; its `@coordinates` holds a
   `data.table` or a store, so locations become storeable. Columns stay
   `sdimx` / `sdimy`.
2. **Columns** `sdimx` / `sdimy` → `x_index` / `y_index` across the suite.
3. **Polygons.** `giottoPolygon` becomes the virtual area class with
   `wkbPolygon` and `stampPolygon` under it, still in `spatial_info`; lands
   with ADR 0021's format phase (WKB storage). Visium and bins write stamps.
4. **One slot.** The two slots merge, keyed by spat_unit; the remaining
   direct slot access goes through accessors. Readers write one geometry
   instead of polygons + derived locations (`centroids_to_spatlocs`,
   `addSpatialCentroidLocations` become no-ops kept for one release).
5. **Disk.** GiottoDisk stores slot into `wkbPolygon` / `spatLocsObj`
   directly.

Terra stays the engine throughout; ADR 0021 replaces it.

## Decided (2026-12-21)

- Columns are `x_index` / `y_index` end to end, the stores' names. Consumers
  that read `sdimx` / `sdimy` move with phase 2; the locations accessor
  can return the old names for one release.
- The stored centroid is authoritative; derived only when absent.
- A unit's geometry is replaced by setting under its name, a new unit by a
  new name; replacement validates IDs and count.
- Non-affine registered coordinates are a second unit; no named sets. No
  known code reads several location sets of one unit by name; the migration
  keeps `"raw"` (or the only set) and moves any other set to its own unit.
- `spatLocsObj` keeps its name as the points-only cell geometry: users know
  it as the spatial locations, and a new name (`pointGeom` was drafted) read
  as generic points, close to `giottoPoints`.
- Polygons keep `poly_ID` as their ID column (as GiottoDisk's stores do);
  `spatIDs()` is the shared promise, so no second ID sweep like `sdimx`.
- Step 3 (GiottoClass 0.9.2, 2026-12-22): `giottoPolygon` virtual,
  `wkbPolygon` concrete; storage switched first (ADR 0021 phase 1).
- Centroids are columns, not a product (2026-12-22): `centroids_to_spatlocs`
  and `addSpatialCentroidLocations()` go with step 4 instead of becoming
  no-ops. `centroids(<giottoPolygon>)` returns a `spatLocsObj` (`cell_ID`,
  `x_index`, `y_index`): the polygon table minus its outline and attributes,
  and on a disk-backed object the store's same columns, so memory and disk
  answer alike. Most consumers read `x_index` / `y_index` directly.
- `giottoBinPoints` stays separate: cell geometry and feature points are
  different concepts, kept apart for now.

## References

- Inventory (transient, in the PR discussion): slot consumers per repo,
  named-set creators, derivation sites.
- GiottoDisk `.geom_parquet_frame()` (on-disk geometry frame).
- ADR 0018 (spatValues carriers; "revisit when locations move to disk").
