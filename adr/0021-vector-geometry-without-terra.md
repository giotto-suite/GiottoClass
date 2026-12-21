# 0021. Vector geometry without terra

- **Status:** Draft (plan)
- **Date:** 2026-12-21
- **Supersedes:** —
- **Superseded by:** —

## Context

Vector data is held as terra `SpatVector`s: `@spatVector` on `giottoPolygon`
and `giottoPoints`, `@spatVectorCentroids`, `giottoBinPoints@spatial`, legacy
overlaps. A `SpatVector` is a pointer to C++ memory, so:

- in-memory vectors serialize as nothing; `saveGiotto()` writes each to a
  `.shp` and reads it back, legacy RDS objects go through `wrap()`/`vect()`,
  parallel workers wrap and unwrap, and a snapshot of in-memory polygons
  loads with dead pointers;
- the in-memory and on-disk formats differ: GiottoDisk stores
  `row_index, x_index, y_index, geom (WKB), attributes`, and every crossing
  converts.

Inventory (2026-12-21, upstream dev; explicit `terra::` lines: GiottoClass
382, GiottoDisk 107, Giotto 73, GiottoVisuals 10, GiottoLens 11, plus bare
imported calls):

- **Construction / IO:** `vect` (38 GiottoClass, 16 GiottoDisk, 9 Giotto),
  `as.polygons`, `as.points`, `deepcopy`, `writeVector` (save_load).
- **Accessors:** `geom` (incl. `wkb = TRUE` in `valuesCarrier`), `crds`,
  `centroids`, `expanse`, `geomtype`, `is.valid` / `makeValid`.
- **Predicates and set ops:** `relate` (spatRelate, binpoints, buffer),
  `intersect` / `union` / `erase` / `symdif` (spatial_binary_ops),
  `aggregate` (dissolve), `buffer`, `hull`, `voronoi`, `fillHoles`.
- **Transforms:** `shift`, `flip`, `spin`, `rescale`; `affine` and `shear`
  already rebuild geometry from coordinates.
- **Attributes:** `values` / `values<-` (28 GiottoClass, 18 GiottoDisk),
  `crs`.
- **Vector ↔ raster:** `rasterize`, `extract` (points-in-polygon via a
  rasterized mask in `calculateOverlap`), `mask`, raster mask →
  `as.polygons` in segmentation readers. Image intensity overlaps already go
  through `sf` + `exactextractr`.
- No terra `nearby`, `distance`, `perim`, `simplifyGeom`, `project`.
- `wk` is a GiottoDisk Suggest (WKB affine, `wk_coords`, point WKB);
  `geos` and `geoarrow` are unused; `sf` is a Suggest of GiottoClass and
  Giotto (and used, undeclared, in GiottoDisk).

## Proposal

Vector geometry is stored as data, not a pointer: points as `x_index,
y_index` columns, everything else with a WKB `geom` column too (ADR 0020's
classes), the same columns in memory and on disk.

Terra stays a dependency: for rasters and images, for ingestion (readers
parse, validate and repair geometry with terra as now, then store WKB), and
at the vector-raster boundary (`rasterize`, `extract` against an image,
`mask`), where a `SpatVector` is built from WKB on the spot. What changes is
storage, and operations on stored geometry: in memory `geos` (works on WKB
directly, STRtree index, the full predicate / set-operation set) with `wk`
for coordinate access and transforms; on disk DuckDB / sedona as now.

Attributes stop living inside the geometry: they are the `data.table`'s
other columns.

## Phases

Each phase lands with parity tests against the terra result it replaces.

1. **Format behind the accessors** (with ADR 0020 phase 1): classes hold
   WKB; `getPolygonInfo(..., return_giottoPolygon = FALSE)` and other
   terra-returning accessors build a `SpatVector` on request, so consumers
   keep working.
2. **Serialization:** drop the `.shp` round trip, `wrap()`/`unwrap()` for
   workers, and the packed classes (legacy RDS kept readable).
3. **Coordinates and transforms:** `geom`/`crds`/`centroids`/`expanse` and
   shift/flip/spin/rescale/affine/shear on WKB via `wk` / `geos`.
4. **Predicates and set ops:** `spatRelate()` in memory, crop, binary ops,
   dissolve, buffer, hull, voronoi via `geos`.
5. **Overlap:** points-in-polygon through an index (`geos` STRtree) instead
   of rasterize + extract; measure against the current path before
   switching (memory: terra overlap per tile is dominated by WKB decode).
6. **Downstream:** Giotto readers and analyses, GiottoVisuals (already reads
   coordinates as tables), GiottoLens `push_polygons`; GiottoDisk drops its
   terra decode of WKB where `wk` suffices.

## Decided (2026-12-21)

- Terra stays for ingestion and rasters; only storage, and operations on
  stored geometry, leave it. Validity repair stays terra's, at ingestion.

## Open questions

- `geos` as an Import of GiottoClass (it needs the GEOS system library, as
  terra and sf already do) or a Suggest behind an engine option?
- `sf` or `geos` as the one in-memory engine? `sf` is already a Suggest, but
  converts through its own classes; `geos` works on WKB.
- Which `SpatVector`-signature methods stay as conveniences (accepting a
  `SpatVector` input) after terra is no longer the storage?

## References

- ADR 0020 (one geometry slot).
- GiottoDisk `.geom_parquet_frame()`, `storeWrite` point path (WKB via `wk`).
- Snapshot of in-memory terra content loads dead (known bug).
