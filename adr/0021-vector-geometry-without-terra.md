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
   WKB; accessors that return a `SpatVector` today build one on request for
   one release, with a deprecation pointing at the geometry class.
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
7. **API:** methods with a `SpatVector` signature (spatRelate, binary ops,
   calculateOverlap, XY, affine, shear, remapIDs, crop of binpoints) move to
   the geometry classes; `SpatVector` methods remain only on constructors
   and setters.

## Decided (2026-12-21)

- Terra stays for ingestion and rasters; only storage, and operations on
  stored geometry, leave it. Validity repair stays terra's, at ingestion.
- `geos` is an Import of GiottoClass: the in-memory engine for stored
  geometry, not an option.
- `SpatVector` leaves the API where possible: methods take and return the
  suite's own geometry classes (ADR 0020), because those are
  storage-agnostic: the same handle holds an in-memory `data.table` or a
  store, so one method serves both and dispatch picks the engine. A
  `SpatVector` is always in memory and always terra. It is accepted where
  geometry enters (constructors, setters, readers) and produced only on
  request (`as.terra()`, the vector-raster boundary).

- Storage moves first (2026-12-22): `wkbPolygon` holds the WKB table.
  `x[]` returns the table, not a `SpatVector`, as `spatLocsObj`'s does;
  `as.terra()` builds a `SpatVector` where terra is still needed.
- With storage first, the frequent operations leave terra in the same
  step: the affine transforms run on the WKB through wk (a transform's
  matrix is read off three probe points, so each keeps terra's exact
  conventions), areas and extents through geos. Measured from WKB, parse
  included, 500k polygons: centroids 1.78 s terra vs 0.38 s geos, area
  0.73 vs 0.22, extent 0.70 vs 0.25, shift back to WKB 1.82 vs 0.13 (wk),
  crop to a box 1.22 vs 0.26.
- A cell's point is computed with terra where a `SpatVector` enters: GEOS
  refuses centroids of rings it cannot orient (fewer than 4 points), which
  input may hold before `makeValid()`.

- Feature points get the table treatment with no WKB (2026-12-22):
  `giottoPoints` holds `feat_ID`, `x_index`, `y_index` and attributes, the
  columns GiottoDisk's points stores keep since they dropped WKB; a
  `spatLocsObj`-like table keyed by `feat_ID`. Geometry is built only when
  an engine needs it. Measured on 2M points: a box filter on the columns
  0.019 s; terra `vect()` from x, y 1.32 s vs from WKB 1.89 s; geos points
  from x, y 0.43 s vs from WKB 0.19 s (per-point R overhead in
  `geos_make_point()`); 31 MB of columns vs 168 MB of WKB. Point-in-polygon
  work indexes the polygons and tests the points' coordinates rather than
  building point geometries.
- Spatial operations dispatch on an engine (2026-12-22): one
  `giotto.spatial_engine` option replaces GiottoDisk's
  `giottodisk.spatial_query_engine`; a call's `engine =` wins. In memory:
  geos, terra; with GiottoDisk: duckdb and sedona, which read an in-memory
  WKB table as they read parquet. `auto` picks by where the data lives.

## Engine measurements

500k cell-like polygons (24 vertices, 197 MB of WKB), 2M points; terra
1.9.27, sf 1.0.24 (both GEOS 3.13), geos 0.2.5 (bundled GEOS 3.11.1 via
libgeos); seconds, one run, every engine returned the same hits:

| from WKB | terra | sf | geos |
|---|---|---|---|
| parse | 0.70 | 1.80 | **0.29** |
| centroids | 1.08 | 1.76 | **0.19** |
| area | 0.05 | 0.98 | **0.02** |
| back to WKB | 0.98 | 0.78 | **0.16** |
| intersects a box (crop) | 0.56 | 2.20 | **0.07** |
| points in polygons (incl. building the index) | 3.37 | 9.94 | **2.44** |

geos was fastest on every operation; sf slowest on most. Installed: geos
1.4 MB plus libgeos 43 MB (GEOS bundled, no system library), terra 141 MB,
sf 94 MB. `geos_geometry` is itself an external pointer, so it is the
engine, never the storage: WKB is parsed per operation (0.29 s / 500k).

## Alternatives considered

- **sf as the in-memory engine** — slowest on most operations above, and
  converts through its own classes.
- **vapour for ingestion** (GDAL I/O to WKB, no operations) — faster than
  terra on GeoPackage (1.57 s vs 2.86 s for the same polygons) but twice as
  slow on GeoJSON, which it parses once for geometry and again for
  attributes; terra already reads every format the readers need.

## References

- ADR 0020 (one geometry slot).
- GiottoDisk `.geom_parquet_frame()`, `storeWrite` point path (WKB via `wk`).
- Snapshot of in-memory terra content loads dead (known bug).
