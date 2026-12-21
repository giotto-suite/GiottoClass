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
- `geos` is an Import of GiottoClass: the in-memory engine for stored
  geometry, not an option.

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

Reading a polygon file straight to WKB plus an ID column (same 500k
polygons; vapour 0.20 with GDAL 3.8.5, an I/O library with no geometry
operations):

| file | terra | sf | vapour |
|---|---|---|---|
| GeoPackage, 245 MB | 2.86 | 3.84 | **1.57** |
| GeoJSON, 597 MB | 23.4 | **18.7** | 42.8 |

vapour reads geometry and attributes in separate calls, and GeoJSON has no
index, so it parses the file twice (19.3 s geometry, 19.1 s fields); one
pass matches sf. It is a candidate for ingestion of indexed formats only,
and terra stays the ingestion path for now.

## Open questions
- Which `SpatVector`-signature methods stay as conveniences (accepting a
  `SpatVector` input) after terra is no longer the storage?

## References

- ADR 0020 (one geometry slot).
- GiottoDisk `.geom_parquet_frame()`, `storeWrite` point path (WKB via `wk`).
- Snapshot of in-memory terra content loads dead (known bug).
