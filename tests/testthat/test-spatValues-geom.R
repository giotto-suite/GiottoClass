# spatValues(): polygon geometry as the value "geom", keys across spatial
# units joined by `unit_join`, and the carrier an object's coordinator picks.

g <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
sv <- function(...) spatValues(g, ..., verbose = FALSE)
geom_key <- function(u) svkey("geom", poly_info = u, spat_unit = u)

test_that("geom reads a polygon's geometry as WKB", {
    got <- sv(feats = "geom", poly_info = "z0")
    poly <- getPolygonInfo(g, "z0")
    expect_named(got, c("cell_ID", "geom"))
    expect_identical(got$cell_ID, poly$poly_ID)
    expect_type(got$geom[[1L]], "raw")
    back <- terra::vect(got$geom, crs = "")
    expect_equal(terra::geom(back), terra::geom(poly), ignore_attr = TRUE)
})

test_that("geom is read in the space", {
    g <- suppressMessages(spin(g, angle = 90, space = "rot"))
    got <- spatValues(g, feats = "geom", poly_info = "z0", space = "rot",
        verbose = FALSE)
    expect_equal(as.vector(terra::ext(terra::vect(got$geom, crs = ""))),
        as.vector(terra::ext(getPolygonInfo(g, "z0", space = "rot"))))
})

test_that("geom sits beside values from the same unit", {
    got <- sv(svkey = list(svkey("leiden_clus", spat_unit = "aggregate"),
        geom_key("aggregate")))
    expect_named(got, c("cell_ID", "leiden_clus", "geom"))
    expect_false(anyNA(got$leiden_clus))
})

test_that("unit_join joins units full, inner, or onto one unit", {
    keys <- list(z0 = geom_key("z0"), z1 = geom_key("z1"))
    ids0 <- spatIDs(g, spat_unit = "z0")
    ids1 <- spatIDs(g, spat_unit = "z1")
    full <- sv(svkey = keys)
    expect_named(full, c("cell_ID", "z0_geom", "z1_geom"))
    expect_setequal(full$cell_ID, union(ids0, ids1))
    expect_setequal(sv(svkey = keys, unit_join = "inner")$cell_ID,
        intersect(ids0, ids1))
    expect_identical(sv(svkey = keys, unit_join = "z1")$cell_ID, ids1)
    expect_error(sv(svkey = keys, unit_join = "nope"), "one of the call's")
})

test_that("a view resolves on its own unit and narrows every unit", {
    g <- suppressMessages(subset(g, leiden_clus == 1, spat_unit = "aggregate",
        view = "c1"))
    keep <- spatValues(g, feats = "leiden_clus", spat_unit = "aggregate",
        view = "c1", verbose = FALSE)$cell_ID
    got <- spatValues(g, svkey = list(
        clus = svkey("leiden_clus", spat_unit = "aggregate"),
        z0 = geom_key("z0")), view = "c1", unit_join = "z0", verbose = FALSE)
    expect_setequal(got$cell_ID, intersect(keep, spatIDs(g, spat_unit = "z0")))
    expect_false(anyNA(got$leiden_clus))
})

test_that("an object in memory reads into a data.table for any output", {
    expect_s3_class(sv(feats = "geom", poly_info = "z0", output = "duckdb"),
        "data.table")
    expect_error(valuesCarrier(dataTableCoordinator(), output = "duckdb"),
        "provided by GiottoDisk")
})

test_that("a read that fails after its slot is found reports its own error", {
    g <- suppressMessages(subset(g, leiden_clus == 1, spat_unit = "aggregate",
        view = "c1"))
    # the view cannot resolve on z0; that used to read as "not found"
    expect_error(spatValues(g, feats = "geom", poly_info = "z0",
        spat_unit = "z0", view = "c1", verbose = FALSE),
        "filter step reads spat_unit 'aggregate'")
})
