# remapCellIDs(): the one way a child's cell IDs become `sample::id`.

.mk_remap_giotto <- function() {
    m <- matrix(1, nrow = 2, ncol = 3,
        dimnames = list(c("f1", "f2"), c("c1", "c2", "c3")))
    sl <- data.frame(sdimx = 1:3, sdimy = 1:3, cell_ID = c("c1", "c2", "c3"))
    createGiottoObject(expression = m, spatial_locs = sl, verbose = FALSE)
}

.mk_remap_net <- function() {
    full <- igraph::make_ring(3)
    igraph::V(full)$name <- c("c1", "c2", "c3")
    trimmed <- igraph::delete_edges(full, igraph::E(full)[1])
    createSpatNetObj(network = trimmed, unfiltered = full, name = "net")
}

test_that("prefix is a required string without the separator", {
    expect_error(remapCellIDs("c1"), "`prefix` is required")
    expect_error(remapCellIDs("c1", prefix = NULL))
    expect_error(remapCellIDs("c1", prefix = c("a", "b")))
    expect_error(remapCellIDs("c1", prefix = ""))
    expect_error(remapCellIDs("c1", prefix = "a::b"), "cannot contain")
})

test_that("character IDs gain the prefix", {
    expect_identical(remapCellIDs(c("c1", "c2"), prefix = "a"),
        c("a::c1", "a::c2"))
    expect_identical(remapCellIDs(character(), prefix = "a"), character())
})

test_that("data.tables are rewritten without touching the child", {
    g <- .mk_remap_giotto()
    sl <- getSpatialLocations(g, output = "spatLocsObj")
    before <- data.table::copy(sl[])

    out <- remapCellIDs(sl, prefix = "a")
    expect_s4_class(out, "spatLocsObj")
    expect_identical(out[]$cell_ID, c("a::c1", "a::c2", "a::c3"))
    expect_identical(out[]$sdimx, before$sdimx)
    # the table is shared with the object it came from, so it must be copied
    expect_identical(sl[]$cell_ID, before$cell_ID)
    expect_identical(spatIDs(g), c("c1", "c2", "c3"))

    cm <- getCellMetadata(g, output = "cellMetaObj")
    expect_identical(spatIDs(remapCellIDs(cm, prefix = "a")),
        c("a::c1", "a::c2", "a::c3"))
    expect_identical(spatIDs(cm), c("c1", "c2", "c3"))
})

test_that("matrices remap the cell axis only", {
    g <- .mk_remap_giotto()
    e <- remapCellIDs(getExpression(g, output = "exprObj"), prefix = "a")
    expect_identical(colnames(e[]), c("a::c1", "a::c2", "a::c3"))
    expect_identical(rownames(e[]), c("f1", "f2"))

    coords <- matrix(0, nrow = 3, ncol = 2,
        dimnames = list(c("c1", "c2", "c3"), c("Dim.1", "Dim.2")))
    d <- createDimObj(coordinates = coords, name = "pca", method = "pca")
    d <- remapCellIDs(d, prefix = "a")
    expect_identical(rownames(d[]), c("a::c1", "a::c2", "a::c3"))
    expect_identical(colnames(d[]), c("Dim.1", "Dim.2"))
})

test_that("a spatial network remaps both the filtered and unfiltered graph", {
    sn <- remapCellIDs(.mk_remap_net(), prefix = "a")
    want <- c("a::c1", "a::c2", "a::c3")
    expect_identical(names(igraph::V(sn@network)), want)
    expect_identical(names(igraph::V(sn@unfiltered)), want)
    # edges are by index, so the structure is unchanged
    expect_identical(igraph::ecount(sn@network), 2)
    expect_identical(igraph::ecount(sn@unfiltered), 3)
})

test_that("an empty slot stays empty", {
    sn <- .mk_remap_net()
    sn@unfiltered <- NULL
    expect_null(remapCellIDs(sn, prefix = "a")@unfiltered)
})

test_that("a polygon set prefixes its geometry, centroids, cache and overlaps", {
    gp <- GiottoData::loadSubObjectMini("giottoPolygon")
    gp <- centroids(gp, append_gpolygon = TRUE)
    ids <- spatIDs(gp)
    out <- remapCellIDs(gp, prefix = "a")

    want <- paste0("a::", ids)
    expect_identical(spatIDs(out), want)
    expect_setequal(terra::values(out@spatVector)$poly_ID, want)
    expect_setequal(terra::values(out@spatVectorCentroids)$poly_ID, want)
    for (o in Filter(function(o) inherits(o, "overlapPointDT"), out@overlaps)) {
        expect_true(all(startsWith(o@spat_ids, "a::")))
    }
    # the polygons read from are untouched
    expect_identical(spatIDs(gp), ids)
    expect_setequal(terra::values(gp@spatVector)$poly_ID, ids)
})

test_that("intensity overlaps prefix their poly_ID column", {
    gp <- giottoPolygon()
    o <- GiottoClass:::.create_overlap_intensity_dt(
        data.table::data.table(poly_ID = c("c1", "c2"), img = c(1, 2)))
    out <- remapCellIDs(gp, o, prefix = "a")
    expect_identical(out@data$poly_ID, c("a::c1", "a::c2"))
    expect_identical(o@data$poly_ID, c("c1", "c2"))
})
