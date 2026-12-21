# remapIDs(): namespaces (a child's cell IDs as `sample::id`) and renames.

.mk_remap_giotto <- function() {
    m <- matrix(1, nrow = 2, ncol = 3,
        dimnames = list(c("f1", "f2"), c("c1", "c2", "c3")))
    sl <- data.frame(x_index = 1:3, y_index = 1:3, cell_ID = c("c1", "c2", "c3"))
    createGiottoObject(expression = m, spatial_locs = sl, verbose = FALSE)
}

.mk_remap_net <- function() {
    full <- igraph::make_ring(3)
    igraph::V(full)$name <- c("c1", "c2", "c3")
    trimmed <- igraph::delete_edges(full, igraph::E(full)[1])
    createSpatNetObj(network = trimmed, unfiltered = full, name = "net")
}

test_that("one mode is given; a namespace is a string without the separator", {
    expect_error(remapIDs("c1"), "give one of")
    expect_error(remapIDs("c1", namespace = "a", rename = c(c1 = "x")),
        "give one of")
    expect_error(remapIDs("c1", namespace = c("a", "b")))
    expect_error(remapIDs("c1", namespace = ""))
    expect_error(remapIDs("c1", namespace = "a::b"), "cannot contain")
})

test_that("character IDs gain the namespace", {
    expect_identical(remapIDs(c("c1", "c2"), namespace = "a"),
        c("a::c1", "a::c2"))
    expect_identical(remapIDs(character(), namespace = "a"), character())
})

test_that("data.tables are rewritten without touching the child", {
    g <- .mk_remap_giotto()
    sl <- getSpatialLocations(g, output = "spatLocsObj")
    before <- data.table::copy(sl[])

    out <- remapIDs(sl, namespace = "a")
    expect_s4_class(out, "spatLocsObj")
    expect_identical(out[]$cell_ID, c("a::c1", "a::c2", "a::c3"))
    expect_identical(out[]$x_index, before$x_index)
    # the table is shared with the object it came from, so it must be copied
    expect_identical(sl[]$cell_ID, before$cell_ID)
    expect_identical(spatIDs(g), c("c1", "c2", "c3"))

    cm <- getCellMetadata(g, output = "cellMetaObj")
    expect_identical(spatIDs(remapIDs(cm, namespace = "a")),
        c("a::c1", "a::c2", "a::c3"))
    expect_identical(spatIDs(cm), c("c1", "c2", "c3"))
})

test_that("matrices remap the cell axis only", {
    g <- .mk_remap_giotto()
    e <- remapIDs(getExpression(g, output = "exprObj"), namespace = "a")
    expect_identical(colnames(e[]), c("a::c1", "a::c2", "a::c3"))
    expect_identical(rownames(e[]), c("f1", "f2"))

    coords <- matrix(0, nrow = 3, ncol = 2,
        dimnames = list(c("c1", "c2", "c3"), c("Dim.1", "Dim.2")))
    d <- createDimObj(coordinates = coords, name = "pca", method = "pca")
    d <- remapIDs(d, namespace = "a")
    expect_identical(rownames(d[]), c("a::c1", "a::c2", "a::c3"))
    expect_identical(colnames(d[]), c("Dim.1", "Dim.2"))
})

test_that("a spatial network remaps both the filtered and unfiltered graph", {
    sn <- remapIDs(.mk_remap_net(), namespace = "a")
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
    expect_null(remapIDs(sn, namespace = "a")@unfiltered)
})

test_that("a polygon set prefixes its geometry, centroids, cache and overlaps", {
    gp <- GiottoData::loadSubObjectMini("giottoPolygon")
    gp <- centroids(gp, append_gpolygon = TRUE)
    ids <- spatIDs(gp)
    out <- remapIDs(gp, namespace = "a")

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

test_that("intensity overlaps namespace their poly_ID column", {
    gp <- giottoPolygon()
    o <- GiottoClass:::.create_overlap_intensity_dt(
        data.table::data.table(poly_ID = c("c1", "c2"), img = c(1, 2)))
    out <- remapIDs(gp, o, namespace = "a")
    expect_identical(out@data$poly_ID, c("a::c1", "a::c2"))
    expect_identical(o@data$poly_ID, c("c1", "c2"))
})


# renames ------------------------------------------------------------------ #

test_that("a rename is a named vector of unique IDs", {
    expect_error(remapIDs("c1", rename = "x"), "named character")
    expect_error(remapIDs("c1", rename = c(c1 = "x", c2 = "x")),
        "named character")
    # a rename changes a namespace but never adds or nests one
    expect_error(remapIDs("c1", rename = c(c1 = "a::x")), "only to change")
    expect_error(remapIDs("a::c1", rename = c("a::c1" = "b::a::c1")),
        "only to change")
    expect_identical(remapIDs(c("a::c1", "b::c1"),
        rename = c("a::c1" = "ctrl::c1")), c("ctrl::c1", "b::c1"))
    expect_error(remapIDs("c1", namespace = "a", ids = "feat"),
        "only cell IDs")
})

test_that("character IDs rename what matches and refuse merges", {
    expect_identical(remapIDs(c("c1", "c2", "c1"), rename = c(c1 = "x")),
        c("x", "c2", "x"))
    expect_identical(remapIDs(c("c1", "c2"), rename = c(c2 = "c1", c1 = "c2")),
        c("c2", "c1"))
    expect_error(remapIDs(c("c1", "c2"), rename = c(c1 = "c2")),
        "already in use: c2")
})

test_that("a giotto object renames a spatial unit's cells everywhere", {
    local({
        g <- .mk_remap_giotto()
        g <- remapIDs(g, rename = c(c2 = "cell_2"))
        want <- c("c1", "cell_2", "c3")
        expect_identical(spatIDs(g), want)
        expect_identical(colnames(getExpression(g, output = "matrix")), want)
        expect_identical(pDataDT(g)$cell_ID, want)
        expect_identical(getSpatialLocations(g, output = "data.table")$cell_ID,
            want)
        expect_error(remapIDs(g, rename = c(c1 = "c3")), "already in use")
        expect_error(remapIDs(g, namespace = "a"), "takes no namespace")
    })
})

test_that("a giotto object renames a feature type's features everywhere", {
    local({
        g <- .mk_remap_giotto()
        g <- remapIDs(g, ids = "feat", rename = c(f1 = "F1"))
        expect_identical(featIDs(g), c("F1", "f2"))
        expect_identical(rownames(getExpression(g, output = "matrix")),
            c("F1", "f2"))
        expect_identical(fDataDT(g)$feat_ID, c("F1", "f2"))
    })
})

test_that("a rename reaches disk-backed polygons and points as they are read", {
    skip_if_not_installed("GiottoDisk")
    store <- function(df) {
        GiottoDisk::storeWrite(GiottoDisk::parquetGeomStore(),
            terra::vect(df, geom = c("x", "y"), crs = ""))
    }
    local({
        g <- .mk_remap_giotto()
        gp <- new("giottoPolygon", name = "cell",
            spatVector = store(data.frame(x = 1:3, y = 1:3,
                poly_ID = c("c1", "c2", "c3"))))
        pts <- new("giottoPoints", feat_type = "rna",
            spatVector = store(data.frame(x = 1:4, y = 1:4,
                feat_ID = c("f1", "f2", "f1", "f2"))))
        g <- setPolygonInfo(g, gp, verbose = FALSE, initialize = FALSE)
        g <- setFeatureInfo(g, pts, verbose = FALSE, initialize = FALSE)
        g <- remapIDs(g, rename = c(c2 = "cell_2"))
        g <- remapIDs(g, ids = "feat", rename = c(f1 = "F1"))
        poly <- getPolygonInfo(g, return_giottoPolygon = TRUE)
        expect_setequal(spatIDs(poly, use_cache = FALSE),
            c("c1", "cell_2", "c3"))
        pt <- getFeatureInfo(g, return_giottoPoints = TRUE)
        got <- dplyr::collect(GiottoDisk::storeRead(pt@spatVector,
            output = "query"))
        expect_setequal(got$feat_ID, c("F1", "f2"))
        # the files are untouched
        expect_setequal(spatIDs(gp, use_cache = FALSE), c("c1", "c2", "c3"))
    })
})

# giotto $<- and multi children ---------------------------------------------- #

test_that("gobject $<- annotates by cell ID or by row", {
    g <- .mk_remap_giotto()
    # by row, in pDataDT() order
    g$one <- "x"
    expect_identical(pDataDT(g)$one, rep("x", 3L))
    expect_error(g$bad <- 1:2, "2 values for 3 cells")
    # by name, whatever the order; missing cells are NA
    g$score <- c(c3 = 3, c1 = 1)
    expect_identical(pDataDT(g)$score, c(1, NA, 3))
    expect_error(g$cell_ID <- paste0("x", 1:3), "renaming cells")
    # another object sharing the table is not changed
    g2 <- g
    g2$grp <- letters[1:3]
    expect_false("grp" %in% names(pDataDT(g)))
    expect_identical(g$cell_ID, c("c1", "c2", "c3"))
})

test_that("a multi refuses children whose cell IDs carry a namespace", {
    plain <- .mk_remap_giotto()
    m <- matrix(1, nrow = 2, ncol = 3,
        dimnames = list(c("f1", "f2"), c("s1::c1", "s1::c2", "s1::c3")))
    ns <- createGiottoObject(expression = m, verbose = FALSE)
    expect_error(createGiottoMulti(list(a = plain, b = ns)),
        "child 'b' has cell IDs in a namespace")
    mg <- createGiottoMulti(list(a = plain))
    expect_error(mg[["b"]] <- ns, "child 'b' has cell IDs")
})

# giottoMulti: child and joint together ------------------------------------- #

.mk_remap_multi <- function() {
    mg <- createGiottoMulti(list(a = .mk_remap_giotto(),
        b = .mk_remap_giotto()))
    # joint results, as an analysis on the multi would leave them
    mg <- setExpression(mg, getExpression(mg), name = "joint",
        verbose = FALSE)
    cm <- getCellMetadata(mg, output = "data.table")
    cm[, grp := seq_len(.N)]
    setCellMetadata(mg, x = createCellMetaObj(cm), verbose = FALSE)
}

test_that("a multi renames one sample's cells in its child and joint slots", {
    mg <- .mk_remap_multi()
    mg <- suppressMessages(subset(mg, cells = c("a::c1", "a::c2", "b::c2")))
    out <- remapIDs(mg, rename = c(c2 = "cell_2"), sample = "a")

    expect_identical(spatIDs(out[["a"]]), c("c1", "cell_2", "c3"))
    expect_identical(spatIDs(out[["b"]]), c("c1", "c2", "c3"))
    joint <- colnames(getExpression(out, name = "joint", output = "matrix"))
    expect_true(all(c("a::cell_2", "b::c2") %in% joint))
    expect_false("a::c2" %in% joint)
    expect_identical(getCellMetadata(out, output = "data.table")[
        cell_ID == "a::cell_2", grp], 2L)
    # the subset is kept, renamed
    expect_identical(spatIDs(out), c("a::c1", "a::cell_2", "b::c2"))
    # IDs may be given as the multi reads them
    out2 <- remapIDs(mg, rename = c("a::c2" = "a::cell_2"), sample = "a")
    expect_identical(spatIDs(out2), spatIDs(out))
})

test_that("a multi cell rename names one sample and stays in it", {
    mg <- .mk_remap_multi()
    expect_error(remapIDs(mg, rename = c(c2 = "x")), "give `sample =`")
    expect_error(remapIDs(mg, rename = c(c2 = "x"), sample = "nope"),
        "unknown")
    expect_error(remapIDs(mg, rename = c("b::c2" = "x"), sample = "a"),
        "another sample's prefix")
    expect_error(remapIDs(mg, rename = c(c2 = "c3"), sample = "a"),
        "already in use")
    expect_error(remapIDs(mg, namespace = "z"), "names\\(\\)")
})

test_that("a multi renames a feature in every sample and its joint slots", {
    mg <- .mk_remap_multi()
    out <- remapIDs(mg, ids = "feat", rename = c(f1 = "F1"))
    expect_identical(featIDs(out[["a"]]), c("F1", "f2"))
    expect_identical(featIDs(out[["b"]]), c("F1", "f2"))
    expect_identical(rownames(getExpression(out, name = "joint",
        output = "matrix")), c("F1", "f2"))
    expect_identical(featIDs(out), c("F1", "f2"))
    # the subset is kept, renamed
    sub <- suppressMessages(subset(mg, features = "f1"))
    expect_identical(featIDs(remapIDs(sub, ids = "feat",
        rename = c(f1 = "F1"))), "F1")
    expect_error(remapIDs(mg, ids = "feat", rename = c(f1 = "F1"),
        sample = "a"), "takes no `sample`")
})
