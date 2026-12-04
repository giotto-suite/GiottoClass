# The keys walk behind objManifest() (adr/0011): position keys, levels of
# detail, the table output, the giottoMulti records, and list_*() over it.

g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)

.mk_minimal <- function(ncell, nfeat) {
    m <- matrix(0, nrow = nfeat, ncol = ncell)
    rownames(m) <- paste0("f", seq_len(nfeat))
    colnames(m) <- paste0("c", seq_len(ncell))
    createGiottoObject(expression = m, verbose = FALSE)
}

test_that("the keys level reads keys and class only, and records its level", {
    m <- objManifest(g, detail = "keys")
    expect_identical(m$detail, "keys")
    rec <- m$slots$expression[[1L]]
    expect_named(rec, c("keys", "class"))
    # a full manifest leaves the level out, as it always has
    expect_null(objManifest(g)$detail)
})

test_that("slots = limits the walk", {
    m <- objManifest(g, slots = c("expression", "view"), detail = "keys")
    expect_identical(names(m$slots), "expression")
    expect_error(objManifest(g, slots = "nope"), "unknown slot")
})

test_that("the table output is one row per record, keys by default", {
    dt <- objManifest(g, output = "data.table")
    expect_s3_class(dt, "data.table")
    expect_identical(names(dt), c("slot", "reduction", "spat_unit",
        "feat_type", "reduction_method", "nn_type", "name", "class"))
    expect_identical(dt[slot == "expression"]$name,
        c("raw", "normalized", "scaled"))
    expect_identical(dt[slot == "dimension_reduction" & name == "pca"]$reduction,
        "cells")
})

test_that("contents reports cached IDs and columns, and unread for stores", {
    m <- objManifest(g, slots = c("expression", "cell_metadata"),
        detail = "contents")
    e <- m$slots$expression[[1L]]
    expect_identical(e$dims, dim(g@expression$cell$rna$normalized[]))
    expect_identical(e$feat_ids, featIDs(g))
    cm <- m$slots$cell_metadata[[1L]]
    expect_true("leiden_clus" %in% cm$columns)
    expect_null(m$slots$expression[[1L]]$fingerprint)
    # a payload this package cannot read without a query is named, not read
    store <- structure(list(), class = "dataStore")
    expect_identical(.manifest_matrix_ids(store, "feat_ids", "cell_ids"),
        list(unread = c("dims", "feat_ids", "cell_ids")))
})

test_that("manifestDiff compares fingerprints only between full manifests", {
    full <- objManifest(g)
    expect_identical(manifestDiff(objManifest(g, detail = "keys"), full)$summary,
        "no state change")
    expect_identical(
        manifestDiff(objManifest(g, detail = "contents"), full)$summary,
        "no state change")
    # presence is still compared
    g2 <- g
    g2@expression$cell$rna$scaled <- NULL
    d <- manifestDiff(objManifest(g, detail = "keys"),
        objManifest(g2, detail = "keys"))
    expect_match(d$summary, "expression removed: scaled")
})

test_that("list_*() report the same rows as the slots on a giotto", {
    # the deprecated functions themselves
    rlang::local_options(lifecycle_verbosity = "quiet")
    expect_identical(as.data.frame(list_expression(g)), data.frame(
        spat_unit = "cell", feat_type = "rna",
        name = c("raw", "normalized", "scaled")))
    expect_identical(list_dim_reductions_names(g, spat_unit = "cell",
        feat_type = "rna", dim_type = "pca"), c("pca", "custom_pca"))
    expect_null(list_spatial_grids(g))
    expect_identical(list_images(g, img_type = "largeImage")$name,
        c("alignment", "image"))
})

# giottoMulti ####

test_that("a multi's records are stored, assemblable and per-sample", {
    mg <- createGiottoMulti(list(a = g, b = g))
    dt <- objManifest(mg, output = "data.table")
    expect_true(all(c("source", "sample") %in% names(dt)))
    # joint expression is assemblable through the mapping's values axis
    ex <- dt[slot == "expression"]
    expect_identical(ex$name, "raw")
    expect_identical(ex$source, "assemblable")
    # a sample's own PCA and NN network are not records of the multi
    expect_false(any(dt$slot %in% c("dimension_reduction", "nn_network")))
    # spatial content is one record per sample
    sl <- dt[slot == "spatial_locs"]
    expect_identical(sl$sample, c("a", "b"))
    expect_identical(unique(sl$source), "sample")
})

test_that("assemblable records carry contributors, join and unsatisfiable", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    names(g2@expression$cell$rna) <- "counts"
    mg <- createGiottoMulti(list(a = g1, b = g2))
    m <- objManifest(mg, slots = "expression", detail = "keys")
    rec <- m$slots$expression[[1L]]
    expect_identical(rec$contributors, c("a", "b"))
    expect_identical(rec$join, "inner")
    expect_identical(rec$unsatisfiable, "b")
})

test_that("a stored joint record shadows the assemblable one", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    dt <- objManifest(mg, slots = "expression", output = "data.table")
    expect_identical(dt$source, "stored")
})

test_that("contents on a multi are in sample::id form, after the subset", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- suppressMessages(subset(mg, cells = c("a::c1", "b::c2")))
    m <- objManifest(mg, slots = c("expression", "spatial_locs"),
        detail = "contents")
    expect_identical(m$slots$expression[[1L]]$cell_ids, c("a::c1", "b::c2"))
    expect_identical(m$slots$spatial_locs[[1L]]$cell_ids, "a::c1")
})

test_that("an outer join's contents list every feature and the measured columns", {
    g1 <- .mk_minimal(5, 4)
    m2 <- matrix(1, nrow = 3, ncol = 3,
        dimnames = list(paste0("f", 1:3), paste0("c", 1:3)))
    mg <- suppressMessages(createGiottoMulti(list(a = g1,
        b = createGiottoObject(expression = m2, verbose = FALSE))))
    suppressMessages(gmultiMapping(mg, "join", "rna") <- "outer")
    m <- objManifest(mg, slots = c("expression", "feat_metadata"),
        detail = "contents")
    expect_identical(m$slots$expression[[1L]]$feat_ids, paste0("f", 1:4))
    expect_true(all(c("measured_a", "measured_b") %in%
        m$slots$feat_metadata[[1L]]$columns))
})

test_that("a sample's content the mapping does not map has no record", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit") <- list(unit = c(a = "cell", b = "cell"))
    dt <- objManifest(mg, slots = "spatial_locs", output = "data.table")
    # read back under the mapping's handle
    expect_identical(unique(dt$spat_unit), "unit")
})

test_that("list_*() on a multi report what its getters return", {
    # the deprecated functions themselves
    rlang::local_options(lifecycle_verbosity = "quiet")
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_identical(list_expression_names(mg, "cell", "rna"), "raw")
    expect_identical(getExpression(mg, name = "raw")@name, "raw")
    expect_identical(list_spatial_locations_names(mg, spat_unit = "cell"),
        "raw")
    expect_null(list_spatial_networks(mg))
})

test_that("a full manifest of a multi fingerprints assemblable records", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    before <- objManifest(mg)
    expect_type(before$slots$expression[[1L]]$fingerprint, "character")
    mg2 <- suppressWarnings(setSpatialLocations(mg,
        spatShift(getSpatialLocations(mg, samples = "a")$a, dx = 1),
        sample = "a"))
    d <- manifestDiff(before, objManifest(mg2))
    expect_match(d$summary, "spatial locations raw modified")
})

test_that("spatValues rules slots out from the contents level", {
    mg <- createGiottoMulti(list(a = g, b = g))
    # a metadata column is in no expression record, so the joint matrix is
    # never assembled to look for it
    expect_false(.sv_contents_may_hold(mg, "cell expression", "leiden_clus",
        FALSE, "cell", "rna"))
    expect_true(.sv_contents_may_hold(mg, "cell metadata", "leiden_clus",
        FALSE, "cell", "rna"))
    expect_true(.sv_contents_may_hold(mg, "cell expression", "Gfap",
        FALSE, "cell", "rna"))
    # a scoped search takes any match, an unscoped one needs every name
    expect_false(.sv_contents_may_hold(g, "cell expression",
        c("Gfap", "nope"), FALSE, "cell", "rna"))
    expect_true(.sv_contents_may_hold(g, "cell expression",
        c("Gfap", "nope"), TRUE, "cell", "rna"))
    vals <- spatValues(mg, feats = "leiden_clus", verbose = FALSE)
    expect_identical(nrow(vals), 1248L)
})

test_that("objManifest filters records by their keys", {
    dt <- objManifest(g, slots = "dimension_reduction",
        reduction_method = "umap", output = "data.table")
    expect_identical(dt$name, c("umap", "custom_umap"))
    # a record without the filtered key is left out
    m <- objManifest(g, spat_unit = "cell", detail = "keys")
    expect_false(any(c("images", "spatial_info") %in% names(m$slots)))
    expect_identical(objManifest(g, slots = "expression", name = "raw",
        output = "data.table")$name, "raw")
    expect_error(objManifest(g, what = 1), "unknown argument")
})
