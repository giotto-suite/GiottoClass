# getGiotto() and gkey (adr/0012): every manifest record round-trips through
# getGiotto() to what its typed getter returns.

g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)

# a manifest table row as getGiotto() arguments
.row_args <- function(row) {
    a <- as.list(row)[c("slot", .MANIFEST_KEY_FIELDS)]
    a[!vapply(a, function(v) is.na(v), logical(1L))]
}

test_that("every record of a giotto comes back from its position", {
    dt <- objManifest(g, output = "data.table")
    dt <- dt[slot %in% names(.GETGIOTTO_FETCH)]
    expect_gt(nrow(dt), 10L)
    for (i in seq_len(nrow(dt))) {
        a <- .row_args(dt[i])
        got <- do.call(getGiotto, c(list(g), a))
        node <- slot(g, a$slot)
        for (k in .MANIFEST_NESTING[[a$slot]]) node <- node[[a[[k]]]]
        expect_s4_class(got, class(node)[[1L]])
        if (!inherits(got, c("giottoLargeImage", "giottoImage"))) {
            expect_identical(got[], node[], info = paste(unlist(a),
                collapse = "/"))
        }
    }
})

test_that("every record of a multi comes back as its getter returns it", {
    mg <- createGiottoMulti(list(a = g, b = g))
    dt <- unique(objManifest(mg, output = "data.table")[
        slot %in% names(.GETGIOTTO_FETCH)], by = c("slot",
            .MANIFEST_KEY_FIELDS))
    for (i in seq_len(nrow(dt))) {
        a <- .row_args(dt[i])
        got <- do.call(getGiotto, c(list(mg), a))
        want <- .GETGIOTTO_FETCH[[a$slot]](mg, a[-1L])
        # terra objects are copies with their own pointers, so compare what
        # they hold
        flat <- function(x) {
            if (is.list(x) && !isS4(x)) return(lapply(x, flat))
            if (inherits(x, "terraVectData")) return(terra::as.data.frame(x[]))
            if (inherits(x, c("giottoLargeImage", "giottoImage"))) {
                return(objName(x))
            }
            x
        }
        expect_identical(flat(got), flat(want),
            info = paste(unlist(a), collapse = "/"))
    }
})

test_that("defaults fill spat_unit and feat_type where a record has them", {
    expect_s4_class(getGiotto(g, name = "pca"), "dimObj")
    expect_s4_class(getGiotto(g, slot = "images", name = "image"),
        "giottoLargeImage")
})

test_that("ambiguity names the key that separates the candidates", {
    expect_error(getGiotto(g, name = "raw"), "2 subobjects match.*`slot =`")
    expect_error(getGiotto(g, name = "nope"), "nothing matches")
    expect_error(getGiotto(g, slot = "nope"), "unknown slot")
    expect_error(getGiotto(g, name = "raw", what = 1), "unknown argument")
})

test_that("the sample::name shorthand narrows a multi's read", {
    mg <- createGiottoMulti(list(a = g, b = g))
    e <- getGiotto(mg, slot = "expression", name = "a::raw")
    expect_true(all(startsWith(colnames(e[]), "a::")))
    expect_identical(e[], getGiotto(mg, slot = "expression", name = "raw",
        samples = "a")[])
})

test_that("a gkey is identity only and round-trips its string form", {
    k <- gkey(slot = "dimension_reduction", feat_type = "rna", name = "umap",
        reduction_method = "umap")
    expect_s4_class(k, "gkey")
    expect_identical(as.character(k), "@dimension_reduction/rna/umap/umap")
    expect_identical(gkey(as.character(k)), k)
    expect_s4_class(getGiotto(g, key = k), "dimObj")
    expect_s4_class(getGiotto(g, key = "@expression/rna/raw/"), "exprObj")
    expect_identical(as.list(k), list(slot = "dimension_reduction",
        feat_type = "rna", reduction_method = "umap", name = "umap"))

    # names are percent-encoded, so a separator in one survives
    k2 <- gkey(slot = "expression", feat_type = "rna", name = "a/b c")
    expect_identical(as.character(k2), "@expression/rna/a%2Fb%20c/")
    expect_identical(gkey(as.character(k2)), k2)

    expect_error(gkey(slot = "expression", name = "a::raw"), "narrows a read")
    expect_error(gkey(slot = "expression", samples = "a"), "identity only")
    expect_error(gkey(slot = "nope"), "unknown slot")
    expect_error(gkey("@expression/rna/raw/pca"), "no method part")
    # separate keys fill what a key leaves out and take precedence over its
    # own, as a setter's arguments do over a subobject's tags
    expect_s4_class(getGiotto(g, key = "@expression//raw/", spat_unit = "cell",
        feat_type = "rna"), "exprObj")
    expect_s4_class(getGiotto(g, key = "@spatial_locs//raw/",
        feat_type = "rna"), "spatLocsObj")
    expect_identical(getGiotto(g, key = "@expression/rna/raw/",
        name = "normalized")@name, "normalized")
    expect_s4_class(getGiotto(g, key = k, slot = "dimension_reduction",
        name = "pca", reduction_method = "pca"), "dimObj")
})

test_that("gkey's string form is the GiottoLens item key without its item", {
    # @slot/feat_type/name/method/item in GiottoLens; the key is its first four
    item_key <- "@dimension_reduction/rna/pca/pca/Dim.1"
    parts <- strsplit(item_key, "/", fixed = TRUE)[[1L]]
    k <- gkey(paste(parts[1:4], collapse = "/"))
    expect_identical(paste0(as.character(k), "/Dim.1"), item_key)
})

test_that("a verb's defaults never override a key; what the caller gives does", {
    gv <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    p <- kNNNetworkParam(k = 3, output = "data.table")
    ids <- function(dt) unique(c(dt$from, dt$to))
    # the default spatial unit is not z0, and does not replace the key's
    on_z0 <- createNetwork(gv, p,
        key = gkey(slot = "spatial_locs", spat_unit = "z0", name = "raw"))
    expect_setequal(ids(on_z0), spatIDs(gv, spat_unit = "z0"))
    # an argument the caller gives takes precedence
    on_agg <- createNetwork(gv, p,
        key = gkey(slot = "spatial_locs", spat_unit = "z0", name = "raw"),
        spat_unit = "aggregate")
    expect_setequal(ids(on_agg), spatIDs(gv, spat_unit = "aggregate"))
})
