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
            .MANIFEST_KEY_FIELDS, "sample"))
    # content with coordinates is read one sample at a time (adr/0014)
    framed <- c("spatial_locs", "spatial_info", "feat_info", "images")
    for (i in seq_len(nrow(dt))) {
        a <- .row_args(dt[i])
        if (a$slot %in% framed) a$samples <- dt$sample[[i]]
        got <- do.call(getGiotto, c(list(mg), a))
        k <- a[setdiff(names(a), c("slot", "samples"))]
        want <- do.call(.GETGIOTTO_FETCH[[a$slot]],
            c(list(mg, k), a["samples"][!is.null(a$samples)]))
        # terra objects are copies with their own pointers, so compare what
        # they hold
        flat <- function(x) {
            if (is.list(x) && !isS4(x)) return(lapply(x, flat))
            if (inherits(x, "terraVectData")) return(terra::as.data.frame(x[]))
            # several samples' networks merge into a new graph on each read
            if (inherits(x, "spatialNetworkObj")) {
                return(data.table::as.data.table(x))
            }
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
    # within a slot, the getter's default chooses
    expect_identical(getGiotto(g, slot = "expression")[],
        getExpression(g, output = "exprObj")[])
    expect_identical(getGiotto(g, reduction_method = "umap")[],
        getDimReduction(g, reduction_method = "umap", output = "dimObj")[])
    expect_error(getGiotto(g, slot = "nope"), "unknown slot")
    expect_error(getGiotto(g, name = "raw", what = 1), "unknown key")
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
    on_z0 <- createNetwork(gv, p, output = "data.table",
        key = gkey(slot = "spatial_locs", spat_unit = "z0", name = "raw"))
    expect_setequal(ids(on_z0), spatIDs(gv, spat_unit = "z0"))
    # an argument the caller gives takes precedence
    on_agg <- createNetwork(gv, p, output = "data.table",
        key = gkey(slot = "spatial_locs", spat_unit = "z0", name = "raw"),
        spat_unit = "aggregate")
    expect_setequal(ids(on_agg), spatIDs(gv, spat_unit = "aggregate"))
})

test_that("svkey extends gkey: one backbone, one set of name params", {
    k <- svkey(feats = "Gfap", expression_values = "normalized")
    expect_true(is(k, "gkey"))
    expect_identical(c(k@slot, k@name), c("expression", "normalized"))
    expect_identical(gkey(expression_values = "normalized"),
        gkey(slot = "expression", name = "normalized"))
    # an svkey is a key getGiotto() reads: the subobject its values come from
    expect_identical(getGiotto(g, key = k)@name, "normalized")
    expect_identical(as.list(k), list(slot = "expression",
        name = "normalized", feats = "Gfap"))
    # an svkey may search unscoped and name several spat_units; a gkey not
    expect_null(svkey(feats = "Gfap")@slot)
    expect_identical(svkey(feats = "Gfap", spat_unit = c("a", "b"))@spat_unit,
        c("a", "b"))
    expect_null(gkey(name = "raw")@slot)
    expect_error(gkey(spat_unit = c("a", "b")), "spat_unit")
    expect_error(gkey(expression_values = "raw", spat_loc_name = "raw"),
        "conflicts")
    expect_error(gkey(slot = "expression", spat_loc_name = "raw"),
        "conflicts")
})

test_that("name params refine a key, and another slot replaces it", {
    k <- gkey(slot = "expression", feat_type = "rna", name = "raw")
    expect_identical(getGiotto(g, key = k,
        expression_values = "normalized")@name, "normalized")
    d <- getGiotto(g, key = k, dim_reduction_name = "umap")
    expect_s4_class(d, "dimObj")
    expect_identical(objName(d), "umap")
})

test_that("an svkey made before the backbone is rebuilt on use", {
    old <- svkey(feats = "Gfap")
    # what an older svkey carried: its location params as slots
    attr(old, "name") <- NULL
    attr(old, "expression_values") <- "raw"
    expect_identical(spatValues(g, svkey = old, verbose = FALSE),
        spatValues(g, feats = "Gfap", expression_values = "raw",
            verbose = FALSE))
})

test_that("verbs take their name params as refinements of the key", {
    p <- kNNNetworkParam(k = 3, output = "data.table")
    by_name <- createNetwork(g, p, output = "data.table", dim_reduction_name = "custom_pca")
    by_key <- createNetwork(g, p, output = "data.table", key = gkey(slot = "dimension_reduction",
        reduction_method = "pca", name = "custom_pca"))
    expect_identical(by_name, by_key)
    # a key in another slot gives way to the name params' slot
    expect_identical(createNetwork(g, p, output = "data.table", key = "@spatial_locs//raw/",
        dim_reduction_name = "custom_pca"), by_key)
})

test_that("a key may leave its slot out; a list of keys reads one each", {
    # a slotless key is searched for in every slot
    expect_identical(getGiotto(g, key = gkey(name = "custom_pca"))[],
        getDimReduction(g, name = "custom_pca", output = "dimObj")[])
    expect_error(getGiotto(g, key = gkey(name = "raw")), "`slot =`")
    expect_identical(gkey(as.character(gkey(name = "pca", feat_type = "rna"))),
        gkey(name = "pca", feat_type = "rna"))

    gv <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    # one key, one subobject; a list of keys, one per key, refined alike
    keys <- list(z0 = gkey(slot = "spatial_locs", spat_unit = "z0"),
        z1 = "@spatial_locs//raw/")
    got <- getGiotto(gv, key = keys, name = "raw")
    expect_identical(names(got), c("z0", "z1"))
    expect_identical(got$z0[],
        getSpatialLocations(gv, spat_unit = "z0", output = "data.table"))
    expect_identical(spatUnit(got$z1), "z0")
    expect_identical(spatUnit(getGiotto(gv, key = keys,
        spat_unit = "z1")$z0), "z1")
    # an svkey's several units are spatValues()'s, not a subobject's
    expect_error(getGiotto(gv, key = svkey(feats = "x_index",
        slot = "spatial_locs", spat_unit = c("z0", "z1"))), "list of keys")
})

test_that("spat_unit and feat_type narrow only the slots keyed by them", {
    expect_s4_class(getGiotto(g, slot = "spatial_locs", feat_type = "rna"),
        "spatLocsObj")
    gv <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    # a polygon set's name is its spat_unit
    expect_identical(objName(getGiotto(gv, slot = "spatial_info",
        spat_unit = "aggregate")), "aggregate")
    expect_identical(objName(getGiotto(gv, poly_info = "z1")), "z1")
})

test_that("spatValues() reads what the key lookup finds", {
    gv <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    # the polygon set the key names, not the default unit's
    agg <- data.table::as.data.table(getPolygonInfo(gv, "aggregate",
        return_giottoPolygon = TRUE)[])
    expect_identical(spatValues(gv, feats = "agg_n", poly_info = "aggregate",
        verbose = FALSE)$agg_n, agg$agg_n)
    # several spat_units are searched one by one and stacked
    both <- spatValues(gv, feats = "x_index", spat_unit = c("z0", "z1"),
        verbose = FALSE)
    expect_identical(unique(both$spat_unit), c("z0", "z1"))
    expect_identical(spatValues(gv, svkey = svkey("x_index",
        spat_unit = c("z0", "z1")), verbose = FALSE), both)
    expect_identical(both[spat_unit == "z1", x_index],
        spatValues(gv, feats = "x_index", spat_unit = "z1", verbose = FALSE)$x_index)
    # a slotless key searches in spatValues()'s order
    expect_identical(spatValues(g, svkey = svkey(feats = "Gfap"),
        verbose = FALSE), spatValues(g, feats = "Gfap", verbose = FALSE))
})

test_that("a verb lays a slotless key over its default input", {
    p <- kNNNetworkParam(k = 3, output = "data.table")
    expect_identical(
        createNetwork(g, p, output = "data.table", key = gkey(name = "custom_pca")),
        createNetwork(g, p, output = "data.table", dim_reduction_name = "custom_pca"))
})

test_that("spatValues() narrows a multi's spatial values by samples", {
    mg <- createGiottoMulti(list(a = g, b = g))
    got <- spatValues(mg, feats = "x_index", samples = "a", verbose = FALSE)
    expect_identical(unique(sub("::.*", "", got$cell_ID)), "a")
})

test_that("spatValues() reads the match in a slot holding the most feats", {
    enr <- function(name, f) {
        getSpatialEnrichment(g, name = name, output = "data.table")[[f]]
    }
    # the getter's default enrichment is cluster_metagene; DWLS holds these
    expect_identical(spatValues(g, feats = "Astrocytes",
        slot = "spatial_enrichment", verbose = FALSE)$Astrocytes,
        enr("DWLS", "Astrocytes"))
    expect_identical(spatValues(g, feats = "Astrocytes",
        verbose = FALSE)$Astrocytes, enr("DWLS", "Astrocytes"))
    # scoped, the match holding most of them is read, and only its feats
    got <- spatValues(g, feats = c("Astrocytes", "Neurons", "1"),
        slot = "spatial_enrichment", verbose = FALSE)
    expect_identical(colnames(got), c("cell_ID", "Astrocytes", "Neurons"))
    # a tie is the getter's default where it is one of them
    expect_identical(spatValues(g, feats = "Gfap", slot = "expression",
        verbose = FALSE), spatValues(g, feats = "Gfap",
        expression_values = objName(getExpression(g)), verbose = FALSE))
})

test_that("a tie the getter's default is not in reads the first match", {
    d <- objName(getExpression(g))
    eo <- getExpression(g, values = d, output = "exprObj")
    eo[] <- eo[][rownames(eo[]) != "Gfap", , drop = FALSE]
    g2 <- setExpression(g, eo, verbose = FALSE)
    first <- setdiff(c("raw", "normalized", "scaled"), d)[[1L]]
    expect_identical(spatValues(g2, feats = "Gfap", slot = "expression",
        verbose = FALSE), spatValues(g2, feats = "Gfap",
        expression_values = first, verbose = FALSE))
})
