# spatValues(svkey = list(...)): each key is a full location, the results are
# joined on cell_ID, and a value name repeated across keys is prefixed rather
# than refused -- pulling one name from several places is the point.

g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
f <- featIDs(g)[1]

test_that("a single svkey behaves as before", {
    k <- svkey(f, expression_values = "raw")
    expect_identical(spatValues(g, svkey = k), k@get(g))
})

test_that("the same feature from two expression items, named list", {
    got <- spatValues(g, svkey = list(
        r = svkey(f, expression_values = "raw"),
        n = svkey(f, expression_values = "normalized")
    ))
    expect_named(got, c("cell_ID", paste0("r_", f), paste0("n_", f)))
    raw <- spatValues(g, feats = f, expression_values = "raw")
    nrm <- spatValues(g, feats = f, expression_values = "normalized")
    expect_identical(got[[paste0("r_", f)]], raw[[f]])
    expect_identical(got[[paste0("n_", f)]], nrm[[f]])
})

test_that("an unnamed list prefixes by the key's location", {
    got <- spatValues(g, svkey = list(
        svkey(f, expression_values = "raw"),
        svkey(f, expression_values = "normalized")
    ))
    expect_named(got, c("cell_ID", paste0("raw_", f),
        paste0("normalized_", f)))
})

test_that("multi-feature keys prefix only the names they share", {
    ff <- featIDs(g)[1:3]
    got <- spatValues(g, svkey = list(
        r = svkey(ff[1:2], expression_values = "raw"),
        n = svkey(ff[2:3], expression_values = "normalized")
    ))
    expect_named(got, c("cell_ID", ff[1], paste0("r_", ff[2]),
        paste0("n_", ff[2]), ff[3]))
    raw <- spatValues(g, feats = ff[1:2], expression_values = "raw")
    nrm <- spatValues(g, feats = ff[2:3], expression_values = "normalized")
    expect_identical(got[[ff[1]]], raw[[ff[1]]])
    expect_identical(got[[paste0("r_", ff[2])]], raw[[ff[2]]])
    expect_identical(got[[paste0("n_", ff[2])]], nrm[[ff[2]]])
    expect_identical(got[[ff[3]]], nrm[[ff[3]]])
})

test_that("names that do not collide stay bare, across slots", {
    got <- spatValues(g, svkey = list(
        svkey(f, expression_values = "normalized"),
        svkey("leiden_clus", slot = "cell_metadata")
    ))
    expect_named(got, c("cell_ID", f, "leiden_clus"))
    meta <- spatValues(g, feats = "leiden_clus", slot = "cell_metadata")
    expect_identical(
        got$leiden_clus,
        meta$leiden_clus[match(got$cell_ID, meta$cell_ID)]
    )
})

test_that("the same name in expression and metadata is told apart", {
    cx <- getCellMetadata(g, output = "cellMetaObj")
    cx[][, (f) := "meta"]
    g2 <- setCellMetadata(g, cx, verbose = FALSE, initialize = FALSE)
    got <- spatValues(g2, svkey = list(
        e = svkey(f, expression_values = "raw"),
        m = svkey(f, slot = "cell_metadata")
    ))
    expect_type(got[[paste0("e_", f)]], "double")
    expect_identical(unique(got[[paste0("m_", f)]]), "meta")
})

test_that("units that do not share cell IDs are refused", {
    local_mocked_bindings(spatIDs = function(gobject, spat_unit = NULL, ...) {
        if (identical(spat_unit, "a")) paste0("c", 1:10) else
            c(paste0("c", 1:3), paste0("x", 1:7))
    })
    expect_error(.sv_check_unit_overlap(g, c("a", "b")),
        "only 3 of 10 IDs match")
    expect_true(.sv_check_unit_overlap(g, c("a", "a")))
})

test_that("identical keys in an unnamed list ask for names", {
    k <- svkey(f, expression_values = "raw")
    expect_error(spatValues(g, svkey = list(k, k)), "Name the list")
    expect_no_error(spatValues(g, svkey = list(a = k, b = k)))
})

test_that("anything but svkeys in the list is an error", {
    expect_error(spatValues(g, svkey = list(svkey(f), "leiden_clus")))
})

test_that("the join is a full join in first-appearance order", {
    a <- data.table::data.table(cell_ID = c("c1", "c2", "c3"), x = 1:3)
    b <- data.table::data.table(cell_ID = c("c3", "c4"), x = c(30L, 40L),
        y = c("p", "q"))
    got <- .sv_join_keyed(list(a, b), labels = c("A", "B"))
    expect_identical(got$cell_ID, c("c1", "c2", "c3", "c4"))
    expect_identical(got$A_x, c(1L, 2L, 3L, NA))
    expect_identical(got$B_x, c(NA, NA, 30L, 40L))
    expect_identical(got$y, c(NA, NA, "p", "q"))
})

test_that("svkey takes and forwards spat_enr_name", {
    for (nm in c("cluster_metagene", "DWLS")) {
        col <- setdiff(colnames(getSpatialEnrichment(g, name = nm,
            output = "data.table")), "cell_ID")[1]
        k <- svkey(col, spat_enr_name = nm)
        expect_identical(c(k@slot, k@name), c("spatial_enrichment", nm))
        expect_identical(spatValues(g, svkey = k),
            spatValues(g, feats = col, spat_enr_name = nm))
    }
    # in a list, each key reaches its own enrichment
    got <- spatValues(g, svkey = list(
        svkey("Neurons", spat_enr_name = "DWLS"),
        svkey("1", spat_enr_name = "cluster_metagene")
    ))
    expect_named(got, c("cell_ID", "Neurons", "1"))
})

test_that("a single svkey is a template the call refines", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    k <- svkey(feats = "Gfap", expression_values = "raw")
    plain <- function(...) spatValues(g, feats = "Gfap", verbose = FALSE, ...)
    expect_identical(spatValues(g, svkey = k, verbose = FALSE),
        plain(expression_values = "raw"))
    # a param beside the key wins
    expect_identical(spatValues(g, svkey = k, expression_values = "normalized",
        verbose = FALSE), plain(expression_values = "normalized"))
    # a location in another slot replaces the key's location
    m <- spatValues(g, svkey = k, feats = "leiden_clus", slot = "cell_metadata",
        verbose = FALSE)
    expect_named(m, c("cell_ID", "leiden_clus"))
})

test_that("view, space and samples reach a single svkey as they reach a list", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    k <- svkey(feats = "leiden_clus")
    one <- spatValues(mg, svkey = k, samples = "a", verbose = FALSE)
    expect_true(all(startsWith(one$cell_ID, "a::")))
    expect_identical(one, spatValues(mg, svkey = list(k), samples = "a",
        verbose = FALSE))
})

test_that("params beside a list of svkeys refine every key", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    keys <- list(r = svkey(feats = "Gfap", expression_values = "raw"),
        m = svkey(feats = "leiden_clus"))
    out <- spatValues(g, svkey = keys, spat_unit = "cell", verbose = FALSE)
    expect_named(out, c("cell_ID", "Gfap", "leiden_clus"))
})

# keys sharing a target are read together ####

.count_reads <- function(env = parent.frame()) {
    n <- 0L
    orig <- .sv_read
    local_mocked_bindings(.sv_read = function(...) {
        n <<- n + 1L
        orig(...)
    }, .env = env)
    function() n
}

test_that("keys that read one subobject share one read", {
    fs <- featIDs(g)[1:2]
    keys <- list(svkey(fs[[1]], expression_values = "normalized"),
        svkey(fs[[2]], expression_values = "normalized"),
        svkey("leiden_clus", slot = "cell_metadata"))
    reads <- .count_reads()
    got <- spatValues(g, svkey = keys)
    expect_identical(reads(), 2L)
    each <- lapply(keys, function(k) spatValues(g, svkey = k))
    expect_identical(got, .sv_join_keyed(each, .sv_key_labels(keys)))
})

test_that("unscoped keys landing in one slot share its read", {
    reads <- .count_reads()
    got <- spatValues(g, svkey = list(svkey("x_index"), svkey("y_index")))
    expect_identical(reads(), 1L)
    expect_identical(got, spatValues(g, feats = c("x_index", "y_index")))
})

test_that("a grouped key keeps its own match rule", {
    # scoped: a key holding none of its feats still errors beside one that
    # holds them
    expect_error(spatValues(g, svkey = list(
        svkey(f, expression_values = "normalized"),
        svkey("not_a_feat", expression_values = "normalized"))),
        "not found")
    # scoped: a partial key returns what is present, the other key in full
    fs <- featIDs(g)[1:2]
    got <- spatValues(g, svkey = list(
        a = svkey(c(fs[[1]], "not_a_feat"), expression_values = "normalized"),
        b = svkey(fs[[2]], expression_values = "normalized")))
    expect_named(got, c("cell_ID", fs[[1]], fs[[2]]))
})

test_that("a key naming several spat_units reads each and stacks them", {
    reads <- .count_reads()
    got <- spatValues(g, feats = "nr_feats", spat_unit = c("cell", "cell"))
    expect_identical(reads(), 1L)
    expect_identical(nrow(got), 2L * nrow(pDataDT(g)))
})
