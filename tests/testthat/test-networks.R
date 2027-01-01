# Ignore internal usage of deprecated accessors
lifecycle_opt <- getOption("lifecycle_verbosity")
options("lifecycle_verbosity" = "quiet")

# ignore conda
options("giotto.use_conda" = FALSE)


# load data to test
g <- GiottoData::loadGiottoMini("viz")
activeSpatUnit(g) <- "aggregate"


test_that("spatial weight matrix can be created", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    test <- createSpatialWeightMatrix(g, spat_unit = "aggregate", return_gobject = TRUE)
    mat <- getSpatialNetwork(test, spat_unit = "aggregate", name = "kNN_network")@misc$weight_matrix$spat_weights

    expect_true(inherits(mat, c("matrix", "Matrix")))
})


# Cross-implementation parity tests between the gobject wrappers
# (createSpatialNetwork / createNearestNetwork) and the canonical
# createNetwork() were removed when both paths were unified — coverage
# of the underlying behaviours is now in test_10_create_network.R.
# A small integration test per wrapper remains here to catch regressions
# in the wiring between the gobject method and createNetwork.

test_that("createSpatialNetwork(Delaunay) returns gobject with igraph-backed spatialNetworkObj", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    g2 <- createSpatialNetwork(g, method = "Delaunay", verbose = FALSE)
    sn <- getSpatialNetwork(g2, name = "Delaunay_network",
                            output = "spatialNetworkObj")
    expect_s4_class(sn, "spatialNetworkObj")
    expect_true(inherits(sn@network, "igraph"))
    expect_gt(igraph::ecount(sn@network), 0)
})

test_that("createSpatialNetwork(kNN) returns gobject with igraph-backed spatialNetworkObj", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    g2 <- createSpatialNetwork(g, method = "kNN", k = 4, verbose = FALSE)
    sn <- getSpatialNetwork(g2, name = "kNN_network",
                            output = "spatialNetworkObj")
    expect_s4_class(sn, "spatialNetworkObj")
    expect_true(inherits(sn@network, "igraph"))
    expect_gt(igraph::ecount(sn@network), 0)
})

test_that("createNearestNetwork returns gobject with igraph-backed nnNetObj", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    g2 <- createNearestNetwork(g, type = "kNN", dimensions_to_use = 1:10)
    nn <- getNearestNetwork(g2, nn_type = "kNN", name = "kNN.pca",
                            output = "nnNetObj")
    expect_s4_class(nn, "nnNetObj")
    expect_true(inherits(nn@network, "igraph"))
    expect_gt(igraph::ecount(nn@network), 0)
})


# Backend-aware auto-write on network setters. When the gobject has a
# gsource backend attached and the incoming network is in-mem (igraph),
# setNearestNetwork / setSpatialNetwork route through GiottoDisk to
# disk-back the @network slot as a parquetEdgeStore. Mirrors the
# setExpression / setPolygonInfo pattern.

test_that("setNearestNetwork auto-writes igraph to parquetEdgeStore on backed gobject", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    gdir <- file.path(tempdir(), paste0("nn_autowrite_", basename(tempfile())))
    on.exit(unlink(gdir, recursive = TRUE), add = TRUE)
    mat <- matrix(rpois(20 * 50, 2), nrow = 50, ncol = 20,
                  dimnames = list(paste0("g_", 1:50),
                                  paste0("c_", 1:20)))
    gb <- createGiottoObject(expression = mat, backend = gdir)
    expect_false(is.null(gb@source))

    ig <- igraph::sample_gnm(20, 50, directed = FALSE)
    igraph::V(ig)$name <- paste0("c_", seq_len(20))
    nn <- methods::new("nnNetObj", network = ig, nn_type = "sNN",
        name = "sNN.test", spat_unit = "cell", feat_type = "rna",
        provenance = "cell")
    rlang::local_options(giotto.check_valid = FALSE)
    gb <- setNearestNetwork(gb, nn, verbose = FALSE)

    nn_back <- getNearestNetwork(gb, output = "nnNetObj",
        spat_unit = "cell", feat_type = "rna",
        nn_type = "sNN", name = "sNN.test")
    expect_s4_class(nn_back@network, "parquetEdgeStore")
})

test_that("setSpatialNetwork auto-writes igraph to parquetEdgeStore on backed gobject", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    gdir <- file.path(tempdir(), paste0("sn_autowrite_", basename(tempfile())))
    on.exit(unlink(gdir, recursive = TRUE), add = TRUE)
    mat <- matrix(rpois(20 * 50, 2), nrow = 50, ncol = 20,
                  dimnames = list(paste0("g_", 1:50),
                                  paste0("c_", 1:20)))
    sl_dt <- data.table::data.table(
        cell_ID = paste0("c_", 1:20),
        sdimx = runif(20), sdimy = runif(20)
    )
    sl <- createSpatLocsObj(coordinates = sl_dt, spat_unit = "cell",
                            provenance = "cell")
    gb <- createGiottoObject(expression = mat, backend = gdir)
    gb <- setSpatialLocations(gb, sl, verbose = FALSE)

    ig <- igraph::sample_gnm(20, 50, directed = FALSE)
    igraph::V(ig)$name <- paste0("c_", seq_len(20))
    sn <- methods::new("spatialNetworkObj", network = ig,
        name = "delaunay.network", spat_unit = "cell", provenance = "cell")
    rlang::local_options(giotto.check_valid = FALSE)
    gb <- setSpatialNetwork(gb, sn, verbose = FALSE)

    sn_back <- getSpatialNetwork(gb, output = "spatialNetworkObj",
        spat_unit = "cell", name = "delaunay.network")
    expect_s4_class(sn_back@network, "parquetEdgeStore")
})

test_that("network setters plumb @type + @directed correctly to parquetEdgeStore", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    gdir <- file.path(tempdir(), paste0("nn_typedir_", basename(tempfile())))
    on.exit(unlink(gdir, recursive = TRUE), add = TRUE)
    cells <- paste0("c_", 1:10)
    mat <- matrix(rpois(10 * 20, 2), nrow = 20, ncol = 10,
                  dimnames = list(paste0("g", 1:20), cells))
    sl_dt <- data.table::data.table(cell_ID = cells,
                                    sdimx = runif(10),
                                    sdimy = runif(10))
    sl <- createSpatLocsObj(coordinates = sl_dt, spat_unit = "cell",
                            provenance = "cell")
    g <- createGiottoObject(expression = mat, backend = gdir)
    g <- setSpatialLocations(g, sl, verbose = FALSE)

    # sNN — undirected
    ig_snn <- igraph::sample_gnm(10, 15, directed = FALSE)
    igraph::V(ig_snn)$name <- cells
    nn_snn <- methods::new("nnNetObj", network = ig_snn, nn_type = "sNN",
        name = "sNN.t", spat_unit = "cell", feat_type = "rna",
        provenance = "cell")
    # kNN — directed
    ig_knn <- igraph::sample_gnm(10, 15, directed = TRUE)
    igraph::V(ig_knn)$name <- cells
    nn_knn <- methods::new("nnNetObj", network = ig_knn, nn_type = "kNN",
        name = "kNN.t", spat_unit = "cell", feat_type = "rna",
        provenance = "cell")
    # spatial — undirected
    ig_sp <- igraph::sample_gnm(10, 15, directed = FALSE)
    igraph::V(ig_sp)$name <- cells
    sn <- methods::new("spatialNetworkObj", network = ig_sp,
        name = "delaunay.t", spat_unit = "cell", provenance = "cell")

    rlang::local_options(giotto.check_valid = FALSE)
    g <- setNearestNetwork(g, nn_snn, verbose = FALSE)
    g <- setNearestNetwork(g, nn_knn, verbose = FALSE)
    g <- setSpatialNetwork(g, sn, verbose = FALSE)

    snn_store <- getNearestNetwork(g, output = "nnNetObj",
        spat_unit = "cell", feat_type = "rna",
        nn_type = "sNN", name = "sNN.t")@network
    expect_equal(snn_store@type, "sNN")
    expect_false(snn_store@directed)

    knn_store <- getNearestNetwork(g, output = "nnNetObj",
        spat_unit = "cell", feat_type = "rna",
        nn_type = "kNN", name = "kNN.t")@network
    expect_equal(knn_store@type, "kNN")
    expect_true(knn_store@directed)

    sn_store <- getSpatialNetwork(g, output = "spatialNetworkObj",
        spat_unit = "cell", name = "delaunay.t")@network
    expect_equal(sn_store@type, "spatial")
    expect_false(sn_store@directed)
})

test_that("network setters leave in-mem igraphs untouched on unbacked gobject", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    mat <- matrix(rpois(20 * 50, 2), nrow = 50, ncol = 20,
                  dimnames = list(paste0("g_", 1:50),
                                  paste0("c_", 1:20)))
    gb <- createGiottoObject(expression = mat)
    expect_null(gb@source)

    ig <- igraph::sample_gnm(20, 50, directed = FALSE)
    igraph::V(ig)$name <- paste0("c_", seq_len(20))
    nn <- methods::new("nnNetObj", network = ig, nn_type = "sNN",
        name = "sNN.test", spat_unit = "cell", feat_type = "rna",
        provenance = "cell")
    rlang::local_options(giotto.check_valid = FALSE)
    gb <- setNearestNetwork(gb, nn, verbose = FALSE)

    nn_back <- getNearestNetwork(gb, output = "nnNetObj",
        spat_unit = "cell", feat_type = "rna",
        nn_type = "sNN", name = "sNN.test")
    expect_s3_class(nn_back@network, "igraph")  # not promoted
})


# spatIDs delegates to dataStore-backed @network -----------------------------
# When @network is a parquetEdgeStore (GiottoDisk), the spatIDs methods on
# nnNetObj / spatialNetworkObj must delegate via dispatch instead of calling
# igraph functions directly.

test_that("spatIDs(nnNetObj) delegates to parquetEdgeStore when @network is one", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    gdir <- file.path(tempdir(), paste0("spatids_", basename(tempfile())))
    on.exit(unlink(gdir, recursive = TRUE), add = TRUE)
    src <- GiottoDisk::gDirSource(gdir)

    ig <- igraph::make_graph(c(1, 2, 2, 3, 3, 4, 4, 5), directed = FALSE)
    igraph::V(ig)$name <- letters[1:5]
    igraph::E(ig)$weight <- c(0.9, 0.7, 0.5, 0.3)
    igraph::E(ig)$distance <- 1 / igraph::E(ig)$weight

    pes <- GiottoDisk::sourceWrite(src, ig, type = "sNN")
    nn <- methods::new("nnNetObj", network = pes, nn_type = "sNN",
        name = "sNN.test")

    expect_s4_class(nn@network, "parquetEdgeStore")
    expect_setequal(spatIDs(nn), letters[1:5])
})

test_that("spatIDs(spatialNetworkObj) delegates to parquetEdgeStore when @network is one", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(lifecycle_verbosity = "quiet")

    gdir <- file.path(tempdir(), paste0("spatids_sn_", basename(tempfile())))
    on.exit(unlink(gdir, recursive = TRUE), add = TRUE)
    src <- GiottoDisk::gDirSource(gdir)

    ig <- igraph::make_graph(c(1, 2, 2, 3, 3, 4), directed = FALSE)
    igraph::V(ig)$name <- letters[1:4]
    igraph::E(ig)$weight <- c(0.9, 0.7, 0.5)
    igraph::E(ig)$distance <- 1 / igraph::E(ig)$weight

    pes <- GiottoDisk::sourceWrite(src, ig, type = "spatial")
    sn <- methods::new("spatialNetworkObj", network = pes, name = "sn.test")

    expect_s4_class(sn@network, "parquetEdgeStore")
    expect_setequal(spatIDs(sn), letters[1:4])
})


# --- the in-memory igraph path -------------------------------------------
#
# `spatIDs()` read `@network` as the from/to data.table it held before 0.6.0,
# so it returned character(0) for every ordinary network. The disk-backed
# branch was covered and stayed correct; the canonical in-memory path had no
# test at all, which is how that went unnoticed for a release cycle.

.sn_fixture <- function(method = "Delaunay", n = 100L, seed = 7L, ...) {
    rlang::local_options(lifecycle_verbosity = "quiet",
                         .local_envir = parent.frame())
    set.seed(seed)
    locs <- data.table::data.table(
        cell_ID = sprintf("c%03d", seq_len(n)),
        sdimx = runif(n, 0, 500), sdimy = runif(n, 0, 500)
    )
    m <- matrix(rpois(6L * n, 5), nrow = 6L,
                dimnames = list(paste0("g", 1:6), locs$cell_ID))
    gg <- createGiottoObject(expression = m, spatial_locs = locs)
    gg <- createSpatialNetwork(gg, method = method, name = "n1", ...)
    getSpatialNetwork(gg, name = "n1")
}

test_that("spatIDs(spatialNetworkObj) returns the nodes of an in-memory network", {
    sn <- .sn_fixture()
    net <- sn[]
    expect_s3_class(net, "igraph")
    expect_gt(igraph::ecount(net), 0L)

    ids <- spatIDs(sn)
    expect_type(ids, "character")
    expect_equal(length(ids), igraph::vcount(net))
    expect_setequal(ids, names(igraph::V(net)))
    # every endpoint of every edge is among them
    ends <- igraph::as_data_frame(net, what = "edges")
    expect_true(all(c(ends$from, ends$to) %in% ids))
})



# as.igraph ####

test_that("as.igraph returns the graph the @network slot holds", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    g2 <- createSpatialNetwork(g, method = "Delaunay", verbose = FALSE)
    sn <- getSpatialNetwork(g2, name = "Delaunay_network",
                            output = "spatialNetworkObj")
    nn <- getNearestNetwork(g, output = "nnNetObj")

    # an accessor, not a construction -- identity, not merely equality
    expect_identical(igraph::as.igraph(sn), slot(sn, "network"))
    expect_identical(igraph::as.igraph(nn), slot(nn, "network"))
})

test_that("as.igraph re-dispatches when @network is backed", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    # stands in for a GiottoDisk store: any class registering its own
    # as.igraph method. GiottoClass must not need to name the backend.
    setClass("fakeBackedNet", representation(g = "ANY"))
    on.exit(removeClass("fakeBackedNet"), add = TRUE)
    registerS3method("as.igraph", "fakeBackedNet", function(x, ...) x@g,
        envir = asNamespace("igraph"))

    ring <- igraph::make_ring(7)
    g2 <- createSpatialNetwork(g, method = "Delaunay", verbose = FALSE)
    sn <- getSpatialNetwork(g2, name = "Delaunay_network",
                            output = "spatialNetworkObj")
    slot(sn, "network") <- new("fakeBackedNet", g = ring)

    expect_identical(igraph::as.igraph(sn), ring)
})


# carrier dispatch ####
#
# The container methods forward to whatever `@network` holds rather than
# testing for it, so a carrier is reached by registering a method on it. These
# cover the contract GiottoDisk's parquetEdgeStore relies on, without needing
# GiottoDisk installed -- the store-backed tests above skip whenever it is not.

# Stands in for a store: any class that is not an igraph and brings its own
# spatIDs method. Declared at file level because setMethod() resolves the
# class name against the generic's namespace, and a class created inside a
# test frame is not visible there.
setClass("fakeIdNet", representation(ids = "character"))
setMethod("spatIDs", "fakeIdNet", function(x, ...) x@ids)

test_that("spatIDs() reads an igraph carrier directly", {
    ring <- igraph::make_ring(4)
    igraph::V(ring)$name <- letters[1:4]

    expect_setequal(spatIDs(ring), letters[1:4])
    # isolated vertices are nodes of the graph and are reported
    expect_length(spatIDs(igraph::add_vertices(ring, 1, name = "e")), 5L)
})

test_that("spatIDs() on the containers forwards to the carrier", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    sn <- .sn_fixture()
    nn <- getNearestNetwork(g, output = "nnNetObj")

    expect_identical(spatIDs(sn), spatIDs(slot(sn, "network")))
    expect_identical(spatIDs(nn), spatIDs(slot(nn, "network")))
})

test_that("spatIDs() re-dispatches when @network is backed", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    sn <- .sn_fixture()
    slot(sn, "network") <- new("fakeIdNet", ids = c("x", "y", "z"))
    expect_identical(spatIDs(sn), c("x", "y", "z"))

    nn <- getNearestNetwork(g, output = "nnNetObj")
    slot(nn, "network") <- new("fakeIdNet", ids = c("x", "y"))
    expect_identical(spatIDs(nn), c("x", "y"))
})


# as.data.table ####

test_that("as.data.table returns the edge table of an in-memory network", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    sn <- .sn_fixture()
    nn <- getNearestNetwork(g, output = "nnNetObj")

    for (obj in list(sn, nn)) {
        dt <- data.table::as.data.table(obj)
        expect_s3_class(dt, "data.table")
        expect_true(all(c("from", "to") %in% names(dt)))
        expect_equal(nrow(dt), igraph::ecount(slot(obj, "network")))
    }
})

test_that("as.data.table reads @unfiltered, which holds a bare carrier", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    # createSpatialNetwork() leaves @unfiltered NULL; the slot is filled by
    # createSpatNetObj() and the legacy migration. It
    # holds the graph directly rather than a subobject, so it cannot go
    # through as.data.table() -- hence the carrier-level reader.
    full <- igraph::make_ring(5)
    igraph::V(full)$name <- letters[1:5]
    trimmed <- igraph::delete_edges(full, igraph::E(full)[1])

    sn <- createSpatNetObj(network = trimmed, unfiltered = full,
                           name = "unf.test")
    unf <- slot(sn, "unfiltered")
    expect_s3_class(unf, "igraph")

    dt <- GiottoClass:::.network_as_dt(unf)
    expect_s3_class(dt, "data.table")
    expect_true(all(c("from", "to") %in% names(dt)))
    # the unfiltered graph is a superset of the filtered one
    expect_equal(nrow(dt), igraph::ecount(full))
    expect_gt(nrow(dt), nrow(data.table::as.data.table(sn)))
})

test_that("as.data.table re-dispatches when @network is backed", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    setClass("fakeDtNet", representation(dt = "ANY"))
    on.exit(removeClass("fakeDtNet"), add = TRUE)
    edges <- data.table::data.table(from = c("a", "b"), to = c("b", "c"))
    registerS3method("as.data.table", "fakeDtNet", function(x, ...) x@dt,
        envir = asNamespace("data.table"))

    sn <- .sn_fixture()
    slot(sn, "network") <- new("fakeDtNet", dt = edges)

    expect_identical(data.table::as.data.table(sn), edges)
})


options("lifecycle_verbosity" = lifecycle_opt)

# networkParam $ / $<- ####
#
# The param families are list-backed: state lives in @param and is reached with
# `$`, with .DollarNames driving autocomplete. networkParam was the one family
# that declared typed slots instead, so `$` returned nothing.

test_that("networkParam params are reachable with $", {
    p <- kNNNetworkParam(k = 30)
    expect_identical(p$k, 30L)
    expect_identical(p$engine, "dbscan")
    expect_identical(p$output, "data.table")
    expect_null(p$not_a_param)
})

test_that("networkParam params are settable with $<-", {
    p <- kNNNetworkParam(k = 30)
    p$k <- 10L
    expect_identical(p$k, 10L)
    # extras land alongside, the way the other param families behave
    p$custom <- "x"
    expect_identical(p$custom, "x")
})

test_that(".DollarNames lists every param for autocomplete", {
    # maximum_distance defaults to NULL and so is not in @param, but it is a
    # param the class takes and completes on anyway
    expect_setequal(
        .DollarNames(kNNNetworkParam()),
        c("k", "filter", "maximum_distance", "minimum_k", "weight_fun",
          "include_weight", "include_distance", "include_connectivity",
          "include_jaccard", "output", "engine", "ef")
    )
    expect_false("maximum_distance" %in% names(kNNNetworkParam()@param))

    # params set beyond the signature are unioned in
    p <- kNNNetworkParam()
    p$custom <- 1
    expect_true(all(c("k", "custom") %in% .DollarNames(p)))
})

test_that(".DollarNames whitelists have not drifted from the constructors", {
    # The whitelists in methods-extract.R are maintained by hand. Built with
    # every param set to a non-NULL value, @param holds exactly the params the
    # constructor sets -- so the two should agree exactly. Catches both a param
    # added to a constructor and never whitelisted, and a stale entry left
    # behind after one is removed.
    params <- list(
        kNNNetworkParam(maximum_distance = 20),
        sNNNetworkParam(),
        radiusNetworkParam(eps = 20),
        delaunayNetworkParam()
    )
    for (p in params) {
        expect_setequal(.DollarNames(p), names(p@param))
    }
    expect_true(all(
        c("method", "options", "Y", "j", "S") %in%
            .DollarNames(delaunayNetworkParam())
    ))
    expect_true(all(
        c("top_shared", "minimum_shared") %in% .DollarNames(sNNNetworkParam())
    ))
})

test_that("a NULL param reads back as NULL", {
    # Assigning NULL drops the entry, as in the other param families. The read
    # is the same either way -- an absent name and a stored NULL both give
    # NULL -- so `maximum_distance = NULL` ("no cutoff") round-trips.
    p <- kNNNetworkParam(k = 30)
    expect_null(p$maximum_distance)

    p$maximum_distance <- 20
    expect_identical(p$maximum_distance, 20)
    p$maximum_distance <- NULL
    expect_null(p$maximum_distance)
})

test_that("constructors validate what the slot types used to catch", {
    expect_error(kNNNetworkParam(k = "banana"), "count")
    expect_error(kNNNetworkParam(k = 30, filter = "yes"), "flag")
    expect_error(sNNNetworkParam(top_shared = -1), ">= 0")
    expect_error(delaunayNetworkParam(maximum_distance = "nonsense"),
                 "maximum_distance")
    # "auto" and NULL remain valid for delaunay
    expect_s4_class(delaunayNetworkParam(maximum_distance = "auto"),
                    "delaunayNetworkParam")
    expect_s4_class(delaunayNetworkParam(maximum_distance = NULL),
                    "delaunayNetworkParam")
})

test_that("networks build identically through the list-backed params", {
    set.seed(1)
    m <- cbind(runif(200, 0, 100), runif(200, 0, 100))
    rownames(m) <- sprintf("c%03d", seq_len(200))

    knn <- createNetwork(m, kNNNetworkParam(k = 6))
    expect_true(all(c("from", "to", "weight", "distance") %in% names(knn)))
    expect_equal(nrow(knn), 1200L)

    snn <- createNetwork(m, sNNNetworkParam(k = 6))
    expect_true("shared" %in% names(snn))

    del <- createNetwork(m, delaunayNetworkParam())
    expect_gt(nrow(del), 0L)
})


# radius param + disk-backed accessors #### 

test_that("radiusNetworkParam validates and dispatches", {
    p <- radiusNetworkParam(eps = 25)
    expect_s4_class(p, "radiusNetworkParam")
    expect_identical(p$eps, 25)
    expect_identical(p$minimum_k, 0L)

    expect_error(radiusNetworkParam(eps = -1))
    expect_error(radiusNetworkParam(eps = Inf))
    expect_error(radiusNetworkParam(eps = c(1, 2)))

    expect_s4_class(networkParam("radius", eps = 10), "radiusNetworkParam")
})

# --- disk-backed networks through the accessor -----------------------------
#
# On a backed project @network holds a GiottoDisk parquetEdgeStore, not an
# igraph. getSpatialNetwork() has to serve both, because everything downstream
# reads the edge table through it -- annotateSpatialNetwork(), and
# cellProximityEnrichment() on top of that. Before this, output = "networkDT"
# handed the store straight to as.data.table() and failed with "cannot coerce
# class parquetEdgeStore", so pairwise proximity analysis simply did not run on
# a backed object.

test_that("getSpatialNetwork serves a disk-backed network in every output", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(giotto.check_valid = FALSE, giotto.verbose = FALSE)

    set.seed(3)
    n <- 150L
    locs <- data.table::data.table(
        cell_ID = sprintf("c%03d", seq_len(n)),
        sdimx = runif(n, 0, 100), sdimy = runif(n, 0, 100)
    )
    m <- matrix(1, nrow = 2L, ncol = n,
                dimnames = list(c("g1", "g2"), locs$cell_ID))
    dir <- file.path(tempdir(), paste0("proj_", basename(tempfile())))
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    g <- createGiottoObject(expression = m, spatial_locs = locs, backend = dir)
    g <- createSpatialNetwork(g, method = "Delaunay", name = "Delaunay_network")

    sn <- getSpatialNetwork(g, name = "Delaunay_network",
                            output = "spatialNetworkObj")[]
    expect_true(inherits(sn, "dataStore"))

    dt <- getSpatialNetwork(g, name = "Delaunay_network", output = "networkDT")
    expect_s3_class(dt, "data.table")
    # the networkDT contract is from/to, not the store's from_id/to_id
    expect_true(all(c("from", "to") %in% names(dt)))
    expect_false(any(c("from_id", "to_id") %in% names(dt)))
    expect_type(dt$from, "character")
    expect_gt(nrow(dt), 0L)

    ig <- getSpatialNetwork(g, name = "Delaunay_network", output = "igraph")
    expect_s3_class(ig, "igraph")
    expect_equal(igraph::ecount(ig), nrow(dt))
})

test_that("annotateSpatialNetwork works on a disk-backed network", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(giotto.check_valid = FALSE, giotto.verbose = FALSE)

    set.seed(4)
    n <- 150L
    locs <- data.table::data.table(
        cell_ID = sprintf("c%03d", seq_len(n)),
        sdimx = runif(n, 0, 100), sdimy = runif(n, 0, 100)
    )
    m <- matrix(1, nrow = 2L, ncol = n,
                dimnames = list(c("g1", "g2"), locs$cell_ID))
    dir <- file.path(tempdir(), paste0("proj_", basename(tempfile())))
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    g <- createGiottoObject(expression = m, spatial_locs = locs, backend = dir)
    g <- addCellMetadata(g, new_metadata = data.frame(
        cell_ID = locs$cell_ID, ct = sample(c("A", "B", "C"), n, TRUE)),
        by_column = TRUE, column_cell_ID = "cell_ID")
    g <- createSpatialNetwork(g, method = "Delaunay", name = "Delaunay_network")

    ann <- annotateSpatialNetwork(g, spatial_network_name = "Delaunay_network",
                                  cluster_column = "ct")
    expect_s3_class(ann, "data.table")
    expect_true(all(c("from", "to", "from_cell_type", "to_cell_type",
                      "unified_int") %in% names(ann)))
    expect_gt(nrow(ann), 0L)
})

test_that("getNearestNetwork serves a disk-backed NN network", {
    skip_if_not_installed("GiottoDisk")
    rlang::local_options(giotto.check_valid = FALSE, giotto.verbose = FALSE)

    # getSpatialNetwork() learned to read a store; getNearestNetwork() was
    # left behind, so both of its non-object outputs handed a
    # parquetEdgeStore to igraph and failed with "Must provide a graph
    # object". Both accessors now share .network_as_dt()/.network_as_igraph().
    set.seed(5)
    n <- 150L
    locs <- data.table::data.table(
        cell_ID = sprintf("c%03d", seq_len(n)),
        sdimx = runif(n, 0, 100), sdimy = runif(n, 0, 100)
    )
    m <- matrix(rpois(6 * n, 5), nrow = 6L,
                dimnames = list(paste0("g", 1:6), locs$cell_ID))
    dir <- file.path(tempdir(), paste0("proj_", basename(tempfile())))
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    g <- createGiottoObject(expression = m, spatial_locs = locs, backend = dir)
    emb <- matrix(rnorm(n * 5), nrow = n, dimnames = list(locs$cell_ID, NULL))
    g <- setDimReduction(g, create_dim_obj(
        coordinates = emb, name = "pca", reduction_method = "pca",
        spat_unit = "cell", feat_type = "rna"
    ))
    g <- createNearestNetwork(g,
        dim_reduction_to_use = "pca", k = 5, name = "sNN.pca"
    )

    nn <- getNearestNetwork(g, name = "sNN.pca", output = "nnNetObj")
    expect_true(inherits(nn[], "dataStore"))

    dt <- getNearestNetwork(g, name = "sNN.pca", output = "data.table")
    expect_s3_class(dt, "data.table")
    expect_true(all(c("from", "to") %in% names(dt)))
    expect_false(any(c("from_id", "to_id") %in% names(dt)))
    expect_gt(nrow(dt), 0L)

    ig <- getNearestNetwork(g, name = "sNN.pca", output = "igraph")
    expect_s3_class(ig, "igraph")
    expect_equal(igraph::ecount(ig), nrow(dt))
})

test_that("network stores record direction and kind", {
    skip_if_not_installed("GiottoDisk")
    set.seed(1)
    xy <- matrix(runif(200), ncol = 2,
        dimnames = list(paste0("c", 1:100), NULL))
    knn <- createNetwork(xy, kNNNetworkParam(k = 5L, output = "parquet"))
    expect_true(knn@directed)
    expect_identical(knn@type, "kNN")
    expect_equal(nrow(dplyr::collect(GiottoDisk::storeRead(knn,
        output = "arrow"))), 500L)
    del <- createNetwork(xy, delaunayNetworkParam(output = "parquet"))
    expect_false(del@directed)
    expect_identical(del@type, "spatial")
})

# The form a network is kept in is decided when it is set (adr/0023)

# each pair once, either way round: an undirected edge has no order
.net_pairs <- function(dt, directed = FALSE) {
    dt <- data.table::as.data.table(dt)
    out <- if (directed) {
        data.table::data.table(a = dt$from, b = dt$to, weight = dt$weight)
    } else {
        data.table::data.table(a = pmin(dt$from, dt$to),
            b = pmax(dt$from, dt$to), weight = dt$weight)
    }
    data.table::setorderv(out, c("a", "b"))
    out
}

.net_test_giotto <- function(backend = NULL, seed = 1, n = 60) {
    set.seed(seed)
    ids <- paste0("c", seq_len(n))
    m <- matrix(rpois(5 * n, 5), nrow = 5,
        dimnames = list(paste0("f", 1:5), ids))
    locs <- data.frame(sdimx = runif(n), sdimy = runif(n), cell_ID = ids)
    g <- createGiottoObject(expression = m, spatial_locs = locs,
        backend = backend, verbose = FALSE)
    pca <- matrix(rnorm(n * 5), ncol = 5,
        dimnames = list(ids, paste0("Dim.", 1:5)))
    setDimReduction(g, createDimObj(pca, name = "pca", method = "pca"),
        verbose = FALSE)
}

test_that("a built network is kept as a store with a source, else an igraph", {
    skip_if_not_installed("GiottoDisk")
    td <- tempfile("netsrc_")
    on.exit(unlink(td, recursive = TRUE), add = TRUE)
    build <- function(g) {
        g <- createNearestNetwork(g, dimensions_to_use = 1:5, k = 5,
            engine = "hnsw", name = "sNN.t", verbose = FALSE)
        g <- createSpatialNetwork(g, method = "Delaunay", name = "del",
            verbose = FALSE)
        g <- createSpatialNetwork(g, method = "kNN", k = 4, name = "sknn",
            verbose = FALSE)
        # a radius network over a reduction is kept with the nearest networks
        createNetwork(g, radiusNetworkParam(eps = 2),
            key = gkey(slot = "dimension_reduction", name = "pca"),
            name = "rad", dimensions_to_use = 1:5, verbose = FALSE)
    }
    gm <- build(.net_test_giotto())
    gd <- build(.net_test_giotto(td))
    nets <- function(g) list(
        snn = getNearestNetwork(g, nn_type = "sNN", name = "sNN.t",
            output = "nnNetObj"),
        knn = getNearestNetwork(g, nn_type = "kNN", name = "kNN.t",
            output = "nnNetObj"),
        rad = getNearestNetwork(g, nn_type = "radius", name = "rad",
            output = "nnNetObj"),
        del = getSpatialNetwork(g, name = "del",
            output = "spatialNetworkObj"),
        sknn = getSpatialNetwork(g, name = "sknn",
            output = "spatialNetworkObj"))
    mem <- nets(gm)
    disk <- nets(gd)
    directed <- c(snn = FALSE, knn = TRUE, rad = FALSE, del = FALSE,
        sknn = TRUE)
    for (nm in names(mem)) {
        expect_s3_class(mem[[nm]]@network, "igraph")
        expect_identical(igraph::is_directed(mem[[nm]]@network),
            directed[[nm]], info = nm)
        # in the project once set, whatever the artifact dump is
        expect_s4_class(disk[[nm]]@network, "parquetEdgeStore")
        expect_true(GiottoDisk::sourceContains(gd@source,
            disk[[nm]]@network), info = nm)
        expect_identical(disk[[nm]]@network@directed, directed[[nm]],
            info = nm)
        expect_equal(.net_pairs(disk[[nm]], directed[[nm]]),
            .net_pairs(mem[[nm]], directed[[nm]]), ignore_attr = TRUE,
            info = nm)
        expect_setequal(spatIDs(disk[[nm]]), spatIDs(mem[[nm]]))
    }
})

test_that("a multi keeps its own and its samples' networks by their sources", {
    skip_if_not_installed("GiottoDisk")
    td <- vapply(c("a", "b", "mg"), function(i) tempfile(i), "")
    on.exit(unlink(td, recursive = TRUE), add = TRUE)
    build <- function(backed) {
        mg <- createGiottoMulti(list(
            a = .net_test_giotto(if (backed) td[["a"]], seed = 1),
            b = .net_test_giotto(if (backed) td[["b"]], seed = 2)))
        if (backed) mg@source <- GiottoDisk::gDirSource(td[["mg"]])
        mg <- createNetwork(mg, kNNNetworkParam(k = 4),
            key = gkey(slot = "spatial_locs"), name = "own", verbose = FALSE)
        giottoSpace(mg, "slide") <- combinedSpace(name = "slide",
            samples = c("a", "b"))
        createNetwork(mg, kNNNetworkParam(k = 4),
            key = gkey(slot = "spatial_locs"), space = "slide",
            name = "joint", verbose = FALSE)
    }
    gm <- build(FALSE)
    gd <- build(TRUE)
    own <- function(mg, s) mg@objects[[s]]@spatial_network$cell$own@network
    joint <- function(mg) mg@spatial_network$cell$joint@network
    for (s in c("a", "b")) {
        expect_s3_class(own(gm, s), "igraph")
        expect_true(GiottoDisk::sourceContains(gd@objects[[s]]@source,
            own(gd, s)))
        # in the sample's own IDs
        expect_false(any(grepl("::", spatIDs(own(gd, s)))))
        expect_equal(.net_pairs(own(gd, s), TRUE),
            .net_pairs(igraph::as_data_frame(own(gm, s)), TRUE),
            ignore_attr = TRUE)
    }
    expect_s3_class(joint(gm), "igraph")
    expect_true(GiottoDisk::sourceContains(gd@source, joint(gd)))
    expect_equal(.net_pairs(joint(gd), TRUE),
        .net_pairs(igraph::as_data_frame(joint(gm)), TRUE),
        ignore_attr = TRUE)
})

test_that("samples' kept networks are built in their own IDs and frames", {
    mg <- createGiottoMulti(list(a = .net_test_giotto(seed = 1),
        b = .net_test_giotto(seed = 2)))
    giottoSpace(mg, "upright") <- perSampleSpace("upright")
    p <- kNNNetworkParam(k = 4)
    sl <- gkey(slot = "spatial_locs")
    keep <- c(paste0("a::", spatIDs(mg@objects$a)[1:20]),
        paste0("b::", spatIDs(mg@objects$b)[11:40]))
    for (x in list(mg, subsetGiotto(mg, cell_ids = keep))) {
        for (space in list(NULL, "upright")) {
            kept <- createNetwork(x, p, key = sl, space = space, name = "own",
                verbose = FALSE)
            back <- createNetwork(x, p, key = sl, space = space,
                output = "igraph", verbose = FALSE)
            own <- lapply(c(a = "a", b = "b"), function(s) {
                kept@objects[[s]]@spatial_network$cell$own@network
            })
            for (s in names(own)) {
                expect_false(any(grepl("::", spatIDs(own[[s]]))))
                expect_true(all(paste0(s, "::", spatIDs(own[[s]])) %in%
                    spatIDs(x)))
            }
            # returned networks are merged, so theirs carry the prefix
            expect_equal(igraph::vcount(back), length(spatIDs(x)))
            expect_equal(igraph::ecount(back),
                sum(vapply(own, igraph::ecount, 1)))
        }
    }
})

test_that("a shared frame is not read in the samples' own IDs", {
    mg <- createGiottoMulti(list(a = .net_test_giotto(seed = 1),
        b = .net_test_giotto(seed = 2)))
    giottoSpace(mg, "slide") <- combinedSpace(name = "slide",
        samples = c("a", "b"))
    per <- getSpatialLocations(mg, per_sample = TRUE, local_ids = TRUE)
    expect_identical(spatIDs(per$a), spatIDs(mg@objects$a))
    expect_error(getSpatialLocations(mg, space = "slide", local_ids = TRUE),
        "need `sample::id`")
})

test_that("a network returned rather than kept is a graph unless a table is asked for", {
    g <- .net_test_giotto()
    p <- kNNNetworkParam(k = 4)
    sl <- gkey(slot = "spatial_locs")
    sn <- createNetwork(g, p, key = sl, output = "spatialNetworkObj")
    expect_s3_class(sn@network, "igraph")
    expect_true(igraph::is_directed(sn@network))
    expect_s3_class(createNetwork(g, p, output = "nnNetObj")@network,
        "igraph")
    expect_s3_class(createNetwork(g, p, output = "igraph"), "igraph")
    expect_s3_class(createNetwork(g, p, output = "data.table"), "data.table")

    mg <- createGiottoMulti(list(a = g, b = .net_test_giotto(seed = 2)))
    sn <- createNetwork(mg, p, key = sl, output = "spatialNetworkObj")
    expect_s3_class(sn@network, "igraph")
    dt <- createNetwork(mg, p, key = sl, output = "data.table")
    expect_s3_class(dt, "data.table")
    expect_equal(nrow(dt), igraph::ecount(sn@network))
})

test_that("output = 'parquet' writes a store to the artifact dump", {
    skip_if_not_installed("GiottoDisk")
    dump <- tempfile("dump_")
    on.exit(unlink(dump, recursive = TRUE), add = TRUE)
    old <- options(giottodisk.artifact_dump = dump)
    on.exit(options(old), add = TRUE)
    m <- matrix(stats::runif(40), ncol = 2,
        dimnames = list(paste0("c", 1:20), NULL))
    net <- createNetwork(m, kNNNetworkParam(k = 3, output = "parquet"))
    expect_s4_class(net, "parquetEdgeStore")
    expect_true(startsWith(normalizePath(net@path),
        paste0(normalizePath(dump), "/")))
})
