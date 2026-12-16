# Extracted from test-gmulti-networks.R:646

# prequel ----------------------------------------------------------------------
rlang::local_options(lifecycle_verbosity = "quiet")
options("giotto.use_conda" = FALSE)
.netfix_giotto <- function() {
    g <- updateGiottoObject(
        GiottoData::loadGiottoMini("visium", verbose = FALSE))
    g@dimension_reduction <- NULL
    g@nn_network <- NULL
    g@spatial_network <- NULL
    g@spatial_enrichment <- NULL
    g
}
.netfix_multi <- function() {
    g1 <- .netfix_giotto()
    g2 <- .netfix_giotto()
    new_ids <- paste0("s2_", pDataDT(g2)$cell_ID)
    g2@cell_metadata$cell$rna@metaDT$cell_ID <- new_ids
    sl <- g2@spatial_locs$cell$raw
    sl@coordinates$cell_ID <- new_ids
    g2@spatial_locs$cell$raw <- sl
    sv <- g2@spatial_info$cell@spatVector
    sv$poly_ID <- new_ids
    g2@spatial_info$cell@spatVector <- sv
    g2@spatial_info$cell@unique_ID_cache <- new_ids
    e <- g2@expression$cell$rna$raw
    colnames(e@exprMat) <- new_ids
    g2@expression$cell$rna$raw <- e
    g2@cell_ID$cell <- new_ids
    createGiottoMulti(list(a = g1, b = g2))
}
.net_edges <- function(g, name) {
    sn <- getSpatialNetwork(g, name = name, output = "spatialNetworkObj")
    e <- igraph::as_data_frame(sn@network, what = "edges")
    e <- e[order(e$from, e$to), c("from", "to"), drop = FALSE]
    rownames(e) <- NULL
    e
}
.netfix_joint <- function(mg, frame = "atlas") {
    sl <- .gm_fused_spatlocs(mg, space = NULL)
    sn <- .net_spatial_obj(sl,
        param = kNNNetworkParam(k = 5, filter = TRUE, output = "igraph"),
        name = paste0(frame, "_kNN_network"), parameters = list(k = 5),
        dimensions_to_use = NULL, spat_unit = "cell", verbose = FALSE)
    setSpatialNetwork(mg, sn, spat_unit = "cell",
        name = paste0(frame, "_kNN_network"))
}
.joint_ids <- function(mg, frame = "atlas") {
    spatIDs(getSpatialNetwork(mg, name = paste0(frame, "_kNN_network")))
}
.netfix_atlas <- function(mg) {
    e <- ext(mg@objects$a@spatial_locs$cell$raw)
    giottoSpace(mg, "atlas") <- combinedSpace(name = "atlas")
    mg <- spatShift(mg, dx = (e[2] - e[1]) * 0.9, space = "atlas",
        samples = "b")
    # `a` is in the layout by not moving — a member step says so
    spatShift(mg, dx = 0, space = "atlas", samples = "a")
}
.netfix_backed <- function(prefix, dir) {
    set.seed(nchar(prefix))
    n <- 60L
    locs <- data.table::data.table(cell_ID = paste0(prefix, seq_len(n)),
        sdimx = runif(n, 0, 100), sdimy = runif(n, 0, 100))
    m <- matrix(1, nrow = 2L, ncol = n,
        dimnames = list(c("g1", "g2"), locs$cell_ID))
    g <- createGiottoObject(expression = m, spatial_locs = locs, backend = dir)
    createSpatialNetwork(g, method = "Delaunay", name = "net")
}

# test -------------------------------------------------------------------------
g <- igraph::make_ring(3)
expect_null(.gm_merge_graphs(list(g, data.frame(a = 1))))
expect_null(.gm_merge_graphs(list(data.frame(a = 1), data.frame(a = 2))))
expect_true(igraph::is_igraph(.gm_merge_graphs(list(g, g))))
