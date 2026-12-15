# Tests for the analyzeData dispatch on labelProportionsParam.
#
# Canonical shape: param dispatches on the data class.
#   analyzeData(giotto, labelProportionsParam)   # sugar router
#   analyzeData(igraph, labelProportionsParam)   # in-mem network primary
#
# calculateLabelProportions() now wraps the giotto dispatch path.

options("giotto.use_conda" = FALSE)
options("lifecycle_verbosity" = "quiet")

g <- GiottoData::loadGiottoMini("viz")
activeSpatUnit(g) <- "aggregate"


test_that("labelProportionsParam factory captures all 3 group_methods", {
    p1 <- labelProportionsParam(labels = "leiden_clus",
        group_method = "table",
        groups = data.frame(grp = "all", cell_ID = head(spatIDs(g))),
        column_cell_id = "cell_ID")
    expect_s4_class(p1, "labelProportionsParam")
    expect_identical(p1$group_method, "table")

    p2 <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network",
        weights = TRUE, alpha = 0.5)
    expect_identical(p2$group_method, "spatialnetwork")
    expect_identical(p2$alpha, 0.5)

    p3 <- labelProportionsParam(labels = "leiden_clus",
        group_method = "polygon",
        spat_info = "aggregate")
    expect_identical(p3$group_method, "polygon")
    expect_identical(p3$spat_info, "aggregate")
})


test_that("analyzeData(giotto, ..) routes spatialnetwork to igraph primary method", {
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network")
    enr <- analyzeData(g, p,
        spat_unit = "aggregate", output = "spatEnrObj")
    expect_s4_class(enr, "spatEnrObj")
})


test_that("analyzeData(igraph, labelProportionsParam) consumes labels DT and returns wide DT", {
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network")
    sn <- getSpatialNetwork(g, spat_unit = "aggregate",
        name = "Delaunay_network", output = "spatialNetworkObj")
    labs <- spatValues(g, feats = "leiden_clus",
        spat_unit = "aggregate", verbose = FALSE)
    res <- analyzeData(sn[], p, labels = labs)
    expect_s3_class(res, "data.table")
    expect_true("group" %in% colnames(res))
    # rows are groups, additional cols are label categories
    expect_gt(ncol(res), 1L)
})


test_that("analyzeData(igraph, ..) errors without labels", {
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network")
    sn <- getSpatialNetwork(g, spat_unit = "aggregate",
        name = "Delaunay_network", output = "spatialNetworkObj")
    expect_error(analyzeData(sn[], p), "labels.*required")
})


test_that("calculateLabelProportions wrapper still produces equivalent output", {
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network")
    direct <- analyzeData(g, p, spat_unit = "aggregate", output = "data.table")
    wrapped <- calculateLabelProportions(g,
        labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network",
        spat_unit = "aggregate", output = "data.table")
    expect_equal(direct, wrapped)
})


test_that("table group_method stays inline and returns data.table", {
    rels <- data.frame(
        grp = rep(LETTERS[1:5], length.out = ncol(g)),
        cell_ID = colnames(g)
    )
    res <- calculateLabelProportions(g,
        labels = "leiden_clus",
        group_method = "table",
        groups = rels, column_cell_id = "cell_ID",
        spat_unit = "aggregate", output = "data.table")
    expect_s3_class(res, "data.table")
})


# spatialnetwork shares ####

# a, b, c, d; a-b weight 2, b-c weight 1 listed in both directions, d without
# an edge
.lp_toy <- function(weight = TRUE) {
    e <- data.frame(from = c("a", "b", "c"), to = c("b", "c", "b"))
    if (weight) e$weight <- c(2, 1, 1)
    igraph::graph_from_data_frame(e, directed = FALSE,
        vertices = data.frame(name = c("a", "b", "c", "d")))
}
.lp_toy_labels <- data.table::data.table(
    cell_ID = c("a", "b", "c", "d"), type = c("x", "y", "x", "y")
)
.lp_run <- function(x, labels, labels_col = "type", alpha = 1,
    weights = FALSE) {
    p <- labelProportionsParam(labels = labels_col,
        group_method = "spatialnetwork", alpha = alpha, weights = weights)
    analyzeData(x, p, labels = labels)
}

# the symmetrized edge table the method used to build, through the shared
# .lp_aggregate() tail
.lp_reference <- function(x, labels, labels_col, alpha, weights) {
    e <- data.table::as.data.table(igraph::as_data_frame(x, what = "edges"))
    w <- if (isTRUE(weights) && "weight" %in% names(e)) e$weight else 1
    rels <- unique(rbind(
        data.table::data.table(group = e$from, cell_ID = e$to, weight = w),
        data.table::data.table(group = e$to, cell_ID = e$from, weight = w)
    ))
    if (alpha != 0) {
        src <- unique(rels$group)
        rels <- rbind(rels,
            data.table::data.table(group = src, cell_ID = src, weight = alpha))
    }
    GiottoClass:::.lp_aggregate(rels, labels, labels_col)
}


test_that("spatialnetwork shares match a hand count", {
    expect_identical(
        .lp_run(.lp_toy(), .lp_toy_labels),
        data.table::data.table(group = c("a", "b", "c"),
            x = c(1, 2, 1) / c(2, 3, 2), y = c(1, 1, 1) / c(2, 3, 2),
            key = "group")
    )
    # no self row; each pair once although b-c is listed twice
    expect_identical(
        .lp_run(.lp_toy(), .lp_toy_labels, alpha = 0),
        data.table::data.table(group = c("a", "b", "c"),
            x = c(0, 1, 0), y = c(1, 0, 1), key = "group")
    )
    res <- .lp_run(.lp_toy(), .lp_toy_labels, alpha = 0.5, weights = TRUE)
    expect_equal(res$x, c(0.5 / 2.5, 3 / 3.5, 0.5 / 1.5))
    expect_equal(res$y, c(2 / 2.5, 0.5 / 3.5, 1 / 1.5))
})


test_that("spatialnetwork shares equal the edge-table route", {
    # a self loop counts once, besides the self row
    loopy <- igraph::add_edges(.lp_toy(), c("a", "a"), weight = 3)
    for (alpha in c(1, 0)) {
        expect_identical(.lp_run(loopy, .lp_toy_labels, alpha = alpha),
            .lp_reference(loopy, .lp_toy_labels, "type", alpha, FALSE))
    }
    sn <- getSpatialNetwork(g, spat_unit = "aggregate",
        name = "Delaunay_network", output = "spatialNetworkObj")[]
    expect_false(is.null(igraph::edge_attr(sn, "weight")))
    labs <- spatValues(g, feats = "leiden_clus", spat_unit = "aggregate",
        verbose = FALSE)
    labs[, chr := as.character(leiden_clus)]
    labs[seq(1L, .N, by = 7L), chr := NA_character_]
    labs[, fct := factor(chr, levels = rev(sort(unique(chr))))]
    for (col in c("leiden_clus", "chr", "fct")) {
        for (alpha in c(1, 0.5, 0)) {
            for (weights in c(FALSE, TRUE)) {
                lab <- labs[, c("cell_ID", col), with = FALSE]
                res <- .lp_run(sn, lab, col, alpha, weights)
                ref <- .lp_reference(sn, lab, col, alpha, weights)
                info <- sprintf("%s, alpha %s, weights %s", col, alpha, weights)
                if (weights) {
                    expect_equal(res, ref, tolerance = 1e-12, info = info)
                } else {
                    expect_identical(res, ref, info = info)
                }
            }
        }
    }
})


test_that("spatialnetwork warns only when asked for missing weights", {
    expect_no_warning(.lp_run(.lp_toy(), .lp_toy_labels, alpha = 0.5))
    expect_warning(
        res <- .lp_run(.lp_toy(weight = FALSE), .lp_toy_labels,
            weights = TRUE),
        "No 'weight' information"
    )
    expect_identical(res, .lp_run(.lp_toy(), .lp_toy_labels))
})
