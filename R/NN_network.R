#' @include generics.R
NULL



# networkParam classes ####

#' @rdname NNNetworkParam-class
#' @title NNNetworkParam — Nearest-Neighbour Network Param Classes
#' @description Virtual parent for [kNNNetworkParam-class] and
#' [sNNNetworkParam-class].
#' @exportClass NNNetworkParam
setClass("NNNetworkParam", contains = c("networkParam", "VIRTUAL"))

#' @rdname kNNNetworkParam-class
#' @title kNNNetworkParam — k-Nearest-Neighbour Network Param
#' @description
#' Constructor and class for k-Nearest-Neighbour network parameters. Pass
#' to [createNetwork()] to build a kNN graph. kNN edges are inherently
#' asymmetric (`a`'s k-nearest neighbours are not necessarily those for
#' which `a` is among the k-nearest), so the resulting graph is
#' **directed** when promoted to igraph.
#' @exportClass kNNNetworkParam
setClass("kNNNetworkParam", contains = "NNNetworkParam")


#' @name radiusNetworkParam-class
#' @title Fixed-radius network parameters
#' @description
#' Every pair of nodes within `eps` of each other is joined. Unlike kNN, node
#' degree is not fixed -- it follows local density, which is usually what is
#' meant by "cells that touch" in a tissue with varying cell density.
#'
#' Previously the only way to get this was `kNN` with a large `k` and a
#' `maximum_distance` filter, which searches for neighbours you then throw
#' away. This searches for the ones you asked for.
#'
#' The graph is symmetric by construction, so it is **undirected**.
#' @section Choosing this over a filtered kNN:
#' A kNN network with `maximum_distance` reproduces this graph exactly, but
#' only once `k` reaches the largest number of neighbours any node has within
#' `eps`. Below that it silently returns a truncated version, and nothing in
#' the output says which you got.
#'
#' That threshold is the reason to prefer this, and it is not a speed argument.
#' `dbscan::kNN` prunes as it searches while `frNN` enumerates the whole ball,
#' so a correctly sized kNN is usually the faster of the two. Measured at
#' 50,000 points, the crossover sits at `k` of roughly 150-200 and moves little
#' with density or point count -- below it kNN wins by up to ~5x, above it
#' `frNN` wins and the gap grows quickly.
#'
#' So a filtered kNN is faster when the neighbourhood is small enough that a
#' modest `k` covers it. The catch is that the `k` you need is the max degree
#' within `eps`, which you do not know without computing it -- which is what
#' `frNN` does. Reach for this when the radius is the thing you mean and you
#' would rather not guess.
#' @section Performance:
#' Backed by `dbscan::frNN`, which is exact. At 200,000 points with mean degree
#' 6 the search takes ~2 s. `spatstat.geom::closepairs()` is roughly 28x faster
#' and returns flat index vectors rather than the per-point lists `frNN` has to
#' be flattened out of, but \pkg{spatstat.geom} is not a Giotto dependency and
#' is 2D-only, so it is mentioned rather than used.
#' @exportClass radiusNetworkParam
setClass("radiusNetworkParam", contains = "NNNetworkParam")

#' @rdname sNNNetworkParam-class
#' @title sNNNetworkParam — Shared-Nearest-Neighbour Network Param
#' @description
#' Constructor and class for shared-Nearest-Neighbour network parameters.
#' sNN edges are symmetric by definition (`|N(a) ∩ N(b)| = |N(b) ∩ N(a)|`),
#' so the resulting graph is **undirected** — one edge per pair.
#' @exportClass sNNNetworkParam
setClass("sNNNetworkParam", contains = "NNNetworkParam")

#' @rdname delaunayNetworkParam-class
#' @title delaunayNetworkParam — Delaunay Network Param
#' @description
#' Constructor and class for Delaunay triangulation network parameters.
#' Delaunay edges are an undirected geometric relation, so the resulting
#' graph is **undirected** — one edge per pair.
#' @exportClass delaunayNetworkParam
setClass("delaunayNetworkParam", contains = "networkParam")


# networkParam constructors ####

#' @rdname kNNNetworkParam-class
#' @param k number of neighbours
#' @param filter apply `minimum_k`/`maximum_distance` post-filter
#' @param maximum_distance maximum edge length
#' @param minimum_k minimum neighbours per node when filtering
#' @param weight_fun function mapping distance to weight
#' @param include_weight,include_distance include columns in output
#' @param include_connectivity logical. Add a `connectivity` column: UMAP's
#'   fuzzy neighbour graph, each cell's distances scaled to its own
#'   neighbourhood. Name it as clustering's weight column to cluster on it.
#'   See *Edge weights* in [createNetwork()].
#' @param include_jaccard logical. Add a `jaccard` column: the Jaccard
#'   overlap of the two cells' neighbour sets. See *Edge weights* in
#'   [createNetwork()].
#' @param engine character. kNN search backend. `"dbscan"` (default) is exact
#'   and single-threaded, and is the better choice on small data where it is
#'   also faster. `"hnsw"` uses an approximate HNSW index via [hnswKNN()] --
#'   multithreaded and free of the kd-tree's degradation at PCA
#'   dimensionality, which is what makes it worth reaching for on large
#'   datasets. On 158,662 cells at `k = 30` it reproduced 99.995% of the exact
#'   network's undirected edges in 11.8s against 79.9s. Requires
#'   \pkg{RcppHNSW}. An `"auto"` setting that picks by dataset size is planned.
#' @param ef integer. `"hnsw"` only, ignored otherwise. Search beam width,
#'   default 200 -- the recall/speed dial. Higher values search more of the
#'   graph, moving the result closer to the exact `"dbscan"` answer at the cost
#'   of query time.
#' @param output `"data.table"` of edges (default), `"igraph"`, or `"parquet"`
#'   for a GiottoDisk `parquetEdgeStore` written to the artifact dump
#' @export
kNNNetworkParam <- function(k = 30L, filter = FALSE,
        maximum_distance = NULL, minimum_k = 0L,
        weight_fun = function(d) 1 / (1 + d),
        include_weight = TRUE, include_distance = TRUE,
        include_connectivity = FALSE, include_jaccard = FALSE,
        output = c("data.table", "igraph", "parquet"),
        engine = c("dbscan", "hnsw"), ef = 200) {
    output <- match.arg(output)
    engine <- match.arg(engine)
    checkmate::assert_count(k, positive = TRUE)
    checkmate::assert_count(minimum_k)
    checkmate::assert_flag(filter)
    checkmate::assert_number(maximum_distance, null.ok = TRUE)
    checkmate::assert_function(weight_fun)
    checkmate::assert_flag(include_weight)
    checkmate::assert_flag(include_distance)
    checkmate::assert_flag(include_connectivity)
    checkmate::assert_flag(include_jaccard)
    checkmate::assert_number(ef, lower = 1)

    p <- new("kNNNetworkParam", param = list())
    p$k <- as.integer(k)
    p$filter <- filter
    p$maximum_distance <- maximum_distance
    p$minimum_k <- as.integer(minimum_k)
    p$weight_fun <- weight_fun
    p$include_weight <- include_weight
    p$include_distance <- include_distance
    p$include_connectivity <- include_connectivity
    p$include_jaccard <- include_jaccard
    p$output <- output
    p$engine <- engine
    p$ef <- as.numeric(ef)
    p
}

#' @rdname sNNNetworkParam-class
#' @param k number of neighbours used to compute sharing
#' @param top_shared keep at least this many edges per node. `"giotto"`
#'   method only.
#' @param minimum_shared keep edges with at least this many shared
#'   neighbours. `"giotto"` method only.
#' @param method which pairs become edges. `"giotto"` (default): the kNN
#'   pairs with at least `minimum_shared` shared neighbours, plus each cell's
#'   `top_shared` best. `"jaccard"`: every pair whose neighbour sets
#'   overlap, kept when their Jaccard overlap is at least `prune`. This
#'   includes pairs that are not each other's neighbours.
#' @param prune smallest Jaccard overlap kept. `"jaccard"` method only.
#'   Default 1/15.
#' @param weight_fun function mapping distance to weight
#' @param include_weight,include_distance include columns in output
#' @param include_connectivity logical. Add a `connectivity` column (UMAP's
#'   fuzzy neighbour graph). See *Edge weights* in [createNetwork()].
#' @param include_jaccard logical. Add a `jaccard` column (neighbour-set
#'   overlap). `NULL` (default): `TRUE` for `method = "jaccard"`, else
#'   `FALSE`. See *Edge weights* in [createNetwork()].
#' @param engine character. kNN search backend. `"dbscan"` (default) is exact
#'   and single-threaded, and is the better choice on small data where it is
#'   also faster. `"hnsw"` uses an approximate HNSW index via [hnswKNN()] --
#'   multithreaded and free of the kd-tree's degradation at PCA
#'   dimensionality, which is what makes it worth reaching for on large
#'   datasets. On 158,662 cells at `k = 30` it reproduced 99.995% of the exact
#'   network's undirected edges in 11.8s against 79.9s. Requires
#'   \pkg{RcppHNSW}. An `"auto"` setting that picks by dataset size is planned.
#' @param ef integer. `"hnsw"` only, ignored otherwise. Search beam width,
#'   default 200 -- the recall/speed dial. Higher values search more of the
#'   graph, moving the result closer to the exact `"dbscan"` answer at the cost
#'   of query time.
#' @param output `"data.table"` of edges (default), `"igraph"`, or `"parquet"`
#'   for a GiottoDisk `parquetEdgeStore` written to the artifact dump
#' @export
sNNNetworkParam <- function(k = 30L, top_shared = 3L, minimum_shared = 5L,
        method = c("giotto", "jaccard"), prune = 1 / 15,
        weight_fun = function(d) 1 / (1 + d),
        include_weight = TRUE, include_distance = TRUE,
        include_connectivity = FALSE, include_jaccard = NULL,
        output = c("data.table", "igraph", "parquet"),
        engine = c("dbscan", "hnsw"), ef = 200) {
    output <- match.arg(output)
    engine <- match.arg(engine)
    method <- match.arg(method)
    checkmate::assert_count(k, positive = TRUE)
    checkmate::assert_count(top_shared)
    checkmate::assert_count(minimum_shared)
    checkmate::assert_number(prune, lower = 0, upper = 1)
    checkmate::assert_function(weight_fun)
    checkmate::assert_flag(include_weight)
    checkmate::assert_flag(include_distance)
    checkmate::assert_flag(include_connectivity)
    checkmate::assert_flag(include_jaccard, null.ok = TRUE)
    checkmate::assert_number(ef, lower = 1)
    # a Jaccard sNN is chosen by its overlaps, so they come with it
    if (is.null(include_jaccard)) include_jaccard <- method == "jaccard"

    p <- new("sNNNetworkParam", param = list())
    p$k <- as.integer(k)
    p$top_shared <- as.integer(top_shared)
    p$minimum_shared <- as.integer(minimum_shared)
    p$method <- method
    p$prune <- prune
    p$weight_fun <- weight_fun
    p$include_weight <- include_weight
    p$include_distance <- include_distance
    p$include_connectivity <- include_connectivity
    p$include_jaccard <- include_jaccard
    p$output <- output
    p$engine <- engine
    p$ef <- as.numeric(ef)
    p
}

#' @rdname delaunayNetworkParam-class
#' @param method backend: `"geometry"` (default), `"deldir"`, or
#'   `"RTriangle"`
#' @param maximum_distance maximum edge length, or `"auto"`, or `NULL`
#' @param minimum_k minimum neighbours per node when filtering
#' @param weight_fun function mapping distance to weight
#' @param include_weight,include_distance include columns in output
#' @param output `"data.table"` of edges (default), `"igraph"`, or `"parquet"`
#'   for a GiottoDisk `parquetEdgeStore` written to the artifact dump
#' @param options *geometry only.* passed to `geometry::delaunayn`
#' @param Y,j,S *RTriangle only.* passed to `RTriangle::triangulate`
#' @export
delaunayNetworkParam <- function(
        method = c("geometry", "deldir", "RTriangle"),
        maximum_distance = "auto", minimum_k = 0L,
        weight_fun = function(d) 1 / d,
        include_weight = TRUE, include_distance = TRUE,
        output = c("data.table", "igraph", "parquet"),
        options = "Pp", Y = TRUE, j = TRUE, S = 0) {
    method <- match.arg(method)
    output <- match.arg(output)
    checkmate::assert_count(minimum_k)
    checkmate::assert_function(weight_fun)
    checkmate::assert_flag(include_weight)
    checkmate::assert_flag(include_distance)
    # maximum_distance takes "auto" as well as a number, so it is checked by
    # hand rather than with assert_number()
    if (!is.null(maximum_distance) &&
            !identical(maximum_distance, "auto") &&
            !checkmate::test_number(maximum_distance)) {
        stop("[delaunayNetworkParam] `maximum_distance` must be a number, ",
             '"auto", or NULL', call. = FALSE)
    }

    p <- new("delaunayNetworkParam", param = list())
    p$method <- method
    p$maximum_distance <- maximum_distance
    p$minimum_k <- as.integer(minimum_k)
    p$weight_fun <- weight_fun
    p$include_weight <- include_weight
    p$include_distance <- include_distance
    p$output <- output
    p$options <- options
    p$Y <- Y
    p$j <- j
    p$S <- S
    p
}

#' @rdname radiusNetworkParam-class
#' @param eps numeric. Radius within which nodes are joined. There is no
#'   default -- the right value is set by the data's units and cell spacing.
#'   A reasonable starting point is a high quantile of the edge lengths of a
#'   Delaunay network on the same points.
#' @param minimum_k integer. Retain this many nearest neighbours per node even
#'   if they fall outside `eps`. Guards against isolated nodes in sparse
#'   regions, which otherwise drop out of the network entirely. Default `0`.
#' @param weight_fun function mapping distance to weight
#' @param include_weight,include_distance logical
#' @param output `"data.table"` of edges (default), `"igraph"`, or `"parquet"`
#'   for a GiottoDisk `parquetEdgeStore` written to the artifact dump
#' @returns a `radiusNetworkParam` object
#' @examples
#' p <- radiusNetworkParam(eps = 25)
#' @export
radiusNetworkParam <- function(eps,
        minimum_k = 0L,
        weight_fun = function(d) 1 / (1 + d),
        include_weight = TRUE, include_distance = TRUE,
        output = c("data.table", "igraph", "parquet")) {
    output <- match.arg(output)
    checkmate::assert_number(eps, lower = 0, finite = TRUE)
    checkmate::assert_count(minimum_k)
    checkmate::assert_function(weight_fun)
    checkmate::assert_flag(include_weight)
    checkmate::assert_flag(include_distance)

    p <- new("radiusNetworkParam", param = list())
    p$eps <- as.numeric(eps)
    p$minimum_k <- as.integer(minimum_k)
    p$weight_fun <- weight_fun
    p$include_weight <- include_weight
    p$include_distance <- include_distance
    p$output <- output
    p
}


#' @title networkParam — Dispatcher constructor
#' @name networkParam
#' @description
#' Returns the appropriate concrete `*NetworkParam` based on `type`.
#' Equivalent to calling [kNNNetworkParam()], [sNNNetworkParam()], or
#' [delaunayNetworkParam()] directly.
#' @param type one of `"kNN"`, `"sNN"`, `"delaunay"`, `"radius"`
#' @param ... arguments forwarded to the type-specific constructor
#' @returns a [networkParam-class]-inheriting object
#' @examples
#' p <- networkParam("kNN", k = 30)
#' @export
networkParam <- function(type = c("kNN", "sNN", "delaunay", "radius"), ...) {
    type <- match.arg(type)
    switch(type,
        kNN      = kNNNetworkParam(...),
        sNN      = sNNNetworkParam(...),
        delaunay = delaunayNetworkParam(...),
        radius   = radiusNetworkParam(...)
    )
}


# createNetwork methods ####

# Internal helper: post-process the edge data.table from a builder helper
# and emit per the param's `output` slot. Centralizes node_id substitution,
# column trim, directionality handling, and output dispatch.
.finalize_network <- function(network_dt, x, node_ids, type, directed, param,
        verbose = NULL) {
    # NSE vars
    from <- to <- NULL

    # default node_ids are input matrix rownames
    if (is.null(node_ids) && !is.null(rownames(x))) {
        node_ids <- rownames(x)
    }
    # the nodes with an edge, in order of first appearance: found on the
    # integer indices before they become IDs, since unique() over the ID
    # strings dominates the cost of large networks
    all_index <- unique(c(network_dt$from, network_dt$to))
    if (!is.null(node_ids)) {
        names(node_ids) <- seq_along(node_ids)
        if (is.numeric(all_index)) all_index <- node_ids[all_index]
        network_dt[, "from" := node_ids[from]]
        network_dt[, "to" := node_ids[to]]
    }

    # cols to keep
    keep_cols <- c("from", "to")

    # A node with no surviving edge is not a vertex of the graph built below,
    # so it disappears from every downstream result -- proximity enrichment,
    # motifs, neighbourhood composition -- with nothing to say it went. That is
    # easy to cause by accident: the Delaunay default is
    # maximum_distance = "auto", which trims long edges and on a clustered
    # section can strand a few hundred cells. Say so rather than letting the
    # cell count quietly disagree with the input.
    n_dropped <- nrow(x) - length(all_index)
    if (n_dropped > 0L) {
        vmsg(.v = verbose, sprintf(
            "%d of %d node(s) have no edges and are omitted from the network",
            n_dropped, nrow(x)
        ))
    }

    if (isTRUE(param$include_weight)) keep_cols <- c(keep_cols, "weight")
    if (isTRUE(param$include_distance)) keep_cols <- c(keep_cols, "distance")
    if (type == "sNN") keep_cols <- c(keep_cols, "shared")
    if (isTRUE(param$include_connectivity)) {
        keep_cols <- c(keep_cols, "connectivity")
    }
    if (isTRUE(param$include_jaccard)) keep_cols <- c(keep_cols, "jaccard")
    network_dt <- network_dt[, keep_cols, with = FALSE]

    # resolve output
    output <- param$output

    if (output == "data.table") {
        # an edge table does not itself say whether its edges have a direction
        data.table::setattr(network_dt, "directed", directed)
        return(network_dt)
    }
    if (output == "igraph") {
        return(igraph::graph_from_data_frame(
            network_dt, directed = directed, vertices = all_index
        ))
    }
    if (output == "parquet") {
        package_check("GiottoDisk", repository = "github:giotto-suite/GiottoDisk")
        # the store records whether edges are directed (kNN) or each pair is
        # stored once, and its kind
        store_args <- list(directed = directed,
            type = switch(type, kNN = "kNN", sNN = "sNN", "spatial"))
        # written to the artifact dump, like every verb's store output
        # (adr/0023)
        store <- GiottoDisk::storeCreate(type = "parquetEdgeStore")
        return(do.call(GiottoDisk::storeWrite,
            c(list(store, network_dt), store_args)))
    }
    stop(sprintf("[createNetwork] unknown output: %s", output))
}

#' @rdname createNetwork
#' @section Edge weights:
#' A nearest-neighbour network can carry more than one weight, each in its own
#' column, and clustering is told which column to weight by:
#'   * **weight** (default): `weight_fun(distance)`, \eqn{1/(1 + distance)}
#'   unless changed. It depends only on the edge's own distance, so its range
#'   follows the units of the embedding.
#'   * **connectivity** (`include_connectivity = TRUE`): UMAP's fuzzy
#'   neighbour graph. Each cell's distances are scaled to its own
#'   neighbourhood, so its nearest neighbour gets 1, and the two directions of
#'   a pair are combined, so a pair has one value.
#'   * **jaccard** (`include_jaccard = TRUE`): the overlap of the two cells'
#'   neighbour sets. With `sNNNetworkParam(method = "jaccard")` the edges are
#'   chosen by it as well.
#'
#' The established pairings are **connectivity** on a kNN, the graph it is
#' defined on, and **jaccard** on an sNN. Either can be added to either
#' network: an sNN drops some of each cell's kNN edges, so its connectivity
#' values no longer form UMAP's graph, and jaccard on a kNN is the sNN with
#' nothing pruned. Having both on one network clusters the same edges under
#' different weights, which separates the effect of the weights from the
#' effect of the edges.
#'
#' Both extra weights need each cell's whole neighbourhood, so they are made
#' while the network is built and cannot be added to a stored one. They count
#' a cell as its own first neighbour, which Giotto's `k` does not: a kNN of
#' `k` here corresponds to `k + 1` where a cell is counted among its own
#' neighbours.
#'
#' The `weight` name is kept for the distance weight so existing networks and
#' calls keep their meaning; the column clustering weights by is named
#' separately.
setMethod("createNetwork", signature("matrix", "kNNNetworkParam"),
    function(x, param, node_ids = NULL, verbose = NULL, ...) {
        if (length(x) == 0L) {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork] empty matrix provided.
                No network can be generated"
            ))
        }
        dt <- .net_dt_knn(
            x = x, k = param$k, filter = param$filter,
            maximum_distance = param$maximum_distance,
            minimum_k = param$minimum_k,
            weight_fun = param$weight_fun,
            include_weight = param$include_weight,
            include_distance = param$include_distance,
            include_connectivity = param$include_connectivity,
            include_jaccard = param$include_jaccard,
            engine = param$engine,
            ef = param$ef,
            verbose = verbose, ...
        )
        .finalize_network(dt, x = x, node_ids = node_ids,
            type = "kNN", directed = TRUE, param = param,
            verbose = verbose)
    }
)


#' @rdname createNetwork
setMethod("createNetwork", signature("matrix", "radiusNetworkParam"),
    function(x, param, node_ids = NULL, verbose = NULL, ...) {
        if (length(x) == 0L) {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork] empty matrix provided.
                No network can be generated"
            ))
        }
        dt <- .net_dt_radius(
            x = x, eps = param$eps,
            minimum_k = param$minimum_k,
            weight_fun = param$weight_fun,
            include_weight = param$include_weight,
            include_distance = param$include_distance,
            verbose = verbose, ...
        )
        .finalize_network(dt, x = x, node_ids = node_ids,
            type = "radius", directed = FALSE, param = param,
            verbose = verbose)
    }
)

#' @rdname createNetwork
setMethod("createNetwork", signature("matrix", "sNNNetworkParam"),
    function(x, param, node_ids = NULL, verbose = NULL, ...) {
        if (length(x) == 0L) {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork] empty matrix provided.
                No network can be generated"
            ))
        }
        dt <- .net_dt_snn(
            x = x, k = param$k,
            top_shared = param$top_shared,
            minimum_shared = param$minimum_shared,
            method = param$method,
            prune = param$prune,
            weight_fun = param$weight_fun,
            include_weight = param$include_weight,
            include_distance = param$include_distance,
            include_connectivity = param$include_connectivity,
            include_jaccard = param$include_jaccard,
            engine = param$engine,
            ef = param$ef,
            verbose = verbose, ...
        )
        # sNN: symmetric relation, collapse to undirected unique pairs.
        # `rank` is per-source and ill-defined after symmetrization — dropped.
        dt <- .undirected_unique(dt)
        .finalize_network(dt, x = x, node_ids = node_ids,
            type = "sNN", directed = FALSE, param = param,
            verbose = verbose)
    }
)

#' @rdname createNetwork
setMethod("createNetwork", signature("matrix", "delaunayNetworkParam"),
    function(x, param, node_ids = NULL, verbose = NULL, ...) {
        if (length(x) == 0L) {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork] empty matrix provided.
                No network can be generated"
            ))
        }
        # 2D-only backends. This lives here rather than in
        # createSpatialDelaunayNetwork() so that a direct createNetwork() call
        # is checked too -- it previously reached deldir with 3D coordinates
        # and failed somewhere inside it.
        if (ncol(x) > 2L && param$method != "geometry") {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork]", param$method, "only applies to 2D data.",
                "Use method = \"geometry\" for 3D"
            ), call. = FALSE)
        }
        helper <- switch(param$method,
            deldir    = .net_dt_del_deldir,
            RTriangle = .net_dt_del_rtriangle,
            geometry  = .net_dt_del_geometry
        )
        # Build per-backend arg list. Each helper accepts only a subset;
        # don't forward irrelevant Param slots.
        helper_args <- list(
            x = x,
            include_weight = param$include_weight,
            maximum_distance = param$maximum_distance,
            minimum_k = param$minimum_k,
            weight_fun = param$weight_fun
        )
        if (param$method == "geometry") {
            helper_args$options <- param$options
        } else if (param$method == "RTriangle") {
            helper_args$Y <- param$Y
            helper_args$j <- param$j
            helper_args$S <- param$S
        }
        dt <- do.call(helper, c(helper_args, list(...)))$delaunay_network_DT
        .finalize_network(dt, x = x, node_ids = node_ids,
            type = "delaunay", directed = FALSE, param = param,
            verbose = verbose)
    }
)

# Collapse a directed (from, to) edge table to an undirected unique pair
# table by canonicalizing each pair as (min, max) and applying `unique()`
# on the (from, to) key.
.undirected_unique <- function(dt) {
    from <- to <- NULL
    if (nrow(dt) == 0L) return(dt)
    swap <- dt$from > dt$to
    if (any(swap)) {
        tmp <- dt$from[swap]
        data.table::set(dt, which(swap), "from", dt$to[swap])
        data.table::set(dt, which(swap), "to", tmp)
    }
    unique(dt, by = c("from", "to"))
}

# Legacy string-arg shim — translates the pre-Param signature
# `createNetwork(x, type = ..., method = ..., as.igraph = ..., ...)`
# into the appropriate Param and dispatches.
#' @rdname createNetwork
setMethod("createNetwork", signature("matrix", "missing"),
    function(x, param,
            type = c("sNN", "kNN", "delaunay"),
            method = c("dbscan", "geometry", "RTriangle", "deldir"),
            node_ids = NULL,
            include_distance = TRUE,
            include_weight = TRUE,
            as.igraph = TRUE,
            verbose = NULL,
            ...) {
        if (length(x) == 0L) {
            stop(wrap_txt(errWidth = TRUE,
                "[createNetwork] empty matrix provided.
                No network can be generated"
            ))
        }
        type <- match.arg(type, choices = c("sNN", "kNN", "delaunay"))
        mdef <- c("dbscan", "geometry", "RTriangle", "deldir")
        mchoices <- if (type %in% c("sNN", "kNN")) {
            "dbscan"
        } else {
            c("geometry", "deldir", "RTriangle")
        }
        if (identical(method, mdef)) method <- mchoices[[1L]]
        method <- match.arg(method, choices = mchoices)

        # translate as.igraph → output
        output <- if (isTRUE(as.igraph)) "igraph" else "data.table"

        # build Param, splitting `...` into Param ctor args vs method args
        param_ctor <- switch(type,
            kNN = kNNNetworkParam, sNN = sNNNetworkParam,
            delaunay = delaunayNetworkParam
        )
        ctor_formals <- names(formals(param_ctor))
        dots <- list(...)
        ctor_args <- dots[intersect(names(dots), ctor_formals)]
        method_args <- dots[setdiff(names(dots), ctor_formals)]
        ctor_args$include_weight <- include_weight
        ctor_args$include_distance <- include_distance
        ctor_args$output <- output
        if (type == "delaunay") ctor_args$method <- method
        param <- do.call(param_ctor, ctor_args)

        do.call(createNetwork, c(
            list(x = x, param = param, node_ids = node_ids,
                verbose = verbose),
            method_args
        ))
    }
)


# Higher-level dispatches ####

#' @rdname createNetwork
setMethod("createNetwork", signature("spatLocsObj", "networkParam"),
    function(x, param, node_ids = NULL, ...) {
        sl_dt <- x[]
        coord_cols <- intersect(c("sdimx", "sdimy", "sdimz"), names(sl_dt))
        coords <- as.matrix(sl_dt[, coord_cols, with = FALSE])
        if (is.null(node_ids) && "cell_ID" %in% names(sl_dt)) {
            node_ids <- sl_dt$cell_ID
        }
        createNetwork(coords, param, node_ids = node_ids, ...)
    }
)

#' @rdname createNetwork
#' @param dimensions_to_use integer vector; columns of the `dimObj` matrix
#'   to keep when building the network. `NULL` (default) keeps all.
setMethod("createNetwork", signature("dimObj", "networkParam"),
    function(x, param, dimensions_to_use = NULL, ...) {
        mat <- x[]
        if (!is.null(dimensions_to_use)) {
            dimensions_to_use <- dimensions_to_use[
                dimensions_to_use %in% seq_len(ncol(mat))
            ]
            mat <- mat[, dimensions_to_use, drop = FALSE]
        }
        createNetwork(mat, param, ...)
    }
)

#' @rdname createNetwork
#' @param feats_to_use features to build from when the input is an
#'   expression matrix. `NULL` (default) uses all
setMethod("createNetwork", signature("exprObj", "networkParam"),
    function(x, param, feats_to_use = NULL, ...) {
        m <- x[]
        if (!is.null(feats_to_use)) {
            m <- m[rownames(m) %in% feats_to_use, , drop = FALSE]
        }
        # cells are the nodes, so they are the rows
        m <- t_flex(m)
        createNetwork(m, param, node_ids = rownames(m), ...)
    }
)


# createNetwork(gAny, networkParam) ####

#' @rdname createNetwork
#' @param spat_unit spatial unit (object methods)
#' @param feat_type feature type (object methods)
#' @param key a [gkey()], or its string form, naming the input to build the
#'   network from: a dimension reduction, a set of spatial locations or an
#'   expression matrix. A slot name alone (`"spatial_locs"`,
#'   `"dimension_reduction"`) takes that slot's default. `NULL` (default)
#'   reads the `pca` reduction for kNN and sNN networks, and spatial
#'   locations `raw` for radius and Delaunay networks. The other params
#'   naming the input take precedence over the key's (see [gkey()]); what
#'   neither gives is the object's default
#' @param dim_reduction_to_use,dim_reduction_name,spat_loc_name,expression_values
#'   name the input: a dimension reduction's method and name, a set of
#'   spatial locations, or an expression matrix. Keys, as in [gkey()]
#' @param space name of a coordinate frame registered on the object, for a
#'   network over spatial locations (see *Spatial networks*). `NULL`
#'   (default) is each sample's own frame
#' @param name name to store the network under. `NULL` (default):
#'   `<method>_network` for a spatial network, prefixed by `space` when one is
#'   given, and `<method>.<reduction>` for a network over a reduction
#' @param dimensions_to_use columns of the input to build from, by position
#'   or name, or `"all"`. `NULL` (default): the first 10 dimensions of a
#'   reduction, and every coordinate of spatial locations
#' @param keep_knn (sNN networks) with `output = "gobject"`, also write the
#'   kNN network the sNN was derived from, from the same search: as
#'   `kNN.<reduction>`, or for a named sNN under its name with `sNN` changed
#'   to `kNN` (`kNN.` prefixed if it has no `sNN`)
#' @param output `"gobject"` (default) writes the network into the object and
#'   returns the object. Otherwise the network is returned: as a
#'   `spatialNetworkObj` (spatial input) or `nnNetObj` (other input), an
#'   `igraph` or a `data.table`. This replaces the `output` the param
#'   carries, which applies when a matrix or subobject is given directly
#' @param verbose be verbose
#' @section Spatial networks:
#' A network over spatial locations measures distances, so it is built in one
#' coordinate frame. On a `giotto` that is its own, or `space`. On a
#' `giottoMulti` the space sets the size of the job (adr/0006): with a
#' `combinedSpace` one network is built over its members in the shared
#' frame, and written to the multi, so edges may cross samples; otherwise
#' each sample's network is built in its own frame and written into that
#' sample, and a returned result merges them, with no edge between samples.
#' Either way the network covers only the cells the multi's subset keeps.
#' A network over a reduction or expression has no frame: on a multi it is
#' built over the joint result, and `space` is refused.
#'
#' `radiusNetworkParam` reads spatial locations unless `key` says otherwise.
#' A radius is a distance with units, and for a radius graph those units are
#' almost always the tissue's -- "cells within 25 um". Reading a reduction by
#' default would have silently measured `eps` in PCA units.
setMethod("createNetwork", signature("gAny", "networkParam"),
    function(x, param, spat_unit = NULL, feat_type = NULL, key = NULL,
        space = NULL, name = NULL, dimensions_to_use = NULL,
        keep_knn = FALSE,
        output = c("gobject", "spatialNetworkObj", "nnNetObj", "igraph",
            "data.table"),
        dim_reduction_to_use = NULL, dim_reduction_name = NULL,
        spat_loc_name = NULL, expression_values = NULL, verbose = NULL,
        ...) {
        output <- match.arg(output)
        checkmate::assert_flag(keep_knn)
        default_ft <- set_default_feat_type(x, feat_type = feat_type,
            spat_unit = set_default_spat_unit(x, spat_unit = spat_unit))
        key <- .net_input_key(param, key, feat_type = default_ft,
            dim_reduction_to_use = dim_reduction_to_use,
            dim_reduction_name = dim_reduction_name,
            spat_loc_name = spat_loc_name,
            expression_values = expression_values)
        # the edge table is the result; the setter gives it the form its
        # object keeps (adr/0023)
        if (!identical(param$output, "parquet")) param$output <- "data.table"
        given <- list(spat_unit = spat_unit, feat_type = feat_type,
            dim_reduction_to_use = dim_reduction_to_use,
            dim_reduction_name = dim_reduction_name,
            spat_loc_name = spat_loc_name,
            expression_values = expression_values)
        given <- given[!vapply(given, is.null, logical(1L))]
        spatial <- identical(key@slot, "spatial_locs")
        if (spatial && keep_knn) {
            stop("[createNetwork] `keep_knn` applies to an sNN network ",
                "over a reduction or expression", call. = FALSE)
        }
        if (!spatial && !is.null(space)) {
            stop("[createNetwork] `space` is a coordinate frame, and only a ",
                "network over spatial locations is built in one. Name the ",
                "input with `key`", call. = FALSE)
        }
        # the per-sample writes inside are one operation, recorded below
        res <- .no_history(if (spatial) {
            .net_spatial(x, param, key, given, space = space,
                name = name, dimensions_to_use = dimensions_to_use,
                output = output, verbose = verbose, ...)
        } else {
            .net_feature_space(x, param, key, given, name = name,
                dimensions_to_use = dimensions_to_use, keep_knn = keep_knn,
                output = output, verbose = verbose, ...)
        })
        if (output != "gobject") return(res)
        recordGiottoStep(res, fn = "createNetwork",
            params = c(.ghistory_param_record(param), list(
                key = as.character(key), space = space, name = name)),
            description = "_network")
    }
)

# The columns to build from: `dims` by position or name, "all", or with
# `NULL` the default for the input.
.net_dims <- function(cols, dims, default) {
    dims <- dims %||% default
    if (identical(dims, "all")) return(cols)
    if (is.character(dims)) return(intersect(cols, dims))
    cols[dims[dims %in% seq_along(cols)]]
}

# A network's method label: what its param is, for @method, nn_type and the
# default name.
.net_label <- function(param) {
    if (inherits(param, "sNNNetworkParam")) return("sNN")
    if (inherits(param, "kNNNetworkParam")) return("kNN")
    if (inherits(param, "radiusNetworkParam")) return("radius")
    if (inherits(param, "delaunayNetworkParam")) return("Delaunay")
    class(param)[[1L]]
}

# What a spatial network records in @method: the backend that built it, in
# the spelling the spatial network wrappers have always stored.
.net_method_record <- function(param) {
    if (inherits(param, "delaunayNetworkParam")) {
        m <- param$method %||% "geometry"
        return(if (identical(m, "geometry")) "delaunayn_geometry" else m)
    }
    if (inherits(param, "radiusNetworkParam")) return("radius")
    param$engine %||% .net_label(param)
}

# What a spatial network records in @parameters: the param's settings that
# are values, the coordinates used, and the frame. The frame is NA in a
# sample's own coordinates (adr/0006).
.net_param_record <- function(param, dimensions_to_use, sp) {
    rec <- Filter(function(v) is.atomic(v) && length(v) <= 1L,
        param@param)
    rec$output <- NULL
    rec$dimensions <- dimensions_to_use %||% "all"
    rec$space <- if (is.null(sp)) NA_character_ else sp@name
    rec
}

# A network in the form `output` asks for, from the subobject it was built
# as.
.net_output <- function(obj, output) {
    # a returned subobject holds a graph, not the edge table it was built as
    if (output != "data.table") obj@network <- .net_edges_to_igraph(obj@network)
    switch(output,
        gobject = obj,
        spatialNetworkObj = ,
        nnNetObj = {
            if (!inherits(obj, output)) {
                stop(sprintf(paste0("[createNetwork] this network is a %s; ",
                    "`output = \"%s\"` does not fit its input"),
                    class(obj)[[1L]], output), call. = FALSE)
            }
            obj
        },
        igraph = igraph::as.igraph(obj),
        data.table = data.table::as.data.table(obj))
}

# One spatialNetworkObj from spatial locations, in their frame.
.net_spatial_obj <- function(sl, param, name, parameters, dimensions_to_use,
    spat_unit, verbose, ...) {
    dt <- sl[]
    cols <- .net_dims(intersect(c("sdimx", "sdimy", "sdimz"), names(dt)),
        dimensions_to_use, default = "all")
    net <- createNetwork(as.matrix(dt[, cols, with = FALSE]), param,
        node_ids = dt$cell_ID, verbose = verbose, ...)
    create_spat_net_obj(name = name, method = .net_method_record(param),
        parameters = parameters, network = net, spat_unit = spat_unit,
        provenance = prov(sl))
}

# A network over spatial locations. On a giottoMulti the space sizes the job
# (adr/0006): a combinedSpace is one network in the shared frame, written to
# the multi; otherwise one network per sample in its own frame, written into
# that sample (adr/0009), and merged when returned (adr/0014). Both read the
# locations through the multi, so a network covers only the cells the frozen
# subset keeps, as every result built on the multi does.
.net_spatial <- function(x, param, key, given, space, name,
    dimensions_to_use, output, verbose, ...) {
    if (identical(output, "nnNetObj")) {
        stop("[createNetwork] a network over spatial locations is a ",
            "spatialNetworkObj", call. = FALSE)
    }
    if (identical(space, "spatial") || identical(space, "expression")) {
        if (!space %in% names(x@spaces)) {
            stop("[createNetwork] `space` names a coordinate frame; ",
                "\"expression\" / \"spatial\" chose the input, which is ",
                "now `key`", call. = FALSE)
        }
    }
    sp <- .resolve_space(x, space)
    name <- name %||% paste0(
        if (!is.null(sp)) paste0(sp@name, "_"), .net_label(param), "_network")
    parameters <- .net_param_record(param, dimensions_to_use, sp)
    loc_name <- given$spat_loc_name %||% key@name
    su <- given$spat_unit %||% key@spat_unit %||%
        if (inherits(x, "giottoMulti")) {
            .gm_default_handle(x, "spat_unit")
        } else {
            set_default_spat_unit(x)
        }
    build <- function(sl, spat_unit) {
        .net_spatial_obj(sl, param, name = name, parameters = parameters,
            dimensions_to_use = dimensions_to_use, spat_unit = spat_unit,
            verbose = verbose, ...)
    }

    if (!inherits(x, "giottoMulti")) {
        sl <- getGiotto(x, key = key, spat_unit = su,
            spat_loc_name = given$spat_loc_name, space = space)
        sn <- build(sl, su)
        if (output != "gobject") return(.net_output(sn, output))
        return(setSpatialNetwork(x, sn, spat_unit = su, name = name,
            verbose = verbose))
    }

    if (inherits(sp, "combinedSpace")) {
        members <- names(sp)
        if (length(members) == 0L) {
            stop("[createNetwork] combinedSpace '", sp@name, "' names no ",
                "samples, so there is nothing to build over. Record a ",
                "transform onto it, or declare membership with a member ",
                "step.", call. = FALSE)
        }
        unknown <- setdiff(members, names(x@objects))
        if (length(unknown) > 0L) {
            stop("[createNetwork] combinedSpace '", sp@name, "' names ",
                "sample(s) absent from the object: ", toString(unknown),
                call. = FALSE)
        }
        sl <- getSpatialLocations(x, spat_unit = su, name = loc_name,
            space = space, output = "spatLocsObj")
        sn <- build(sl, su)
        if (output != "gobject") return(.net_output(sn, output))
        return(setSpatialNetwork(x, sn, spat_unit = su, name = name,
            verbose = verbose))
    }

    # Each sample's locations in its own frame, read through the multi
    # (adr/0008), so the network is built over the cells the frozen subset
    # keeps, as the multi's other results are. A sample the subset emptied,
    # or that holds no locations, gets none. The network is still the
    # sample's, written into it: `mg[[s]]`, being raw, may then hold a network
    # over fewer cells than it has.
    # Networks that are kept go into their samples, so they are built in the
    # samples' own IDs; those returned are merged and need the prefix.
    per <- getSpatialLocations(x, spat_unit = su, name = loc_name,
        space = space, output = "spatLocsObj", per_sample = TRUE,
        local_ids = output == "gobject")
    names_of <- .gm_resolve_axis(x, "spat_unit", su)$map
    nets <- list()
    for (s in names(per)) {
        sn <- build(per[[s]], names_of[[s]])
        if (output == "gobject") {
            x <- setSpatialNetwork(x, sn, spat_unit = names_of[[s]],
                name = name, sample = s, verbose = verbose)
        } else {
            nets[[s]] <- if (output == "data.table") {
                sn
            } else {
                .net_output(sn, "spatialNetworkObj")
            }
        }
    }
    if (output == "gobject") return(x)
    if (output == "data.table") {
        return(.gm_stack_network_dts(unname(nets), "networkDT"))
    }
    .net_output(.gm_merge_networks(unname(nets), "spatialNetworkObj"), output)
}

# A network over a reduction or expression matrix: one basis, so one network
# over every cell it holds, joint on a giottoMulti.
.net_feature_space <- function(x, param, key, given, name, dimensions_to_use,
    keep_knn, output, verbose, ...) {
    if (identical(output, "spatialNetworkObj")) {
        stop("[createNetwork] a network over a reduction or expression is ",
            "an nnNetObj", call. = FALSE)
    }
    input <- do.call(getGiotto, c(list(x, key = key), given))
    label <- .net_label(param)
    dots <- list(...)
    feats_to_use <- dots$feats_to_use
    dots$feats_to_use <- NULL
    if (inherits(input, "dimObj")) {
        cols <- .net_dims(colnames(input[]), dimensions_to_use,
            default = seq_len(10L))
        dims <- match(cols, colnames(input[]))
        coords <- input[][, dims, drop = FALSE]
        source <- input@reduction_method
        nn_input <- do.call(.nn_input_record, c(list(
            dim_reduction_to_use = source, dim_reduction_name = objName(input),
            dimensions_to_use = dims, n_obs = nrow(coords),
            k = param$k %||% NA_integer_, engine = param$engine,
            ef = param$ef), dots))
    } else if (inherits(input, "exprObj")) {
        m <- input[]
        if (!is.null(feats_to_use)) {
            m <- m[rownames(m) %in% feats_to_use, , drop = FALSE]
        }
        coords <- t_flex(m)
        source <- objName(input)
        nn_input <- do.call(.nn_input_record, c(list(
            expression_values = source,
            feats_to_use = if (!is.null(feats_to_use)) rownames(m),
            n_obs = nrow(coords), k = param$k %||% NA_integer_,
            engine = param$engine, ef = param$ef), dots))
    } else {
        stop("[createNetwork] a network is built from spatial locations, a ",
            "dimension reduction or an expression matrix, not ",
            class(input)[[1L]], call. = FALSE)
    }
    mk <- function(p, nn = NULL) {
        do.call(createNetwork, c(list(coords, p, node_ids = rownames(coords),
            verbose = verbose), if (!is.null(nn)) list(nn_network = nn),
            dots))
    }
    wrap <- function(net, nm, type) {
        create_nn_net_obj(name = nm, nn_type = type, network = net,
            spat_unit = spatUnit(input), feat_type = featType(input),
            provenance = prov(input), misc = list(nn_input = nn_input))
    }
    knn_name <- .kept_knn_name(name, source)
    name <- name %||% paste0(label, ".", source)
    # An sNN is a transform of a kNN, and the kNN is the expensive half: the
    # search runs once and both networks are built from it, so an embedding
    # and a partition built on them rest on one graph.
    keep <- keep_knn && output == "gobject" &&
        inherits(param, "sNNNetworkParam")
    if (keep) {
        knn <- do.call(.nn_search, c(list(coords, k = param$k,
            engine = param$engine, ef = param$ef), dots))
        # the kNN carries connectivity as the sNN does; jaccard only when it
        # was asked for, not when it is the jaccard sNN's own weight
        knn_param <- kNNNetworkParam(k = param$k,
            output = param$output, engine = param$engine, ef = param$ef,
            include_connectivity = isTRUE(param$include_connectivity),
            include_jaccard = isTRUE(param$include_jaccard) &&
                !identical(param$method, "jaccard"))
        nn <- wrap(mk(param, knn), name, label)
    } else {
        nn <- wrap(mk(param), name, label)
    }
    if (output != "gobject") return(.net_output(nn, output))
    x <- setNearestNetwork(x, nn, spat_unit = spatUnit(nn),
        feat_type = featType(nn), nn_type = label, name = name,
        verbose = verbose)
    if (keep) {
        x <- setNearestNetwork(x, wrap(mk(knn_param, knn), knn_name, "kNN"),
            spat_unit = spatUnit(nn), feat_type = featType(nn),
            nn_type = "kNN", name = knn_name, verbose = verbose)
    }
    x
}

# The form an object keeps a network in: a store in its source, written from
# the edge table without an igraph in between, or an igraph when it has no
# source. The setters decide this because only there is the object known
# (adr/0023). A store is kept as it is; the save adopts one from elsewhere.
.net_keep_as <- function(net, gsrc, type) {
    if (is.null(net) || inherits(net, "dataStore")) return(net)
    if (is.null(gsrc)) return(.net_edges_to_igraph(net))
    if (!type %in% c("kNN", "sNN")) type <- "spatial"
    if (!inherits(net, "data.frame")) {
        return(GiottoDisk::sourceWrite(gsrc, net, type = type))
    }
    GiottoDisk::sourceWrite(gsrc, data.table::as.data.table(net),
        store_type = "parquetEdgeStore", type = type,
        directed = .net_edges_directed(net))
}

# An edge table as the igraph it describes; anything else is returned as is.
.net_edges_to_igraph <- function(net) {
    if (!inherits(net, "data.frame")) return(net)
    directed <- .net_edges_directed(net)
    cols <- c("from", "to", setdiff(names(net), c("from", "to")))
    igraph::graph_from_data_frame(
        data.table::as.data.table(net)[, cols, with = FALSE],
        directed = directed)
}

# Undirected unless the table says otherwise (.finalize_network())
.net_edges_directed <- function(net) {
    isTRUE(attr(net, "directed", exact = TRUE))
}

# The kNN kept beside an sNN follows the sNN's name, so two sNNs over one
# reduction keep their own kNN instead of overwriting one `kNN.<reduction>`
.kept_knn_name <- function(name, source) {
    if (is.null(name)) return(paste0("kNN.", source))
    if (startsWith(name, "sNN")) return(sub("^sNN", "kNN", name))
    paste0("kNN.", name)
}

# The key an object-level createNetwork() refines with its name params
# (adr/0013): `key`, unless the params name another slot, in which case that
# slot's default; with no key, the default -- spatial locations for radius
# and Delaunay networks, a reduction otherwise.
.net_input_key <- function(param, key, feat_type = NULL,
    dim_reduction_to_use = NULL, dim_reduction_name = NULL,
    spat_loc_name = NULL, expression_values = NULL) {
    implied <- .key_fields(list(dim_reduction_to_use = dim_reduction_to_use,
        dim_reduction_name = dim_reduction_name,
        spat_loc_name = spat_loc_name,
        expression_values = expression_values), "createNetwork")$slot
    if (!is.null(key)) {
        key <- gkey(key)
        if (!is.null(key@slot) &&
            (is.null(implied) || identical(implied, key@slot))) {
            return(.net_slot_default(key, feat_type))
        }
    }
    spatial <- inherits(param, c("radiusNetworkParam",
        "delaunayNetworkParam"))
    slot <- implied %||%
        if (spatial) "spatial_locs" else "dimension_reduction"
    default <- .net_slot_default(gkey(slot = slot,
        reduction_method = dim_reduction_to_use), feat_type)
    if (!is.null(key) && is.null(key@slot)) .key_or_default(key, default)
    else default
}

# A key filled with its slot's default input where it names no item; what
# the key gives takes precedence.
.net_slot_default <- function(key, feat_type) {
    default <- switch(key@slot,
        spatial_locs = gkey(slot = "spatial_locs", name = "raw"),
        dimension_reduction = {
            method <- key@reduction_method %||% "pca"
            gkey(slot = "dimension_reduction", reduction = "cells",
                reduction_method = method,
                name = if (identical(feat_type, "rna") ||
                    is.null(feat_type)) {
                    method
                } else {
                    paste0(feat_type, ".", method)
                })
        },
        expression = gkey(slot = "expression", name = "normalized"),
        return(key))
    .key_over(default, .gkey_keys(key))
}


# x input is a matrix
# kNN search backend.
#
# "dbscan" is exact and single-threaded, and is the default: on small data it
# is both faster and exact, since building an HNSW index is pure overhead
# there. "hnsw" uses hnswKNN(), approximate but multithreaded and free of the
# kd-tree's degradation as dimensionality rises -- which is the dominant cost
# of createNearestNetwork() at PCA dimensionality, and why it pays off on large
# datasets. Both return the same `c("kNN", "NN")` shape, so everything
# downstream is identical.
# Shared validation for a caller-supplied kNN, used by both `.net_dt_knn()`
# and `.net_dt_snn()`.
.check_nn_network <- function(nn_network, x, k) {
    if (!inherits(nn_network, "kNN")) {
        stop(wrap_txt(errWidth = TRUE,
            "[createNetwork] `nn_network` must be a kNN object, as
            returned by dbscan::kNN() or hnswKNN()."
        ), call. = FALSE)
    }
    if (ncol(nn_network$id) < k) {
        stop(wrap_txtf(
            "[createNetwork] `nn_network` has %d neighbours per node,
            fewer than the requested k = %d.",
            ncol(nn_network$id), k
        ), call. = FALSE)
    }
    if (nrow(nn_network$id) != nrow(x)) {
        stop(wrap_txtf(
            "[createNetwork] `nn_network` covers %d nodes but `x` has %d.",
            nrow(nn_network$id), nrow(x)
        ), call. = FALSE)
    }
    invisible(TRUE)
}

.nn_search <- function(x, k, engine = c("dbscan", "hnsw"), ...) {
    engine <- match.arg(engine)
    if (identical(engine, "dbscan")) {
        # ef is hnsw-only; accepting and ignoring it here lets a caller set
        # it once and switch engines freely.
        dots <- list(...)
        dots[["ef"]] <- NULL
        return(do.call(dbscan::kNN,
            c(list(x = x, k = k, sort = TRUE), dots)))
    }
    hnswKNN(x = x, k = k, ...)
}


.net_dt_knn <- function(
        x, k = 30L, include_weight = TRUE, include_distance = TRUE,
        include_connectivity = FALSE, include_jaccard = FALSE,
        filter = FALSE,
        maximum_distance = NULL, minimum_k = 0L,
        weight_fun = function(d) 1 / (1 + d),
        engine = c("dbscan", "hnsw"),
        ef = 200,
        nn_network = NULL,
        verbose = NULL, ...) {
    # NSE vars
    from <- to <- distance <- NULL

    k <- as.integer(k)

    if (k >= nrow(x)) {
        k <- (nrow(x) - 1L)
        vmsg(.v = verbose, "k is higher than total number of cells.
        Adjusted to (total number of cells - 1)")
    }
    # distances must be calculated when a limit is set
    if (!is.null(maximum_distance)) include_distance <- TRUE

    # Same short-circuit as `.net_dt_snn()`: a caller holding a kNN passes it
    # rather than paying for the search again. `createNearestNetwork()` uses
    # this to build an sNN and its underlying kNN from one search.
    if (is.null(nn_network)) {
        nn_network <- .nn_search(x, k = k, engine = engine, ef = ef, ...)
    } else {
        .check_nn_network(nn_network, x, k)
    }

    nn_network_dt <- data.table::data.table(
        from = rep(seq_len(nrow(nn_network$id)), k),
        to = as.vector(nn_network$id)
    )

    # optional info
    if (include_distance || include_weight) {
        # Use the distances the search itself returned, on both branches.
        #
        # This previously recomputed them from the coordinate matrix whenever
        # maximum_distance was set -- an 11x penalty triggered precisely by
        # asking for a cutoff, since the recompute went one stats::dist() call
        # per edge. dbscan::kNN already returns exact euclidean distances;
        # measured max deviation from a recompute is 4e-16.
        #
        # Beyond the speed, this is the self-consistent choice: whatever metric
        # the engine searched under is the metric the cutoff now filters on. The
        # old branch could mix metrics if a non-euclidean engine were wired in.
        nn_network_dt[, "distance" := as.vector(nn_network$dist)]
    }
    if (include_weight) {
        nn_network_dt[, "weight" := weight_fun(distance)]
    }
    # before any filter: both are defined on the full kNN
    nn_network_dt <- .nn_add_adaptive_weights(nn_network_dt, nn_network,
        include_connectivity = include_connectivity,
        include_jaccard = include_jaccard
    )

    # filtering by distance and min k is done when maximum_distance is not NULL
    if (filter) {
        nn_network_dt <- .filter_network(
            networkDT = nn_network_dt,
            maximum_distance = maximum_distance,
            minimum_k = minimum_k
        )
    }

    return(nn_network_dt)
}

# x input is a matrix
# Fixed-radius neighbour network.
#
# dbscan::frNN searches only within eps, so unlike the kNN-with-a-big-k
# workaround this does not find neighbours in order to discard them. It returns
# per-node lists, which are flattened here; the result is symmetric by
# construction (if a is within eps of b then b is within eps of a), so it is
# canonicalized to one row per undirected pair.
#
# spatstat.geom::closepairs() is ~28x faster than frNN and returns flat index
# vectors directly, but spatstat.geom is not a Giotto dependency and is 2D
# only. dbscan is already a hard Imports, so frNN is what ships.
.net_dt_radius <- function(
        x, eps, minimum_k = 0L,
        include_weight = TRUE, include_distance = TRUE,
        weight_fun = function(d) 1 / (1 + d),
        verbose = NULL, ...) {
    # NSE vars
    from <- to <- distance <- NULL

    fr <- dbscan::frNN(x = x, eps = eps, sort = TRUE, ...)

    lens <- lengths(fr$id)
    dt <- data.table::data.table(
        from = rep.int(seq_along(fr$id), lens),
        to = unlist(fr$id, use.names = FALSE),
        distance = unlist(fr$dist, use.names = FALSE)
    )

    # minimum_k rescues nodes whose eps-ball is empty or sparse. frNN cannot
    # supply those neighbours -- they are outside eps by definition -- so they
    # come from a separate kNN search, run only when asked for and only wide
    # enough to cover the floor.
    if (minimum_k > 0L) {
        short <- which(lens < minimum_k)
        if (length(short) > 0L) {
            kk <- min(as.integer(minimum_k), nrow(x) - 1L)
            # Query points are rows of x, and dbscan does not know that, so it
            # returns each one's nearest neighbour as itself at distance 0.
            # Ask for one extra and drop the self-match, or the rescue is
            # silently removed again by the from != to filter below.
            nn <- dbscan::kNN(x = x, k = kk + 1L,
                query = x[short, , drop = FALSE], sort = TRUE)
            add <- data.table::data.table(
                from = rep.int(short, kk + 1L),
                to = as.vector(nn$id),
                distance = as.vector(nn$dist)
            )
            add <- add[from != to]
            # keep the kk nearest genuine neighbours per rescued node
            add <- add[, utils::head(.SD, kk), by = "from"]
            dt <- rbind(dt, add)
        }
    }

    dt <- dt[from != to]
    if (nrow(dt) > 0L) {
        # symmetric by construction -> keep one row per undirected pair
        dt <- .undirected_unique(dt)
        data.table::setorder(dt, from, to)
    }

    if (include_weight) {
        dt[, "weight" := weight_fun(distance)]
    }
    if (!include_distance) {
        dt[, "distance" := NULL]
    }
    dt[]
}


.net_dt_snn <- function(
        x, k = 30L, include_weight = TRUE, include_distance = TRUE,
        top_shared = 3L, minimum_shared = 5L,
        method = "giotto", prune = 1 / 15,
        include_connectivity = FALSE, include_jaccard = FALSE,
        weight_fun = function(d) 1 / (1 + d),
        engine = c("dbscan", "hnsw"),
        ef = 200,
        nn_network = NULL,
        verbose = NULL, ...) {
    # NSE vars
    from <- to <- shared <- distance <- NULL

    k <- as.integer(k)
    top_shared <- as.integer(top_shared)
    minimum_shared <- as.integer(minimum_shared)

    if (k >= nrow(x)) {
        k <- (nrow(x) - 1L)
        vmsg(.v = verbose, "k is higher than total number of cells.
        Adjusted to (total number of cells - 1)")
    }

    # The kNN search is the expensive half of an sNN build. A caller that
    # already has one -- from a previous createNetwork(type = "kNN"), or
    # shared with a UMAP that reuses the same neighbours -- passes it here
    # instead of paying for it twice.
    if (is.null(nn_network)) {
        nn_network <- .nn_search(x, k = k, engine = engine, ef = ef, ...)
    } else {
        .check_nn_network(nn_network, x, k)
    }

    # params saved before `method` existed carry none
    if (identical(method %null% "giotto", "jaccard")) {
        return(.net_dt_snn_jaccard(x, nn_network,
            prune = prune, weight_fun = weight_fun,
            include_weight = include_weight,
            include_distance = include_distance,
            include_connectivity = include_connectivity
        ))
    }

    snn_network <- dbscan::sNN(x = nn_network, k = k, kt = NULL)

    snn_network_dt <- data.table::data.table(
        from = rep(seq_len(nrow(snn_network$id)), k),
        to = as.vector(snn_network$id),
        shared = as.vector(snn_network$shared)
    )
    snn_network_dt <- snn_network_dt[stats::complete.cases(snn_network_dt)]

    # optional info
    if (include_distance || include_weight) {
        snn_network_dt[, "distance" := as.vector(snn_network$dist)]
    }
    if (include_weight) {
        snn_network_dt[, "weight" := weight_fun(distance)]
    }


    # rank snn. LOWER ranking means MORE shared per source
    data.table::setorder(snn_network_dt, from, -shared)
    snn_network_dt[, rank := seq_len(.N), by = from]

    # filter snn
    # keep at at least `top_shared` - 1 interactions where the ones selected
    # should have more connections than the cutoff. Also keep any interactions
    # with more shared than `minimum_shared`
    snn_network_dt <- snn_network_dt[rank <= top_shared |
        shared >= minimum_shared]

    .nn_add_adaptive_weights(snn_network_dt, nn_network,
        include_connectivity = include_connectivity,
        include_jaccard = include_jaccard
    )
}

# Jaccard sNN: every pair whose neighbour sets overlap, weighted by the
# overlap's Jaccard index and pruned below `prune`. `shared` counts the two
# cells themselves.
.net_dt_snn_jaccard <- function(x, nn_network, prune = 1 / 15,
        weight_fun = function(d) 1 / (1 + d),
        include_weight = TRUE, include_distance = TRUE,
        include_connectivity = FALSE) {
    distance <- NULL # NSE

    pairs <- .nn_jaccard(nn_network$id, prune = prune)
    dt <- data.table::data.table(
        from = pairs$from, to = pairs$to,
        shared = pairs$shared, jaccard = pairs$jaccard
    )
    if (include_distance || include_weight) {
        # pairs that are not each other's neighbours have no search distance
        dt[, "distance" := .pair_distances(x, dt$from, dt$to)]
    }
    if (include_weight) dt[, "weight" := weight_fun(distance)]
    .nn_add_adaptive_weights(dt, nn_network,
        include_connectivity = include_connectivity
    )
}


# adaptive edge weights ####
#
# Neighbourhood-scaled weights. Both need each cell's whole
# neighbourhood, which exists only while the network is built, so they are
# computed here rather than from a stored network: a pruned sNN has lost the
# neighbours they depend on. Each is its own column, next to the distance
# `weight`; clustering is told which column to weight by.
#
# Both count a cell as its own first neighbour and Giotto's `k` does not, so
# a kNN of `k` here corresponds to `k + 1` in that convention.

# Add `connectivity` and/or `jaccard` to an edge table indexed by row number,
# joined on the unordered pair. Pairs absent from either graph get 0, which
# is what they are in it.
.nn_add_adaptive_weights <- function(dt, nn_network,
        include_connectivity = FALSE, include_jaccard = FALSE) {
    if (isTRUE(include_connectivity)) {
        dt <- .nn_join_pairs(dt, .nn_connectivity(nn_network$id,
            nn_network$dist), "connectivity")
    }
    if (isTRUE(include_jaccard) && !"jaccard" %in% names(dt)) {
        dt <- .nn_join_pairs(dt, .nn_jaccard(nn_network$id), "jaccard")
    }
    dt
}

.nn_join_pairs <- function(dt, pairs, col) {
    key <- data.table::data.table(
        a = pmin(dt$from, dt$to), b = pmax(dt$from, dt$to)
    )
    hit <- pairs[key, on = c(from = "a", to = "b"), which = TRUE]
    val <- pairs[[col]][hit]
    val[is.na(val)] <- 0
    data.table::set(dt, j = col, value = val)
    dt
}

# UMAP's fuzzy neighbour graph (its fuzzy simplicial set at the default
# local_connectivity = 1 and set_op_mix_ratio = 1). Each cell's distances are shifted by its nearest
# neighbour's (`rho`) and scaled by a `sigma` chosen so its memberships sum to
# log2(k + 1); the two directions of a pair are then joined as a fuzzy union,
# a + b - ab, so the graph is symmetric. Returns one row per unordered pair.
.nn_connectivity <- function(id, dist) {
    from <- to <- w <- fwd <- NULL # NSE
    n <- nrow(id)
    k <- ncol(id)
    # umap sums over the k neighbours other than the cell itself, against a
    # target that counts it
    target <- log2(k + 1)

    pos <- dist
    pos[pos <= 0] <- NA_real_
    rho <- suppressWarnings(matrixStats::rowMins(pos, na.rm = TRUE))
    rho[!is.finite(rho)] <- 0
    shifted <- pmax(dist - rho, 0)

    # UMAP's binary search for sigma, run for every cell at once
    lo <- numeric(n)
    hi <- rep(Inf, n)
    sigma <- rep(1, n)
    open <- seq_len(n)
    for (iter in seq_len(64L)) {
        psum <- rowSums(exp(-shifted[open, , drop = FALSE] / sigma[open]))
        done <- abs(psum - target) < 1e-5
        over <- !done & psum > target
        under <- !done & !over
        o <- open[over]
        hi[o] <- sigma[o]
        sigma[o] <- (lo[o] + hi[o]) / 2
        u <- open[under]
        lo[u] <- sigma[u]
        sigma[u] <- ifelse(is.finite(hi[u]), (lo[u] + hi[u]) / 2, sigma[u] * 2)
        open <- open[!done]
        if (!length(open)) break
    }
    # floor on sigma; umap's means include the cell's own zero distance
    mean_row <- rowSums(dist) / (k + 1)
    floor_sigma <- ifelse(rho > 0, 1e-3 * mean_row, 1e-3 * sum(dist) / (n * (k + 1)))
    sigma <- pmax(sigma, floor_sigma)

    memb <- exp(-shifted / sigma)
    memb[shifted <= 0] <- 1

    dt <- data.table::data.table(
        from = rep(seq_len(n), k), to = as.vector(id), w = as.vector(memb)
    )
    dt <- dt[from != to]
    dt[, fwd := from < to]
    dt <- dt[, list(
        ab = sum(w[fwd]), ba = sum(w[!fwd])
    ), by = list(a = pmin(from, to), b = pmax(from, to))]
    data.table::data.table(
        from = dt$a, to = dt$b, connectivity = dt$ab + dt$ba - dt$ab * dt$ba
    )
}

# Shared-neighbour overlap: |N(a) & N(b)| / |N(a) | N(b)|, each
# neighbour set including the cell itself. Every overlapping pair, one row
# per unordered pair, kept at `prune` or above. A sparse product of the
# membership matrix with itself, in blocks of columns to bound memory.
.nn_jaccard <- function(id, prune = 0, chunk = NULL) {
    n <- nrow(id)
    k1 <- ncol(id) + 1L
    member <- Matrix::sparseMatrix(
        i = rep(seq_len(n), k1), j = c(seq_len(n), as.vector(id)),
        x = 1, dims = c(n, n)
    )
    # a neighbour listed twice is still one member
    member@x[] <- 1
    member_t <- Matrix::t(member)
    if (is.null(chunk)) chunk <- max(256L, floor(4e6 / k1^2))
    out <- list()
    for (s in seq(1L, n, by = chunk)) {
        cols <- s:min(s + chunk - 1L, n)
        shared <- member %*% member_t[, cols, drop = FALSE]
        b <- rep.int(cols, diff(shared@p))
        a <- shared@i + 1L
        jac <- shared@x / (2 * k1 - shared@x)
        keep <- a < b & jac >= prune
        out[[length(out) + 1L]] <- data.table::data.table(
            from = a[keep], to = b[keep], shared = shared@x[keep],
            jaccard = jac[keep]
        )
    }
    data.table::rbindlist(out)
}

# Euclidean distances of row pairs, in batches: one pass over all pairs
# would hold two (pairs x dims) matrices at once.
.pair_distances <- function(x, from, to, batch = 1e6) {
    out <- numeric(length(from))
    for (s in seq(1L, length(from), by = batch)) {
        r <- s:min(s + batch - 1L, length(from))
        out[r] <- edge_distances(x, data.table::data.table(
            from = from[r], to = to[r]
        ))
    }
    out
}

.net_dt_del_geometry <- function(
        x, include_weight = TRUE, options = "Pp", maximum_distance = "auto",
        minimum_k = 0L, weight_fun = function(d) 1 / d,
        ...) {
    # data.table variables
    from <- to <- distance <- NULL

    delaunay_simplex_mat <- geometry::delaunayn(
        p = x, options = options, ...
    )

    geometry_obj <- list("delaunay_simplex_mat" = delaunay_simplex_mat)

    # expand each simplex into its (d+1 choose 2) edges
    edge_combs <- combn(x = ncol(delaunay_simplex_mat), m = 2L)
    from_idx <- as.vector(delaunay_simplex_mat[, edge_combs[1L, ]])
    to_idx <- as.vector(delaunay_simplex_mat[, edge_combs[2L, ]])

    # canonicalize as undirected pairs (from < to), then dedupe
    swap <- from_idx > to_idx
    tmp <- from_idx[swap]
    from_idx[swap] <- to_idx[swap]
    to_idx[swap] <- tmp
    delaunay_network_dt <- unique(data.table::data.table(
        from = from_idx, to = to_idx
    ))
    data.table::setorder(delaunay_network_dt, from, to)

    # needed for filtering
    delaunay_network_dt[, "distance" := edge_distances(x, .SD),
        .SDcols = c("from", "to")
    ]

    # optional cols
    if (include_weight) {
        delaunay_network_dt[, "weight" := weight_fun(distance)]
    }

    delaunay_network_dt <- .filter_network(
        networkDT = delaunay_network_dt,
        maximum_distance = maximum_distance,
        minimum_k = minimum_k
    )

    out_object <- list(
        "geometry_obj" = geometry_obj,
        "delaunay_network_DT" = delaunay_network_dt
    )
    return(out_object)
}

.net_dt_del_rtriangle <- function(
        x, include_weight = TRUE, maximum_distance = "auto", minimum_k = 0L,
        Y = TRUE, j = TRUE, S = 0, weight_fun = function(d) 1 / d,
        ...) {
    # NSE vars
    from <- to <- distance <- NULL

    package_check("RTriangle", repository = "CRAN:RTriangle")

    rtriangle_obj <- RTriangle::triangulate(
        RTriangle::pslg(x),
        Y = Y, j = j, S = S,
        ...
    )

    delaunay_network_dt <- data.table::data.table(
        from = rtriangle_obj$E[, 1],
        to = rtriangle_obj$E[, 2]
    )

    data.table::setorder(delaunay_network_dt, from, to)

    # needed for filtering
    delaunay_network_dt[, "distance" := edge_distances(x, .SD),
        .SDcols = c("from", "to")
    ]

    # optional cols
    if (include_weight) {
        delaunay_network_dt[, "weight" := weight_fun(distance)]
    }

    delaunay_network_dt <- .filter_network(
        networkDT = delaunay_network_dt,
        maximum_distance = maximum_distance,
        minimum_k = minimum_k
    )

    out_object <- list(
        "RTriangle_obj" = rtriangle_obj,
        "delaunay_network_DT" = delaunay_network_dt
    )
    return(out_object)
}

.net_dt_del_deldir <- function(
        x, include_weight = TRUE, maximum_distance = "auto", minimum_k = 0L,
        weight_fun = function(d) 1 / d,
        ...) {
    # NSE variables
    from <- to <- distance <- NULL

    if (ncol(x) > 2L) {
        .gstop("\'deldir\' delaunay method only applies to 2D data.
            use method \'geometry\' instead")
    }

    package_check("deldir", repository = "CRAN:deldir")
    deldir_obj <- deldir::deldir(x = x, ...)

    delaunay_network_dt <- data.table::data.table(
        from = deldir_obj$delsgs$ind1,
        to = deldir_obj$delsgs$ind2
    )

    data.table::setorder(delaunay_network_dt, from, to)

    delaunay_network_dt[, "distance" := edge_distances(x, .SD),
        .SDcols = c("from", "to")
    ]

    # optional cols
    if (include_weight) {
        delaunay_network_dt[, "weight" := weight_fun(distance)]
    }

    delaunay_network_dt <- .filter_network(
        networkDT = delaunay_network_dt,
        maximum_distance = maximum_distance,
        minimum_k = minimum_k
    )

    out_object <- list(
        "deldir_obj" = deldir_obj,
        "delaunay_network_DT" = delaunay_network_dt
    )
    return(out_object)
}



# distances calculation ####

#' @name edge_distances
#' @title Calculate network edge euclidean distances
#' @param x matrix of nodes info with coords. Rows should be samples, Cols
#' should be variables
#' @param y network data.table with `from` and `to` cols. Usually integer
#' indices matching the rows of x.
#' @param x_node_ids if y is indexed by character in from and to cols, then the
#' node IDs that apply to the coords in x must be supplied as a character vector
#' @returns numeric
#' @examples
#' m <- matrix(c(0, 0, 0, 1, 1, 1, 3, 2, 4), byrow = TRUE, nrow = 3)
#' edges <- data.table::data.table(
#'     from = c(1, 1),
#'     to = c(2, 3)
#' )
#'
#' edge_distances(m, edges)
#' @export
edge_distances <- function(x, y, x_node_ids = NULL) {
    checkmate::assert_matrix(x)
    checkmate::assert_data_table(y)
    y <- .edge_int_index(y, x_node_ids)

    # One vectorized pass over the endpoint rows. This replaced a general
    # stats::dist() path that supported any method but made one dist() call per
    # edge -- measured 556x slower. Euclidean is the only metric this has ever
    # been asked for; a non-euclidean caller would reintroduce the general
    # form rather than find it waiting.
    #
    # Index into the original coordinates rather than reusing any coordinates
    # a triangulation backend hands back: deldir's delsgs$x1/y1/x2/y2 are
    # precision-reduced by its Fortran core and give distances differing by up
    # to ~1e-6, which would shift maximum_distance filtering at the margin.
    sqrt(rowSums(
        (x[y$from, , drop = FALSE] - x[y$to, , drop = FALSE])^2
    ))
}


# Resolve a network table's from/to to integer row indices of the coord matrix,
# so the character-index handling has one implementation.
#' @keywords internal
#' @noRd
.edge_int_index <- function(y, x_node_ids = NULL) {
    # NSE vars
    from <- to <- NULL

    if (y[, is.character(from) && is.character(to)]) {
        if (is.null(x_node_ids)) {
            .gstop("y is indexed by node ID.
            Node IDs for x must be provided as a vector to 'x_node_ids'")
        }
        y <- data.table::copy(y)
        y[, from := match(from, x_node_ids)]
        y[, to := match(to, x_node_ids)]
    }
    y
}



# original implementations ####


#' @title createNearestNetwork
#' @name createNearestNetwork
#' @description create a nearest neighbour (NN) network
#' @inheritParams data_access_params
#' @param type sNN or kNN
#' @param dim_reduction_to_use dimension reduction method to use
#' @param dim_reduction_name name of dimension reduction set to use
#' @param dimensions_to_use number of dimensions to use as input
#' @param name arbitrary name for NN network. Defaults to
#' \[type\].\[dim_reduction_to_use\]
#' @param feats_to_use if dim_reduction_to_use = NULL, which genes to use
#' @param expression_values expression values to use
#' @param return_gobject `r lifecycle::badge("deprecated")` use `output`
#' @param output `"gobject"` (default) writes the network into the object and
#'   returns the object; `"nnNetObj"`, `"igraph"` or `"data.table"` returns
#'   the network instead
#' @param k number of k neighbors to use
#' @param minimum_shared minimum shared neighbors
#' @param top_shared keep at ...
#' @param engine character. kNN search backend. `"dbscan"` (default) is exact
#'   and single-threaded, and is the better choice on small data where it is
#'   also faster. `"hnsw"` uses an approximate HNSW index via [hnswKNN()] --
#'   multithreaded and free of the kd-tree's degradation at PCA
#'   dimensionality, which is what makes it worth reaching for on large
#'   datasets. On 158,662 cells at `k = 30` it reproduced 99.995% of the exact
#'   network's undirected edges in 11.8s against 79.9s. Requires
#'   \pkg{RcppHNSW}. An `"auto"` setting that picks by dataset size is planned.
#' @param ef integer. `"hnsw"` only, ignored otherwise. Search beam width,
#'   default 200 -- the recall/speed dial. Higher values search more of the
#'   graph, moving the result closer to the exact `"dbscan"` answer at the cost
#'   of query time.
#' @param snn_method,snn_prune for `type = "sNN"`, which pairs become
#'   edges: `"giotto"` (default) or `"jaccard"`, pruned below
#'   `snn_prune`. See `method` and `prune` in [sNNNetworkParam()].
#' @param include_connectivity logical. Add a `connectivity` column (UMAP's
#'   fuzzy neighbour graph) to the network and to the kNN kept with an sNN.
#'   See *Edge weights* in [createNetwork()].
#' @param include_jaccard logical. Add a `jaccard` column (neighbour-set
#'   overlap). `NULL` (default): `TRUE` for `snn_method = "jaccard"`,
#'   else `FALSE`. See *Edge weights* in [createNetwork()].
#' @param keep_knn logical. For `type = "sNN"`, also store the kNN the sNN
#'   was built from, under `kNN.<dim_reduction_to_use>`, or for a named sNN
#'   under its name with `sNN` changed to `kNN` (`kNN.` prefixed if it has
#'   no `sNN`). Default `TRUE`. An
#'   sNN is a transform of a kNN and the kNN is the expensive half; keeping it
#'   costs one more edge table and lets anything else that needs the same
#'   neighbourhood -- `runUMAP()`, in particular -- use that graph instead of
#'   repeating an identical search. Only applies to the dimension-reduction
#'   path.
#' @param verbose be verbose
#' @param ... additional parameters for kNN and sNN functions from dbscan
#' @returns giotto object with updated NN network
#' @details This function creates a k-nearest neighbour (kNN) or shared
#' nearest neighbour (sNN) network based on the provided dimension reduction
#' space. To run it directly on the gene expression matrix
#' set \emph{dim_reduction_to_use = NULL}.
#'
#' See also \code{\link[dbscan]{kNN}} and \code{\link[dbscan]{sNN}} for more
#' information about how the networks are created.
#'
#' Output for kNN:
#'   * **from:** cell_ID for source cell
#'   * **to:** cell_ID for target cell
#'   * **distance:** distance between cells
#'   * **weight:** \eqn{1/(1 + distance)}
#'
#' Output for sNN:
#'   * **from:** cell_ID for source cell
#'   * **to:** cell_ID for target cell
#'   * **distance:** distance between cells
#'   * **weight:** \eqn{1/(1 + distance)}
#'   * **shared:** number of shared neighbours
#'   * **rank:** ranking of pairwise cell neighbours
#'
#' Either can also carry **connectivity** and **jaccard**
#' (`include_connectivity`, `include_jaccard`).
#'
#' For sNN networks two additional parameters can be set:
#'   * **minimum_shared:** minimum number of shared neighbours needed
#'   * **top_shared:** keep this number of the top shared neighbours,
#'   irrespective of minimum_shared setting
#'
#' @section Recorded inputs:
#' A stored network records the matrix it was searched on in
#' `@misc$nn_input`, so a later step can check that a graph it reuses was
#' built from the same input. The name alone cannot say: `kNN.pca` is built
#' from *some* PCA, with *some* dimensions. The record holds:
#'   * **dim_reduction_to_use**, **dim_reduction_name:** the reduction
#'   searched, or `NULL` when the network was built from expression values.
#'   * **dimensions_to_use:** the dimensions actually used, after dropping
#'   any the reduction does not have.
#'   * **expression_values**, **feats_to_use:** set instead when
#'   `dim_reduction_to_use = NULL`. `feats_to_use` is the features used, or
#'   `NULL` for all of them.
#'   * **k:** neighbours searched per cell, after capping at the number of
#'   cells minus one.
#'   * **engine**, **ef**, **distance:** the search backend; `ef` is `NULL`
#'   unless `engine = "hnsw"`.
#'
#' Under `keep_knn = TRUE` the kNN stored alongside an sNN carries the same
#' record, since both come from one search. Networks created before the
#' record existed have no `nn_input`.
#'
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' createNearestNetwork(g)
#' @export
createNearestNetwork <- function(
        gobject,
        spat_unit = NULL,
        feat_type = NULL,
        type = c("sNN", "kNN"),
        dim_reduction_to_use = "pca",
        dim_reduction_name = NULL,
        dimensions_to_use = seq_len(10),
        feats_to_use = NULL,
        expression_values = c("normalized", "scaled", "custom"),
        name = NULL,
        return_gobject = deprecated(),
        output = c("gobject", "nnNetObj", "igraph", "data.table"),
        k = 30,
        minimum_shared = 5,
        top_shared = 3,
        engine = c("dbscan", "hnsw"),
        ef = 200,
        snn_method = c("giotto", "jaccard"),
        snn_prune = 1 / 15,
        include_connectivity = FALSE,
        include_jaccard = NULL,
        keep_knn = TRUE,
        verbose = TRUE,
        ...) {
    # argument mapping over createNetwork(<gAny>), which builds and writes
    type <- match.arg(type, c("sNN", "kNN"))
    engine <- match.arg(engine)
    snn_method <- match.arg(snn_method)
    output <- .wrapper_output(return_gobject, output, "createNearestNetwork",
        choices = c("gobject", "nnNetObj", "igraph", "data.table"),
        returned = "igraph")

    param <- if (type == "kNN") {
        kNNNetworkParam(k = k, engine = engine, ef = ef,
            include_connectivity = include_connectivity,
            include_jaccard = isTRUE(include_jaccard))
    } else {
        sNNNetworkParam(k = k,
            minimum_shared = minimum_shared, top_shared = top_shared,
            method = snn_method, prune = snn_prune,
            include_connectivity = include_connectivity,
            include_jaccard = include_jaccard,
            engine = engine, ef = ef)
    }
    # a reduction, or with none the legacy expression input
    key <- if (!is.null(dim_reduction_to_use)) {
        gkey(slot = "dimension_reduction", reduction = "cells",
            reduction_method = dim_reduction_to_use, name = dim_reduction_name)
    } else {
        expression_values <- match.arg(expression_values,
            unique(c("normalized", "scaled", "custom", expression_values)))
        gkey(slot = "expression", name = expression_values)
    }
    res <- .no_history(createNetwork(gobject, param, key = key,
        spat_unit = spat_unit, feat_type = feat_type, name = name,
        dimensions_to_use = dimensions_to_use %||% "all",
        keep_knn = keep_knn && type == "sNN", feats_to_use = feats_to_use,
        output = output, verbose = verbose, ...))
    if (output != "gobject") return(res)
    recordGiottoStep(res, description = "_nn_network")
}

# What `createNearestNetwork()` searched, stored on the network as
# `@misc$nn_input` (see its "Recorded inputs" section). `...` is the dots the
# search received, read only for hnsw's `distance`; dbscan::kNN() is always
# euclidean.
.nn_input_record <- function(dim_reduction_to_use = NULL,
        dim_reduction_name = NULL, dimensions_to_use = NULL,
        expression_values = NULL, feats_to_use = NULL,
        n_obs, k, engine, ef, ...) {
    distance <- "euclidean"
    if (identical(engine, "hnsw")) {
        distance <- match.arg(list(...)[["distance"]] %null% "euclidean",
            eval(formals(hnswKNN)$distance))
    }
    list(
        dim_reduction_to_use = dim_reduction_to_use,
        dim_reduction_name = dim_reduction_name,
        dimensions_to_use = if (!is.null(dimensions_to_use)) {
            as.integer(dimensions_to_use)
        },
        expression_values = expression_values,
        feats_to_use = feats_to_use,
        k = min(as.integer(k), as.integer(n_obs) - 1L),
        engine = engine,
        ef = if (identical(engine, "hnsw")) ef,
        distance = distance
    )
}




#' @title addNetworkLayout
#' @name addNetworkLayout
#' @description Add a network layout for a selected nearest neighbor network
#' @param gobject giotto object
#' @param spat_unit spatial unit
#' @param feat_type feature type
#' @param nn_network_to_use kNN or sNN
#' @param network_name name of NN network to be used
#' @param layout_type layout algorithm to use
#' @param options_list list of options for selected layout
#' @param layout_name name for layout
#' @param return_gobject boolean: return giotto object (default = TRUE)
#' @returns giotto object with updated layout for selected NN network
#' @details This function creates layout coordinates based on the provided
#' kNN or sNN.
#' Currently only the force-directed graph layout "drl",
#' see \code{\link[igraph]{layout_with_drl}}, is implemented.
#' This provides an alternative to tSNE or UMAP based visualizations.
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' addNetworkLayout(g)
#' @export
addNetworkLayout <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    nn_network_to_use = "sNN",
    network_name = "sNN.pca",
    layout_type = c("drl"),
    options_list = NULL,
    layout_name = "layout",
    return_gobject = TRUE) {
    ## checks
    if (is.null(nn_network_to_use) | is.null(network_name)) {
        stop("\n first create a nearest network \n")
    }

    # Set feat_type and spat_unit
    spat_unit <- set_default_spat_unit(
        gobject = gobject,
        spat_unit = spat_unit
    )
    feat_type <- set_default_feat_type(
        gobject = gobject,
        spat_unit = spat_unit,
        feat_type = feat_type
    )

    ig_object <- getNearestNetwork(
        gobject = gobject,
        spat_unit = spat_unit,
        nn_type = nn_network_to_use,
        name = network_name, output = "igraph"
    )

    # ig_object = gobject@nn_network[[spat_unit]][[nn_network_to_use
    # ]][[network_name]][['igraph']]

    layout_type <- match.arg(arg = layout_type, c("drl"))

    if (layout_type == "drl") {
        if (is.null(options_list)) {
            layout_options <- igraph::drl_defaults$default
        } else {
            layout_options <- options_list
        }
        layout_coord <- igraph::layout_with_drl(
            graph = ig_object,
            options = layout_options
        )
    }


    if (return_gobject == TRUE) {
        nn_names <- names(gobject@nn_network[[spat_unit]][[nn_network_to_use]])
        if (layout_name %in% nn_names) {
            wrap_msg(layout_name, " has already been used, will be overwritten")
        }

        gobject@nn_network[[spat_unit]][[
            nn_network_to_use
        ]][[network_name]][["layout"]] <- layout_coord

        ## update parameters used ##
        gobject <- recordGiottoStep(gobject,
            description = "_nn_network_layout"
        )
        return(gobject)
    } else {
        return(layout_coord)
    }
}


#' @title nnDT_to_kNN
#' @name nnDT_to_kNN
#' @description Convert a nearest network data.table to a kNN object
#' @param nnDT nearest neighbor network in data.table format
#' @keywords internal
#' @returns kNN object
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#' g_nn <- getNearestNetwork(g, output = "data.table", name = "custom_NN")
#'
#' nnDT_to_kNN(g_nn)
#' @export
nnDT_to_kNN <- function(nnDT) {
    # data.table variable
    from <- NULL

    k <- unique(table(nnDT$from))

    if (length(k) > 1) {
        stop("\n k is not the same for all cells \n")
    }

    nnDT[, rank := seq_len(.N), by = from]

    # distance matrix
    dist_prep <- data.table::dcast.data.table(
        nnDT,
        formula = from ~ rank, value.var = "distance"
    )
    dist_prep[, from := NULL]
    dist_matrix <- as.matrix(dist_prep)

    # id matrix
    id_prep <- data.table::dcast.data.table(
        nnDT,
        formula = from ~ rank, value.var = "to"
    )
    id_prep[, from := NULL]
    id_matrix <- as.matrix(id_prep)

    return(structure(
        list(
            dist = dist_matrix,
            id = id_matrix,
            k = k,
            sort = TRUE
        ),
        class = c("kNN", "NN")
    ))
}
