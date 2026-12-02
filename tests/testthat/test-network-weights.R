options("giotto.use_conda" = FALSE)

set.seed(11)
X <- rbind(matrix(rnorm(450), 150), matrix(rnorm(450, 3), 150))
rownames(X) <- sprintf("c%03d", seq_len(nrow(X)))
k <- 10L
nn <- dbscan::kNN(X, k = k, sort = TRUE)

# neighbour sets counting the cell itself
members <- lapply(seq_len(nrow(X)), function(i) c(i, nn$id[i, ]))
jaccard_of <- function(a, b) {
    s <- length(intersect(members[[a]], members[[b]]))
    s / (2 * (k + 1) - s)
}
pair_key <- function(a, b) paste(pmin(a, b), pmax(a, b))


test_that("connectivity is UMAP's fuzzy union", {
    # sigma solved per cell with uniroot, not the builder's bisection
    memb <- t(vapply(seq_len(nrow(X)), function(i) {
        d <- nn$dist[i, ]
        rho <- min(d[d > 0])
        f <- function(s) sum(exp(-pmax(d - rho, 0) / s)) - log2(k + 1)
        s <- stats::uniroot(f, c(1e-8, 1e3), tol = 1e-12)$root
        exp(-pmax(d - rho, 0) / s)
    }, numeric(k)))
    w <- data.frame(from = rep(seq_len(nrow(X)), k), to = as.vector(nn$id),
        w = as.vector(memb))
    fwd <- w$from < w$to
    a <- tapply(w$w[fwd], pair_key(w$from, w$to)[fwd], sum)
    b <- tapply(w$w[!fwd], pair_key(w$from, w$to)[!fwd], sum)
    keys <- union(names(a), names(b))
    av <- as.vector(a[keys])
    bv <- as.vector(b[keys])
    av[is.na(av)] <- 0
    bv[is.na(bv)] <- 0
    want <- stats::setNames(av + bv - av * bv, keys)

    got <- .nn_connectivity(nn$id, nn$dist)
    expect_true(all(got$from < got$to))
    expect_setequal(pair_key(got$from, got$to), keys)
    expect_equal(got$connectivity, unname(want[pair_key(got$from, got$to)]),
        tolerance = 1e-4)
    # each cell's nearest neighbour is a full member
    nearest <- pair_key(seq_len(nrow(X)), nn$id[, 1L])
    expect_equal(unname(want[nearest]), rep(1, nrow(X)))
})

test_that("jaccard is the overlap of neighbour sets including the cell", {
    got <- .nn_jaccard(nn$id, chunk = 37L)
    expect_true(all(got$from < got$to))
    want <- mapply(jaccard_of, got$from, got$to)
    expect_equal(got$jaccard, want)
    # every overlapping pair is found, not only neighbours
    n_overlap <- sum(vapply(seq_len(nrow(X) - 1L), function(a) {
        sum(vapply((a + 1L):nrow(X), function(b) {
            length(intersect(members[[a]], members[[b]])) > 0L
        }, logical(1L)))
    }, integer(1L)))
    expect_identical(nrow(got), n_overlap)
})

test_that("default networks keep their columns", {
    expect_named(createNetwork(X, kNNNetworkParam(k = k,
        output = "data.table")), c("from", "to", "weight", "distance"))
    expect_named(createNetwork(X, sNNNetworkParam(k = k,
        output = "data.table")), c("from", "to", "weight", "distance",
        "shared"))
})

test_that("kNN and Giotto sNN carry connectivity and jaccard on request", {
    knn <- createNetwork(X, kNNNetworkParam(k = k, output = "data.table",
        include_connectivity = TRUE, include_jaccard = TRUE))
    expect_named(knn, c("from", "to", "weight", "distance", "connectivity",
        "jaccard"))
    i <- match(knn$from, rownames(X))
    j <- match(knn$to, rownames(X))
    expect_equal(knn$jaccard, mapply(jaccard_of, i, j))
    conn <- .nn_connectivity(nn$id, nn$dist)
    expect_equal(knn$connectivity,
        conn$connectivity[match(pair_key(i, j), pair_key(conn$from, conn$to))])

    snn <- createNetwork(X, sNNNetworkParam(k = k, output = "data.table",
        include_connectivity = TRUE, include_jaccard = TRUE))
    expect_named(snn, c("from", "to", "weight", "distance", "shared",
        "connectivity", "jaccard"))
    i <- match(snn$from, rownames(X))
    j <- match(snn$to, rownames(X))
    expect_equal(snn$jaccard, mapply(jaccard_of, i, j))
})

test_that("a Jaccard sNN links overlapping pairs above prune", {
    snn <- createNetwork(X, sNNNetworkParam(k = k, method = "jaccard",
        output = "data.table"))
    expect_named(snn, c("from", "to", "weight", "distance", "shared",
        "jaccard"))
    all_pairs <- .nn_jaccard(nn$id)
    expect_identical(nrow(snn), sum(all_pairs$jaccard >= 1 / 15))
    expect_gte(min(snn$jaccard), 1 / 15)
    i <- match(snn$from, rownames(X))
    j <- match(snn$to, rownames(X))
    expect_equal(snn$distance, unname(sqrt(rowSums((X[i, ] - X[j, ])^2))))
    expect_equal(snn$weight, 1 / (1 + snn$distance))

    loose <- createNetwork(X, sNNNetworkParam(k = k, method = "jaccard",
        prune = 0, include_jaccard = FALSE, output = "data.table"))
    expect_identical(nrow(loose), nrow(all_pairs))
    expect_false("jaccard" %in% names(loose))
})

test_that("createNearestNetwork() passes the weights to both networks", {
    g <- GiottoData::loadGiottoMini("visium")
    g <- createNearestNetwork(g, k = 10, include_connectivity = TRUE,
        snn_method = "jaccard", verbose = FALSE)
    snn <- getNearestNetwork(g, nn_type = "sNN", name = "sNN.pca",
        output = "igraph")
    knn <- getNearestNetwork(g, nn_type = "kNN", name = "kNN.pca",
        output = "igraph")
    expect_true(all(c("connectivity", "jaccard") %in%
        igraph::edge_attr_names(snn)))
    expect_true("connectivity" %in% igraph::edge_attr_names(knn))
    expect_false("jaccard" %in% igraph::edge_attr_names(knn))
})
