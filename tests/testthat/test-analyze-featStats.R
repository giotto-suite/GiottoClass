test_that("grouped featStats adds sum3 and sum4 only when asked", {
    set.seed(3)
    d <- matrix(rpois(20 * 30, 2) * runif(20 * 30), 20, 30,
        dimnames = list(paste0("f", 1:20), paste0("c", 1:30)))
    s <- Matrix::rsparsematrix(20, 30, 0.3)
    dimnames(s) <- dimnames(d)
    grp <- stats::setNames(rep(c("a", "b"), length.out = 30), colnames(d))
    p <- new("featStatsParam", param = list(detection_threshold = 0))
    for (x in list(d, s)) {
        def <- analyzeData(x, p, groups = grp)
        expect_false(any(c("sum3", "sum4") %in% names(def)))

        hi <- analyzeData(x, p, groups = grp, stats = c("sum", "sum3", "sum4"))
        xm <- as.matrix(x)
        for (k in c("a", "b")) {
            sub <- xm[, grp == k, drop = FALSE]
            r <- hi[hi$group == k, ]
            expect_equal(r$sum3, unname(rowSums(sub^3)))
            expect_equal(r$sum4, unname(rowSums(sub^4)))
            expect_equal(r$total_expr, unname(rowSums(sub)))
        }
    }
})

test_that("one group over all cells gives the moments of every cell", {
    set.seed(4)
    x <- matrix(rnorm(5 * 50), 5, 50, dimnames = list(paste0("f", 1:5), paste0("c", 1:50)))
    p <- new("featStatsParam", param = list())
    all <- stats::setNames(rep("all", 50), colnames(x))
    r <- analyzeData(x, p, groups = all, stats = c("sum", "sumsq", "sum3", "sum4"))
    n <- 50
    mu <- r$total_expr / n
    m4 <- (r$sum4 - 4 * mu * r$sum3 + 6 * mu^2 * r$sumsq - 3 * n * mu^4) / n
    expect_equal(m4, unname(apply(x, 1, function(v) mean((v - mean(v))^4))))
})

test_that("unknown accumulators are rejected", {
    x <- matrix(1:6, 2, dimnames = list(c("a", "b"), c("x", "y", "z")))
    p <- new("featStatsParam", param = list())
    expect_error(analyzeData(x, p, groups = c(x = 1, y = 1, z = 2), stats = "sum5"))
})
