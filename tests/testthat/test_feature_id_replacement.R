test_that("point feature IDs and derived state stay in sync", {
    points <- terra::vect(
        data.frame(x = 1:3, y = 3:1, feat_ID = c("a", "b", "a")),
        geom = c("x", "y")
    )
    obj <- methods::new("giottoPoints", spatVector = points)
    obj@networks <- list(existing = TRUE)

    featIDs(obj) <- c(first = "a", second = "b", third = "a")
    expect_named(obj@networks, "existing")
    expect_warning(featIDs(obj, old = c("a", "b")) <- c("b", "a"),
                   "Dropping feature networks")
    expect_null(obj@networks)
    expect_identical(featIDs(obj, uniques = FALSE), c("b", "a", "b"))
    expect_identical(featIDs(obj), featIDs(obj, use_cache = FALSE))
    featIDs(obj) <- c("x", "y", "z")
    expect_identical(featIDs(obj), c("x", "y", "z"))
    expect_error(featIDs(obj, old = "missing") <- "other")
})
