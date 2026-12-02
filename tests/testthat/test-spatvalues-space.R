test_that("spatValues rejects coordinate spaces for direct and keyed calls", {
    ids <- c("c1", "c2", "c3")
    expression <- matrix(1, nrow = 2, ncol = 3,
        dimnames = list(c("f1", "f2"), ids))
    locations <- data.frame(sdimx = 1:3, sdimy = 4:6, cell_ID = ids)
    g <- createGiottoObject(expression = expression, spatial_locs = locations,
        verbose = FALSE)
    g <- rescale(g, fx = 2, fy = 2, x0 = 0, y0 = 0, space = "scaled2x")

    native <- spatValues(g, feats = c("sdimx", "sdimy"), slot = "spatial_locs")
    expect_equal(native$sdimx, locations$sdimx)
    expect_equal(native$sdimy, locations$sdimy)
    expect_equal(spatValues(g, feats = c("sdimx", "sdimy"),
        slot = "spatial_locs", space = NULL), native)
    transformed <- getSpatialLocations(g, space = "scaled2x", output = "data.table")
    expect_equal(transformed$sdimx, 2 * native$sdimx)
    expect_equal(transformed$sdimy, 2 * native$sdimy)

    g <- subset(g, sdimx > 1, view = "selected")
    view_values <- spatValues(g, feats = "sdimx", slot = "spatial_locs", view = "selected")
    expect_equal(view_values$sdimx, c(2, 3))

    key <- svkey(feats = "sdimx", slot = "spatial_locs")
    expect_error(spatValues(g, feats = "sdimx", space = "scaled2x"),
        "getSpatialLocations")
    expect_error(spatValues(g, svkey = key, space = "scaled2x"),
        "getSpatialLocations")
    expect_error(spatValues(g, svkey = list(key), space = "scaled2x"),
        "getSpatialLocations")
})
