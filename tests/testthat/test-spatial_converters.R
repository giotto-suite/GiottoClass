# raster is needed for sp converter
if (!requireNamespace("raster", quietly = TRUE)) {
    install.packages("raster")
}

library(checkmate)

# create dummy data
points_dt <- data.table::data.table(
    feat_ID = letters[1:10],
    x = 1:10,
    y = 1:10
)

terra_gpoints <- createGiottoPoints(points_dt)
terra_gpolys <- GiottoData::loadSubObjectMini("giottoPolygon")[1:20]

# drop = TRUE is expected as default for each of these

# convert from terra ####
test_that("terra to sf works", {
    sf_out <- as.sf(terra_gpoints)
    expect_class(sf_out, "sf")

    gpoints_out <- as.sf(terra_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "sf")

    gpoly_out <- suppressWarnings(as.sf(terra_gpolys))
    expect_class(gpoly_out, "sf")
    # a giottoPolygon stores WKB: no conversion in place
    expect_error(as.sf(terra_gpolys, drop = FALSE), "stores WKB")
})

test_that("terra to sp works", {
    sp_out <- as.sp(terra_gpoints)
    expect_class(sp_out, "Spatial")

    gpoints_out <- as.sp(terra_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "Spatial")

    # will usually warn about few vertices in the overlaps
    gpoly_out <- suppressWarnings(as.sp(terra_gpolys))
    expect_class(gpoly_out, "Spatial")
    # a giottoPolygon stores WKB: no conversion in place
    expect_error(as.sp(terra_gpolys, drop = FALSE), "stores WKB")
})

test_that("terra to stars works", {
    stars_out <- as.stars(terra_gpoints)
    expect_class(stars_out, "stars")

    gpoints_out <- as.stars(terra_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "stars")

    gpoly_out <- suppressWarnings(as.stars(terra_gpolys))
    expect_class(gpoly_out, "stars")
    # a giottoPolygon stores WKB: no conversion in place
    expect_error(as.stars(terra_gpolys, drop = FALSE), "stores WKB")
})


# convert from sf ####
sf_gpoints <- as.sf(terra_gpoints, drop = FALSE)
sf_polys <- suppressWarnings(as.sf(terra_gpolys))

test_that("sf to terra works", {
    sf_out <- as.terra(sf_gpoints)
    expect_class(sf_out, "SpatVector")

    gpoints_out <- as.terra(sf_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "SpatVector")

    gpoly_out <- suppressWarnings(as.terra(sf_polys))
    expect_class(gpoly_out, "SpatVector")
})

test_that("sf to sp works", {
    sp_out <- as.sp(sf_gpoints)
    expect_class(sp_out, "Spatial")

    gpoints_out <- as.sp(sf_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "Spatial")

    gpoly_out <- suppressWarnings(as.sp(sf_polys))
    expect_class(gpoly_out, "Spatial")
})

test_that("sf to stars works", {
    stars_out <- as.stars(sf_gpoints)
    expect_class(stars_out, "stars")

    gpoints_out <- as.stars(sf_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "stars")

    gpoly_out <- suppressWarnings(as.stars(sf_polys))
    expect_class(gpoly_out, "stars")
})

# convert from stars ####
stars_gpoints <- as.stars(terra_gpoints, drop = FALSE)
stars_polys <- suppressWarnings(as.stars(terra_gpolys))

test_that("stars to sf works", {
    sf_out <- as.sf(stars_gpoints)
    expect_class(sf_out, "sf")

    gpoints_out <- as.sf(stars_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "sf")

    gpoly_out <- suppressWarnings(as.sf(stars_polys))
    expect_class(gpoly_out, "sf")
})

test_that("stars to sp works", {
    sp_out <- as.sp(stars_gpoints)
    expect_class(sp_out, "Spatial")

    gpoints_out <- as.sp(stars_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "Spatial")

    gpoly_out <- suppressWarnings(as.sp(stars_polys))
    expect_class(gpoly_out, "Spatial")
})

test_that("stars to terra works", {
    stars_out <- as.terra(stars_gpoints)
    expect_class(stars_out, "SpatVector")

    gpoints_out <- as.terra(stars_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "SpatVector")

    gpoly_out <- suppressWarnings(as.terra(stars_polys))
    expect_class(gpoly_out, "SpatVector")
})



# convert from sp ####
sp_gpoints <- as.sp(terra_gpoints, drop = FALSE)
sp_polys <- suppressWarnings(as.sp(terra_gpolys))

test_that("sp to sf works", {
    sf_out <- as.sf(sp_gpoints)
    expect_class(sf_out, "sf")

    gpoints_out <- as.sf(sp_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "sf")

    gpoly_out <- suppressWarnings(as.sf(sp_polys))
    expect_class(gpoly_out, "sf")
})

test_that("sp to terra works", {
    sp_out <- as.terra(sp_gpoints)
    expect_class(sp_out, "SpatVector")

    gpoints_out <- as.terra(sp_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "SpatVector")

    # will usually warn about few vertices in the overlaps
    gpoly_out <- suppressWarnings(as.terra(sp_polys))
    expect_class(gpoly_out, "SpatVector")
})

test_that("sp to stars works", {
    stars_out <- as.stars(sp_gpoints)
    expect_class(stars_out, "stars")

    gpoints_out <- as.stars(sp_gpoints, drop = FALSE)
    expect_class(gpoints_out, "giottoPoints")
    expect_class(gpoints_out@spatVector, "stars")

    gpoly_out <- suppressWarnings(as.stars(sp_polys))
    expect_class(gpoly_out, "stars")
})
