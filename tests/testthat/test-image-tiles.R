# pixelSize() and imageTilePlan() / imageTileApply(): the image building
# blocks that put image pixels in the object's frame.

.tile_img <- function(res = 1, nlyr = 3) {
    r <- terra::rast(nrows = 60, ncols = 80, nlyrs = nlyr,
        extent = terra::ext(0, 80 * res, 0, 60 * res))
    terra::values(r) <- seq_len(terra::ncell(r) * nlyr)
    names(r) <- paste0("ch", seq_len(nlyr))
    createGiottoLargeImage(r, name = "img", use_rast_ext = TRUE,
        verbose = FALSE)
}

.rot2 <- function(a, s = 1) matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2) * s

test_that("pixelSize of a large image is its raster resolution", {
    expect_equal(pixelSize(.tile_img()), c(x = 1, y = 1))
    expect_equal(pixelSize(.tile_img(res = 0.25)), c(x = 0.25, y = 0.25))
})

test_that("pixelSize of an affine image follows the transform", {
    img <- .tile_img(res = 0.5)
    expect_equal(pixelSize(affine(img, .rot2(1.1, 3))), c(x = 1.5, y = 1.5),
        tolerance = 1e-9)
    # flips and rotations keep it positive
    expect_equal(pixelSize(affine(img, diag(c(-2, 2)))), c(x = 1, y = 1),
        tolerance = 1e-9)
    # unequal scale is reported per axis
    expect_equal(pixelSize(affine(img, diag(c(4, 1)))), c(x = 2, y = 0.5),
        tolerance = 1e-9)
    expect_equal(pixelSize(affine(img, diag(c(1, 4)))), c(x = 0.5, y = 2),
        tolerance = 1e-9)
    expect_error(pixelSize(terra::rast()), "giottoLargeImage")
})

# brute force: the tile centred on pixel (row, col), fill outside
.brute_tile <- function(r, row, col, h, fill = NA) {
    a <- terra::as.array(r)
    out <- array(fill, c(2 * h + 1, 2 * h + 1, dim(a)[3]))
    rr <- (row - h):(row + h)
    cc <- (col - h):(col + h)
    okr <- rr >= 1 & rr <= nrow(r)
    okc <- cc >= 1 & cc <= ncol(r)
    out[okr, okc, ] <- a[rr[okr], cc[okc], , drop = FALSE]
    out
}

test_that("imageTileApply cuts the tile centred on each point", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    img <- .tile_img()
    r <- img@raster_object
    ctr <- cbind(x = c(10.5, 40.2, 79.9, 2), y = c(30.5, 5.1, 59.5, 58))
    tp <- imageTilePlan(img, centers = ctr, tile_um = 11)
    expect_identical(tp$tile_px, 11L)
    res <- imageTileApply(tp, function(k, tiles, masks) {
        list(k = k, tiles = tiles, masks = masks)
    }, batch_size = 2L, block = 32L)
    expect_true(all(vapply(res, function(b) is.null(b$masks), logical(1))))
    expect_true(all(vapply(res, function(b) length(b$k), integer(1)) <= 2L))
    k <- unlist(lapply(res, `[[`, "k"))
    expect_setequal(k, 1:4)
    for (b in res) for (j in seq_along(b$k)) {
        i <- b$k[j]
        ref <- .brute_tile(r, terra::rowFromY(r, ctr[i, 2]),
            terra::colFromX(r, ctr[i, 1]), 5L)
        expect_equal(unname(b$tiles[j, , , ]), unname(ref))
    }
})

test_that("polygon masks mark each tile's own polygon", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    img <- .tile_img()
    sv <- terra::buffer(terra::vect(cbind(c(20, 23), c(30, 30)),
        atts = data.frame(poly_ID = c("a", "b"))), 3)
    tp <- imageTilePlan(img, polygons = sv, tile_um = 15)
    res <- imageTileApply(tp, function(k, tiles, masks) list(k, masks))[[1]]
    m <- res[[2]]
    ref <- terra::rasterize(sv[1], img@raster_object[[1]], background = 0)
    centre <- terra::cellFromXY(img@raster_object, terra::crds(terra::centroids(sv[1])))
    rc <- terra::rowColFromCell(img@raster_object, centre)
    refm <- terra::as.matrix(ref, wide = TRUE)[rc[1] + (-7:7), rc[2] + (-7:7)]
    # polygon b overlaps a and is burned later, so a's mask is a minus b
    refb <- terra::as.matrix(terra::rasterize(sv[2], img@raster_object[[1]],
        background = 0), wide = TRUE)[rc[1] + (-7:7), rc[2] + (-7:7)]
    expect_equal(m[which(res[[1]] == 1), , ], refm == 1 & refb != 1)
})

test_that("an affine image gives the tiles of its raster under moved polygons", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    img <- .tile_img()
    # centres on pixel centres: on a pixel edge, rounding in the inverse
    # affine may pick either neighbour
    # and a radius that passes no pixel centre, so the pixel-centre rule
    # has no ties
    sv <- terra::buffer(terra::vect(cbind(c(20.5, 50.5), c(30.5, 15.5)),
        atts = data.frame(poly_ID = c("a", "b"))), 3.2)
    gp <- createGiottoPolygon(sv, verbose = FALSE)
    lin <- .rot2(0.6, 2)
    tiles_of <- function(im, p) {
        res <- imageTileApply(imageTilePlan(im, polygons = p,
            tile_um = 15 * pixelSize(im)[["x"]]),
            function(k, tiles, masks) list(k = k, t = tiles, m = masks))[[1]]
        list(t = res$t[order(res$k), , , , drop = FALSE],
            m = res$m[order(res$k), , , drop = FALSE])
    }
    ref <- tiles_of(img, gp)
    got <- tiles_of(affine(img, lin), affine(gp, lin))
    expect_equal(got$t, ref$t)
    expect_equal(got$m, ref$m)
})

test_that("channels, RGB and fill outside the image", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    img <- .tile_img(nlyr = 4)
    ctr <- cbind(x = 0.5, y = 30)
    one <- function(tp) imageTileApply(tp, function(k, tiles, masks) tiles)[[1]]
    t2 <- one(imageTilePlan(img, centers = ctr, tile_um = 5,
        channels = c("ch4", "ch2")))
    expect_identical(dim(t2), c(1L, 5L, 5L, 2L))
    expect_true(all(is.na(t2[1, , 1:2, ])))
    expect_false(anyNA(t2[1, , 3:5, ]))
    rgb <- one(imageTilePlan(img, centers = ctr, tile_um = 5, rgb = TRUE))
    expect_identical(dim(rgb), c(1L, 5L, 5L, 3L))
    expect_true(is.integer(rgb))
    expect_true(all(rgb[1, , 1:2, ] == 255L))
    tp1 <- imageTilePlan(.tile_img(nlyr = 1), centers = ctr, tile_um = 5,
        rgb = TRUE)
    expect_identical(tp1$lyr, rep(1L, 3L))
    expect_error(imageTilePlan(img, centers = ctr, tile_um = 5,
        channels = "dapi"), "not in the image")
    expect_error(imageTilePlan(affine(img, diag(c(2, 1))), centers = ctr,
        tile_um = 5), "square pixels")
    expect_error(imageTilePlan(img, tile_um = 5), "either polygons or centers")
})

test_that("RGB tiles of 16-bit and float images are rescaled to 0-255", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    # 254: 255 * 257 = 65535 is the uint16 NoData flag
    v <- rep(c(0, 128, 254), length.out = 40 * 40 * 3)
    r8 <- terra::rast(nrows = 40, ncols = 40, nlyrs = 3, vals = v,
        ext = c(0, 40, 0, 40))
    ctr <- cbind(x = 20, y = 20)
    one <- function(r, ...) {
        img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
        tp <- imageTilePlan(img, centers = ctr, tile_um = 9, rgb = TRUE, ...)
        imageTileApply(tp, function(k, tiles, masks) tiles)[[1]]
    }
    ref <- one(r8)
    expect_equal(range(ref), c(0L, 254L))
    f16 <- tempfile(fileext = ".tif")
    terra::writeRaster(r8 * 257, f16, datatype = "INT2U")
    expect_identical(one(terra::rast(f16)), ref)
    expect_identical(one(r8 / 254 * 254 / 255), ref)
    # a narrower range clips
    half <- one(r8, value_range = c(0, 128))
    expect_true(all(half[ref >= 128L] == 255L))
    expect_error(one(r8, value_range = c(1, 1)), "min < max")
})

test_that("parallel = TRUE gives the same tiles on workers", {
    skip_if_not_installed("tilework", "1.0.0.9004")
    skip_on_cran()
    img <- .tile_img(nlyr = 3)
    f <- tempfile(fileext = ".tif")
    terra::writeRaster(img@raster_object, f)
    imf <- createGiottoLargeImage(f, use_rast_ext = TRUE, verbose = FALSE)
    sv <- terra::buffer(terra::vect(cbind(c(5.5, 20.5, 70.5, 40.5),
        c(5.5, 30.5, 50.5, 20.5)), atts = data.frame(poly_ID = letters[1:4])),
        3.2)
    tp <- imageTilePlan(imf, polygons = sv, tile_um = 9)
    run <- function(par) {
        res <- imageTileApply(tp, function(k, tiles, masks) {
            list(k = k, t = tiles, m = masks)
        }, block = 16L, parallel = par)
        k <- unlist(lapply(res, `[[`, "k"))
        o <- order(k)
        list(t = abind_first(lapply(res, `[[`, "t"))[o, , , , drop = FALSE],
            m = abind_first(lapply(res, `[[`, "m"))[o, , , drop = FALSE])
    }
    abind_first <- function(l) {
        d <- dim(l[[1]])
        out <- do.call(rbind, lapply(l, function(a) matrix(a, nrow = dim(a)[1])))
        array(out, c(nrow(out), d[-1]))
    }
    if ("package:future" %in% search()) detach("package:future")
    seq_res <- run(FALSE)
    # the sequential path leaves the search path alone (an attached future
    # masks getExpression())
    expect_false("package:future" %in% search())
    oplan <- future::plan(future::multisession, workers = 2)
    on.exit(future::plan(oplan), add = TRUE)
    par_res <- suppressWarnings(run(TRUE))
    expect_identical(par_res, seq_res)
})
