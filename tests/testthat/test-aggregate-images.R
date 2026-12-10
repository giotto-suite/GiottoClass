# aggregateFeatures() / calculateOverlap() on images: the statistic (`fun`),
# channel names and selection, affine images, polygons outside the image.


# 20 x 20 px, two channels (DAPI = 1, CD45 = 5 + x), two square cells of 4 x 4
# px and a gobject holding them
.img_agg_toy <- function() {
    r <- terra::rast(nrows = 20, ncols = 20, nlyrs = 2,
        xmin = 0, xmax = 20, ymin = 0, ymax = 20)
    x <- terra::xFromCell(r, seq_len(terra::ncell(r)))
    terra::values(r) <- cbind(rep(1, 400), 5 + x)
    names(r) <- c("DAPI", "CD45")
    terra::crs(r) <- ""
    p <- rbind(terra::as.polygons(terra::ext(0, 4, 0, 4)),
        terra::as.polygons(terra::ext(10, 14, 10, 14)))
    p$poly_ID <- c("a", "b")
    img <- createGiottoLargeImage(r, name = "comet", use_rast_ext = TRUE,
        verbose = FALSE)
    one <- createGiottoLargeImage(r[[1]], name = "dapi_only",
        use_rast_ext = TRUE, verbose = FALSE)
    g <- createGiottoObject(
        spatial_info = list(cell = createGiottoPolygon(p, name = "cell",
            verbose = FALSE)),
        images = list(comet = img, dapi_only = one), verbose = FALSE)
    list(g = g, img = img, p = p)
}
.agg_mat <- function(g, ft) {
    as.matrix(getExpression(g, feat_type = ft, output = "matrix"))
}

test_that("aggregateFeatures applies fun to multi-channel images", {
    t <- .img_agg_toy()
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = "comet", fun = "mean", new_feat_type = "m",
        verbose = FALSE))
    m <- .agg_mat(g, "m")
    expect_identical(sort(rownames(m)), c("CD45", "DAPI"))
    expect_equal(m["DAPI", c("a", "b")], c(a = 1, b = 1))
    # mean x of the cells' pixel centres: 2 and 12
    expect_equal(m["CD45", c("a", "b")], c(a = 7, b = 17))

    # default fun stays the sum
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = "comet", new_feat_type = "s", verbose = FALSE))
    expect_equal(.agg_mat(g, "s")["DAPI", "a"], 16)
})

test_that("aggregateFeatures names several statistics <channel>_<fun>", {
    t <- .img_agg_toy()
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = "comet", fun = c("mean", "stdev"),
        new_feat_type = "m", verbose = FALSE))
    m <- .agg_mat(g, "m")
    expect_setequal(rownames(m),
        c("DAPI_mean", "DAPI_stdev", "CD45_mean", "CD45_stdev"))
    expect_equal(unname(m["DAPI_stdev", ]), c(0, 0))
})

test_that("aggregateFeatures selects channels by name or index", {
    t <- .img_agg_toy()
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = "comet", fun = "mean", channels = "CD45",
        new_feat_type = "c1", verbose = FALSE))
    expect_identical(rownames(.agg_mat(g, "c1")), "CD45")
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = "comet", fun = "mean", channels = 1L,
        new_feat_type = "c2", verbose = FALSE))
    expect_identical(rownames(.agg_mat(g, "c2")), "DAPI")
    # tryCatch: expect_error() would match an error caught inside the gobject
    # code before this one
    err <- tryCatch(suppressWarnings(aggregateFeatures(t$g,
        spat_info = "cell", image_names = "comet", channels = "CD8",
        verbose = FALSE)), error = conditionMessage)
    expect_match(err, "channels not found")
})

test_that("single-layer images are named after the image; images combine", {
    t <- .img_agg_toy()
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = c("comet", "dapi_only"), fun = "mean",
        new_feat_type = "m", verbose = FALSE))
    expect_setequal(rownames(.agg_mat(g, "m")), c("DAPI", "CD45", "dapi_only"))
})

test_that("aggregateFeatures goes through the affine image method", {
    t <- .img_agg_toy()
    lin <- matrix(c(cos(0.6), sin(0.6), -sin(0.6), cos(0.6)), 2) * 1.5
    # image and polygons moved alike: same values as the plain image
    aimg <- affine(t$img, lin)
    objName(aimg) <- "comet_aff"
    gp <- affine(createGiottoPolygon(t$p, name = "cell", verbose = FALSE),
        lin)
    g <- createGiottoObject(spatial_info = list(cell = gp),
        images = list(comet_aff = aimg), verbose = FALSE)
    g <- suppressWarnings(aggregateFeatures(g, spat_info = "cell",
        image_names = "comet_aff", fun = "mean", new_feat_type = "aff",
        verbose = FALSE))
    m <- .agg_mat(g, "aff")
    expect_equal(m["CD45", c("a", "b")], c(a = 7, b = 17), tolerance = 1e-6)
})

test_that("polygons outside the image get NA and one warning", {
    t <- .img_agg_toy()
    far <- terra::as.polygons(terra::ext(100, 104, 100, 104))
    far$poly_ID <- "out"
    p <- rbind(t$p, far)
    g <- setGiotto(t$g, createGiottoPolygon(p, name = "cell",
        verbose = FALSE), verbose = FALSE)
    # collect the warnings: expect_warning() trips over conditions the
    # gobject code catches internally
    ws <- character()
    g <- withCallingHandlers(aggregateFeatures(g, spat_info = "cell",
        image_names = "comet", fun = "mean", new_feat_type = "m",
        verbose = FALSE), warning = function(w) {
            ws <<- c(ws, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
    expect_identical(sum(grepl("cover no image pixels", ws)), 1L)
    expect_true(any(grepl("1 of 3 polygons", ws)))
    expect_true(all(is.na(.agg_mat(g, "m")[, "out"])))
})

test_that("fun = 'mean' is exact on integer images", {
    # exactextractr's built-in mean is single precision (off by ~1e-3
    # here); sum / count of integer values is exact
    r <- terra::rast(nrows = 40, ncols = 40, nlyrs = 1,
        xmin = 0, xmax = 40, ymin = 0, ymax = 40)
    set.seed(1)
    terra::values(r) <- 60000L + sample(0:5535, 1600, TRUE)
    names(r) <- "DAPI"
    terra::crs(r) <- ""
    p <- terra::as.polygons(terra::ext(1, 39, 2, 37))
    p$poly_ID <- "a"
    res <- suppressWarnings(calculateOverlap(p, r, fun = c("mean", "sum"),
        verbose = FALSE))
    dt <- data.table::as.data.table(res@data)
    v <- terra::values(terra::crop(r, terra::ext(1, 39, 2, 37)))
    expect_equal(dt$DAPI_mean, mean(v), tolerance = 1e-14)
    expect_equal(dt$DAPI_sum, sum(v), tolerance = 1e-14)
    expect_identical(names(dt), c("poly_ID", "DAPI_mean", "DAPI_sum"))
})

test_that("multi-valued statistics keep every value, named per value", {
    t <- .img_agg_toy()
    res <- calculateOverlap(t$p, t$img@raster_object, fun = "quantile",
        quantiles = c(0.25, 0.75), verbose = FALSE)
    dt <- data.table::as.data.table(res@data)
    expect_identical(names(dt), c("poly_ID", "DAPI_q25", "CD45_q25",
        "DAPI_q75", "CD45_q75"))
    expect_equal(dt$DAPI_q25, c(1, 1))
    expect_true(all(dt$CD45_q25 < dt$CD45_q75))

    # one quantile: one value per channel, named after the channel
    res <- calculateOverlap(t$p, t$img@raster_object, fun = "quantile",
        quantiles = 0.5, verbose = FALSE)
    expect_identical(names(res@data), c("poly_ID", "DAPI", "CD45"))

    # frac: a column per class
    res <- calculateOverlap(t$p, t$img[["DAPI"]]@raster_object,
        fun = c("frac", "mean"), verbose = FALSE)
    expect_identical(names(res@data), c("poly_ID", "DAPI_frac_1",
        "DAPI_mean"))
    expect_equal(res@data$DAPI_frac_1, c(1, 1))

    # through aggregateFeatures, single-layer images use the image name
    g <- suppressWarnings(aggregateFeatures(t$g, spat_info = "cell",
        image_names = c("comet", "dapi_only"), fun = "quantile",
        quantiles = c(0.25, 0.75), new_feat_type = "q", verbose = FALSE))
    expect_setequal(rownames(.agg_mat(g, "q")), c("DAPI_q25", "DAPI_q75",
        "CD45_q25", "CD45_q75", "dapi_only_q25", "dapi_only_q75"))
})

test_that("polygons over no pixels are NA for every statistic", {
    t <- .img_agg_toy()
    far <- terra::as.polygons(terra::ext(100, 104, 100, 104))
    far$poly_ID <- "out"
    p <- rbind(t$p, far)
    for (f in list("sum", c("mean", "sum"), "count")) {
        ws <- character()
        res <- withCallingHandlers(calculateOverlap(p, t$img@raster_object,
            fun = f, verbose = FALSE), warning = function(w) {
                ws <<- c(ws, conditionMessage(w))
                invokeRestart("muffleWarning")
            })
        dt <- data.table::as.data.table(res@data)
        expect_true(all(is.na(unlist(dt[poly_ID == "out", -1L]))))
        expect_false(anyNA(unlist(dt[poly_ID != "out", -1L])))
        expect_identical(sum(grepl("1 of 3 polygons", ws)), 1L)
    }

    # several images: still one warning per call; the default sum is NA
    g <- setGiotto(t$g, createGiottoPolygon(p, name = "cell",
        verbose = FALSE), verbose = FALSE)
    ws <- character()
    g <- withCallingHandlers(aggregateFeatures(g, spat_info = "cell",
        image_names = c("comet", "dapi_only"), new_feat_type = "s",
        verbose = FALSE), warning = function(w) {
            ws <<- c(ws, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
    expect_identical(sum(grepl("cover no image pixels", ws)), 1L)
    m <- .agg_mat(g, "s")
    expect_true(all(is.na(m[, "out"])))
    expect_equal(m["DAPI", "a"], 16)
})
