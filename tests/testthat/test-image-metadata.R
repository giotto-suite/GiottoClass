# imageMetadata(): physical pixel size, channel table, pyramid level and
# processing history of a giottoLargeImage.

.ome_tif <- function(dir = tempdir(), um = 0.325, unit = "µm") {
    f <- file.path(dir, "mif.ome.tif")
    r <- terra::rast(nrows = 64, ncols = 80, nlyrs = 3,
        vals = as.numeric(seq_len(64 * 80 * 3)))
    xml <- sprintf(paste0(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">',
        '<Image ID="Image:0"><Pixels ID="Pixels:0" DimensionOrder="XYCZT" ',
        'Type="float" SizeX="80" SizeY="64" SizeC="3" SizeZ="1" SizeT="1" ',
        'PhysicalSizeX="%s" PhysicalSizeXUnit="%s" ',
        'PhysicalSizeY="%s" PhysicalSizeYUnit="%s">',
        '<Channel ID="Channel:0:0" Name="DAPI" Fluor="DAPI"/>',
        '<Channel ID="Channel:0:1" Name="CD3" Fluor="AF488"/>',
        '<Channel ID="Channel:0:2" Name="PanCK" Fluor="AF647"/>',
        '</Pixels></Image></OME>'), um, unit, um, unit)
    terra::metags(r) <- cbind("TIFFTAG_IMAGEDESCRIPTION", xml)
    terra::writeRaster(r, f, overwrite = TRUE)
    f
}

test_that("OME-XML fills pixel size, channel table and layer names", {
    skip_if_not_installed("xml2")
    f <- .ome_tif()
    img <- createGiottoLargeImage(f, verbose = FALSE)
    md <- imageMetadata(img)
    expect_equal(md$um_per_px, c(0.325, 0.325))
    expect_equal(md$channels$name, c("DAPI", "CD3", "PanCK"))
    expect_equal(md$channels$Fluor, c("DAPI", "AF488", "AF647"))
    expect_equal(md$channels$ome_name, c("DAPI", "CD3", "PanCK"))
    expect_equal(names(img), c("DAPI", "CD3", "PanCK"))
    expect_identical(md$level, 0L)
    expect_identical(md$history, list())

    # nanometres are converted; the caller's metadata wins
    d2 <- tempfile("nm")
    dir.create(d2)
    f2 <- .ome_tif(d2, um = 325, unit = "nm")
    img2 <- createGiottoLargeImage(f2, verbose = FALSE,
        metadata = list(um_per_px = 0.5, stain = "mIF"))
    expect_equal(imageMetadata(img2)$um_per_px, c(0.5, 0.5))
    expect_equal(imageMetadata(img2)$stain, "mIF")
    img3 <- createGiottoLargeImage(f2, verbose = FALSE)
    expect_equal(imageMetadata(img3)$um_per_px, c(0.325, 0.325))
})

test_that("repeated OME channel names become unique layer names", {
    skip_if_not_installed("xml2")
    d <- tempfile("rep")
    dir.create(d)
    r <- terra::rast(nrows = 4, ncols = 4, nlyrs = 3, vals = 1:48)
    xml <- paste0('<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">',
        '<Image ID="Image:0"><Pixels ID="Pixels:0" DimensionOrder="XYCZT" ',
        'Type="float" SizeX="4" SizeY="4" SizeC="3" SizeZ="1" SizeT="1">',
        '<Channel ID="Channel:0:0" Name="DAPI"/>',
        '<Channel ID="Channel:0:1" Name="DAPI"/>',
        '<Channel ID="Channel:0:2" Name="CD3"/>',
        '</Pixels></Image></OME>')
    terra::metags(r) <- cbind("TIFFTAG_IMAGEDESCRIPTION", xml)
    f2 <- file.path(d, "rep.ome.tif")
    terra::writeRaster(r, f2)
    img <- createGiottoLargeImage(f2, verbose = FALSE)
    expect_equal(names(img), c("DAPI", "DAPI.1", "CD3"))
    expect_equal(imageMetadata(img)$channels$ome_name, c("DAPI", "DAPI", "CD3"))
})

test_that("a plain image has empty metadata and needs no python", {
    r <- terra::rast(nrows = 10, ncols = 12, nlyrs = 2, vals = runif(240))
    f <- tempfile(fileext = ".tif")
    terra::writeRaster(r, f)
    img <- createGiottoLargeImage(f, verbose = FALSE)
    md <- imageMetadata(img)
    expect_null(md$um_per_px)
    expect_named(md, c("um_per_px", "channels", "level", "history"))
    expect_equal(md$channels, data.frame(name = names(img)))
})

test_that("the setter validates, renames layers and keeps other fields", {
    r <- terra::rast(nrows = 10, ncols = 10, nlyrs = 2, vals = runif(200))
    names(r) <- c("a", "b")
    img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
    imageMetadata(img) <- list(um_per_px = 0.5)
    expect_equal(imageMetadata(img)$um_per_px, c(0.5, 0.5))
    imageMetadata(img) <- list(channels = data.frame(name = c("DAPI", "CD3"),
        marker = c("nucleus", "T cell")))
    expect_equal(names(img), c("DAPI", "CD3"))
    expect_equal(imageMetadata(img)$um_per_px, c(0.5, 0.5))
    expect_equal(imageMetadata(img)$channels$marker, c("nucleus", "T cell"))
    expect_error(imageMetadata(img) <- list(um_per_px = -1))
    expect_error(imageMetadata(img) <- list(channels = data.frame(name = "x")),
        "one row per")
    # renaming layers keeps the table in step
    names(img) <- c("n", "t")
    expect_equal(imageMetadata(img)$channels$name, c("n", "t"))
    expect_equal(imageMetadata(img)$channels$marker, c("nucleus", "T cell"))
})

test_that("pyramid levels are listed and read", {
    f <- tempfile(fileext = ".tif")
    r <- terra::rast(nrows = 1024, ncols = 2048, nlyrs = 2,
        vals = runif(1024 * 2048 * 2))
    names(r) <- c("a", "b")
    terra::writeRaster(r, f, filetype = "COG",
        gdal = c("OVERVIEWS=AUTO", "BLOCKSIZE=256"))
    lv <- imageLevels(f)
    expect_equal(lv$level, 0:3)
    expect_equal(lv$downsample, c(1, 2, 4, 8))

    full <- createGiottoLargeImage(f, verbose = FALSE,
        metadata = list(um_per_px = 0.25))
    img <- createGiottoLargeImage(f, verbose = FALSE, level = 2L,
        metadata = list(um_per_px = 1))
    expect_equal(dim(img@raster_object)[1:2], c(256L, 512L))
    expect_identical(imageMetadata(img)$level, 2L)
    expect_equal(imageLevels(img), lv)
    expect_error(createGiottoLargeImage(f, verbose = FALSE, level = 9L),
        "level 9 is not in")

    # reconnect reopens the same level with the same names
    names(img) <- c("x", "y")
    img2 <- reconnect(img)
    expect_equal(dim(img2@raster_object)[1:2], c(256L, 512L))
    expect_equal(names(img2), c("x", "y"))

    # an overview gets the level-0 extent: its pixels are larger
    expect_equal(as.vector(ext(img)), as.vector(ext(full)))
    expect_equal(as.vector(ext(img)), c(0, 2048, -1024, 0),
        ignore_attr = TRUE)

    # affine images reconnect at the same level and names, too
    aimg <- spin(img, 30)
    expect_s4_class(aimg, "giottoAffineImage")
    aext <- as.vector(ext(aimg))
    aimg2 <- reconnect(aimg)
    expect_equal(dim(aimg2@raster_object)[1:2], c(256L, 512L))
    expect_equal(names(aimg2), c("x", "y"))
    expect_equal(as.vector(ext(aimg2)), aext)
})

test_that("old images without the slot are updated", {
    r <- terra::rast(nrows = 10, ncols = 10, vals = runif(100))
    img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
    attr(img, "metadata") <- NULL
    expect_equal(imageMetadata(img)$level, 0L)
    img <- GiottoClass:::.update_giotto_image(img)
    expect_identical(attr(img, "metadata"), list())
})

test_that("imageValueRange follows the data type, values and metadata", {
    f8 <- tempfile(fileext = ".tif")
    f16 <- tempfile(fileext = ".tif")
    r <- terra::rast(nrows = 10, ncols = 10, vals = rep(c(3, 180), 50))
    terra::writeRaster(r, f8, datatype = "INT1U")
    terra::writeRaster(r, f16, datatype = "INT2U")
    expect_equal(imageValueRange(terra::rast(f8)), c(0, 255), ignore_attr = TRUE)
    expect_equal(imageValueRange(terra::rast(f16)), c(0, 65535), ignore_attr = TRUE)
    img16 <- createGiottoLargeImage(f16, verbose = FALSE)
    expect_equal(imageValueRange(img16), c(0, 65535), ignore_attr = TRUE)

    # in memory: no data type, so the values decide
    expect_equal(imageValueRange(r), c(0, 255), ignore_attr = TRUE)
    expect_equal(imageValueRange(r * 100), c(0, 65535), ignore_attr = TRUE)
    expect_equal(imageValueRange(r / 1000), c(0, 1), ignore_attr = TRUE)
    expect_equal(imageValueRange(r - 0.5), c(2.5, 179.5), ignore_attr = TRUE)
    expect_true(attr(imageValueRange(r), "integer"))
    expect_false(attr(imageValueRange(r / 1000), "integer"))
    expect_true(attr(imageValueRange(terra::rast(f16)), "integer"))
    img <- createGiottoLargeImage(r / 1000, use_rast_ext = TRUE,
        verbose = FALSE)
    expect_equal(imageValueRange(img), c(0, 1), ignore_attr = TRUE)

    # set: 12-bit data in a 16-bit file
    imageMetadata(img16) <- list(value_range = c(0, 4095))
    expect_equal(imageValueRange(img16), c(0, 4095), ignore_attr = TRUE)
    expect_error(imageMetadata(img16) <- list(value_range = c(5, 1)),
        "min < max")
})

test_that("the channel table follows subset and reordered layers", {
    r <- terra::rast(nrows = 5, ncols = 5, nlyrs = 3, vals = runif(75))
    names(r) <- c("DAPI", "CD3", "AF")
    img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
    imageMetadata(img) <- list(channels = data.frame(name = names(r),
        ExposureTime = c(10, 20, 30)))
    sub <- img
    sub@raster_object <- sub@raster_object[[c("AF", "DAPI")]]
    ch <- imageMetadata(sub)$channels
    expect_equal(ch$name, c("AF", "DAPI"))
    expect_equal(ch$ExposureTime, c(30, 10))
    # renamed, same count: by position
    names(img@raster_object) <- c("a", "b", "c")
    expect_equal(imageMetadata(img)$channels$ExposureTime, c(10, 20, 30))
})
