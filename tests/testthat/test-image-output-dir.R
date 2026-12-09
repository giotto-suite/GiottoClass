# imageOutputDir(): where new images of an object are written. Disk-backed
# objects write into their GiottoDisk project; setGiottoImage() registers
# such an image in place.

test_that("an in-memory object writes to giotto.image_dir", {
    g <- createGiottoObject()
    expect_identical(imageOutputDir(g), getOption("giotto.image_dir",
        tempdir()))
    withr::local_options(giotto.image_dir = "/some/where")
    expect_identical(imageOutputDir(g), "/some/where")
})

test_that("a disk-backed object writes into its project; set registers", {
    skip_if_not_installed("GiottoDisk")
    td <- tempfile("img_out_")
    on.exit(unlink(td, recursive = TRUE), add = TRUE)
    g <- createGiottoObject()
    g@source <- GiottoDisk::gDirSource(td)
    dir <- imageOutputDir(g)
    expect_identical(dir, GiottoDisk::getArtifactDumpDir(g@source))

    d <- file.path(dir, "proc_1")
    dir.create(d, recursive = TRUE)
    f <- file.path(d, "proc.tif")
    r <- terra::rast(nrows = 10, ncols = 10, vals = 1:100,
        extent = c(0, 10, 0, 10))
    terra::writeRaster(r, f, datatype = "INT2U", NAflag = NA)
    img <- createGiottoLargeImage(f, name = "proc", use_rast_ext = TRUE,
        verbose = FALSE)
    expect_null(g@source["proc_1"])
    g <- setGiottoImage(g, img)
    expect_identical(unlist(g@source["proc_1", "store"]), "IMAGE")
    expect_identical(getGiottoImage(g, name = "proc")@file_path,
        img@file_path)

    withr::local_options(giotto.image_to_source = FALSE)
    expect_identical(imageOutputDir(g), getOption("giotto.image_dir",
        tempdir()))
})
