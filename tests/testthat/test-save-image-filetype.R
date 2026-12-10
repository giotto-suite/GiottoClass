.sif_img <- function(n, datatype, na = FALSE) {
    set.seed(n)
    v <- if (datatype == "FLT4S") runif(16 * 16 * n, -5, 3000) else
        sample(0:200, 16 * 16 * n, TRUE)
    r <- terra::rast(nrows = 16, ncols = 16, nlyrs = n, ext = c(0, 16, 0, 16),
        vals = v)
    if (na) r[1] <- NA
    names(r) <- paste0("ch", seq_len(n))
    f <- tempfile(fileext = ".tif")
    terra::writeRaster(r, f, datatype = datatype)
    terra::rast(f)
}

.sif_lg <- function(r) {
    createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
}
.sif_args <- function(r, ...) .save_image_write_args(.sif_lg(r), ...)
.sif_mem <- function(v, n = 1L) {
    terra::rast(nrows = 16, ncols = 16, nlyrs = n, ext = c(0, 16, 0, 16),
        vals = rep_len(v, 16 * 16 * n))
}

describe(".save_image_write_args", {
    it("keeps PNG only where PNG is lossless", {
        a <- .sif_args(.sif_img(3, "INT1U"))
        expect_identical(a$filetype, "PNG")
        expect_identical(a$datatype, "INT1U")
        expect_identical(.sif_args(.sif_img(1, "INT2U"))$filetype, "PNG")
        a <- .sif_args(.sif_img(31, "INT2U"))
        expect_identical(a[c("filetype", "datatype")],
            list(filetype = "COG", datatype = "INT2U"))
        a <- .sif_args(.sif_img(3, "FLT4S"))
        expect_identical(a[c("filetype", "datatype")],
            list(filetype = "COG", datatype = "FLT4S"))
    })
    it("leaves an explicit file type alone", {
        expect_identical(.sif_args(.sif_img(31, "INT2U"), "PNG"),
            list(filetype = "PNG", NAflag = NA))
        a <- .sif_args(.sif_mem(0:200), "COG")
        expect_identical(a$filetype, "COG")
        expect_identical(a$datatype, "INT1U")
    })
    it("writes integer images without a terra datatype as integers", {
        # in memory, and after a terra operation: datatype() is ""
        r <- .sif_mem(c(0L, 3000L), n = 31L)
        expect_identical(unique(terra::datatype(r)), "")
        a <- .sif_args(r)
        expect_identical(a[c("filetype", "datatype")],
            list(filetype = "COG", datatype = "INT2U"))
        r <- terra::flip(.sif_img(31, "INT1U"))
        expect_identical(unique(terra::datatype(r)), "")
        expect_identical(.sif_args(r)$datatype, "INT1U")
        expect_identical(.sif_args(.sif_mem(0:200, 3L))$filetype, "PNG")
        expect_identical(.sif_args(.sif_mem(-5:5))$datatype, "INT2S")
        expect_identical(.sif_args(.sif_mem(c(0, 2^33)))$datatype, "FLT8S")
    })
    it("checks the integer flag against the pixels", {
        # a sample of mostly-zero pixels can miss the fractional ones
        img <- .sif_lg(.sif_mem(c(0.5, rep(0, 255))))
        img@is_int <- TRUE
        a <- .save_image_write_args(img)
        expect_identical(a[c("filetype", "datatype")],
            list(filetype = "COG", datatype = "FLT4S"))
    })
    it("gives integer images with NA a free NA flag, and no PNG", {
        a <- .sif_args(.sif_mem(c(NA, 0:200)))
        expect_identical(a, list(datatype = "INT1U", NAflag = 255,
            filetype = "COG"))
        a <- .sif_args(.sif_mem(c(NA, 255, 0:10)))
        expect_identical(a[c("datatype", "NAflag")],
            list(datatype = "INT2U", NAflag = 65535))
        a <- .sif_args(.sif_mem(c(NA, -5:5)))
        expect_identical(a[c("datatype", "NAflag")],
            list(datatype = "INT2S", NAflag = -32768))
        # no NA: no flag (a flag would turn the maximum into NA)
        expect_identical(.sif_args(.sif_mem(0:255))$NAflag, NA)
    })
})

describe("saveGiotto with large images", {
    it("saves and loads multi-layer and float images exactly", {
        rlang::local_options(lifecycle_verbosity = "quiet")
        g <- createGiottoObject(
            expression = matrix(1:4, 2,
                dimnames = list(c("a", "b"), c("c1", "c2"))),
            spatial_locs = data.frame(x = c(1, 2), y = c(1, 2),
                cell_ID = c("c1", "c2")),
            verbose = FALSE
        )
        imgs <- list(
            rgb = .sif_img(3, "INT1U"),
            mif = .sif_img(31, "INT2U"),
            flt = .sif_img(3, "FLT4S", na = TRUE),
            # in memory (no terra datatype), full 8-bit range plus NA
            mem = .sif_mem(c(NA, 0:255, 255), n = 5L),
            # after a terra operation (no terra datatype)
            ops = terra::flip(.sif_img(31, "INT2U"))
        )
        for (nm in names(imgs)) {
            g <- setGiotto(g, createGiottoLargeImage(imgs[[nm]], name = nm,
                use_rast_ext = TRUE, verbose = FALSE), verbose = FALSE)
        }
        d <- tempfile("sif_")
        dir.create(d)
        on.exit(unlink(d, recursive = TRUE), add = TRUE)
        saveGiotto(g, dir = d, foldername = "s", verbose = FALSE)
        g2 <- loadGiotto(file.path(d, "s"), verbose = FALSE)

        for (nm in names(imgs)) {
            r2 <- g2[["images", nm]][[1L]]@raster_object
            expect_identical(terra::nlyr(r2), terra::nlyr(imgs[[nm]]))
            expect_equal(terra::values(r2), terra::values(imgs[[nm]]),
                ignore_attr = TRUE, tolerance = 1e-6)
        }
        # integer images are written as integers
        dts <- vapply(c("rgb", "mif", "mem", "ops"), function(nm) {
            unique(terra::datatype(terra::rast(
                g2[["images", nm]][[1L]]@file_path)))
        }, character(1L))
        expect_identical(unname(dts), c("INT1U", "INT2U", "INT2U", "INT1U"))
    })
})
