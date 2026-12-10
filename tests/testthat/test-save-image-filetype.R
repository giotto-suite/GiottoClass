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

describe(".save_image_filetype", {
    it("keeps PNG only where PNG is lossless", {
        expect_identical(.save_image_filetype(.sif_img(3, "INT1U")), "PNG")
        expect_identical(.save_image_filetype(.sif_img(1, "INT2U")), "PNG")
        expect_identical(.save_image_filetype(.sif_img(31, "INT2U")), "COG")
        expect_identical(.save_image_filetype(.sif_img(3, "FLT4S")), "COG")
    })
    it("leaves an explicit file type alone", {
        expect_identical(.save_image_filetype(.sif_img(31, "INT2U"), "PNG"),
            "PNG")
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
            flt = .sif_img(3, "FLT4S", na = TRUE)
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
    })
})
