# image building blocks ####
#
# Small, composable pieces for analysing image pixels in a giotto object's
# coordinate frame:
#   pixelSize()      object units (microns) per image pixel, per axis
#   imageTilePlan()  fixed-size tiles centred on points or polygons, as a
#                    tilework plan on the image's own raster
#
# Image classes keep their raster untouched: a giottoAffineImage maps raster
# coordinates to object coordinates through its affine, so these blocks map
# object-frame inputs (centres, polygons) into the raster's frame with
# affine(inv = TRUE) instead of resampling pixels. Tiling, window reads and
# masks are tilework's job.


#' @title Pixel size of an image
#' @name pixelSize
#' @description
#' The size of one image pixel in the object's units (usually microns), along
#' the object's x and y axes. For a `giottoLargeImage` this is the raster's
#' resolution, since its extent is in the object's units. For a
#' `giottoAffineImage` the raster stays on its own pixel grid and the affine
#' places it: the pixel size is the scale of the affine's linear part times
#' the raster's resolution, taken from the same decomposition into rotation,
#' shear and scale that [affine()] objects store (absolute values, so flips
#' do not change it).
#'
#' Image building blocks such as [imageTilePlan()] use it to convert sizes in
#' microns to pixels and to check that pixels are square.
#' @param x a `giottoLargeImage` or `giottoAffineImage`
#' @returns named numeric `c(x = , y = )`. Equal values mean square pixels
#'   in the object's frame.
#' @examples
#' r <- terra::rast(nrows = 10, ncols = 20, vals = 1, ext = c(0, 10, 0, 5))
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' pixelSize(img)
#' pixelSize(affine(img, diag(c(2, 2))))
#' @family image building blocks
#' @export
pixelSize <- function(x) {
    if (!inherits(x, c("giottoLargeImage", "giottoAffineImage"))) {
        stop("[pixelSize] x must be a giottoLargeImage or giottoAffineImage",
            call. = FALSE)
    }
    res <- terra::res(x@raster_object)
    if (!inherits(x, "giottoAffineImage")) {
        return(c(x = res[[1L]], y = res[[2L]]))
    }
    # scale of the transform applied to raster units
    lin <- x@affine$affine[1:2, 1:2] %*% diag(res, 2L)
    s <- abs(.decomp_affine(lin)$scale)
    c(x = s[["x"]], y = s[["y"]])
}


#' @title Tiles of an image centred on polygons or points
#' @name imageTilePlan
#' @description
#' `imageTilePlan()` plans square tiles of a Giotto image, each centred on a
#' polygon (its centroid) or a point given in the object's frame, at the
#' image's own resolution. `imageTileApply()` then reads the image in
#' windows (one per block of nearby tiles), cuts the tiles and, for
#' polygons, their masks, and calls a function on each batch.
#'
#' The tiling is \pkg{tilework}'s ([tilework::pointTilePlan()],
#' [tilework::blockGroup()], [tilework::cutTiles()]); these functions only put
#' a Giotto image and polygons into the raster's own frame. For a
#' `giottoAffineImage` the centres and polygons are mapped into the
#' untransformed raster with `affine(inv = TRUE)`, so pixels are never
#' resampled. Tiles are square in pixels, so the image's pixels must be
#' square in the object's frame (see [pixelSize()]).
#' @param image a `giottoLargeImage` or `giottoAffineImage`
#' @param polygons a `giottoPolygon` (or polygon `SpatVector` with a
#'   `poly_ID` column) in the object's frame: one tile per polygon, centred
#'   on its centroid, with a mask
#' @param centers alternative to `polygons`: a two-column matrix of x, y
#'   centres in the object's frame (row names become tile IDs); no masks
#' @param tile_um numeric. side of the tile in the object's units (microns).
#'   Rounded to an odd number of pixels, so the centre pixel is the middle.
#' @param channels image layers (names or indices). `NULL` (default) = all,
#'   or RGB when `rgb = TRUE`.
#' @param rgb logical. Return tiles as RGB 0-255 integers (a single channel
#'   repeated, only the first three of more used), white outside the image.
#'   Values are rescaled from `value_range` to 0-255, so 16-bit and float
#'   images give the same tiles as their 8-bit equivalent.
#' @param value_range numeric `c(min, max)` mapped to 0-255 when `rgb = TRUE`.
#'   Default [imageValueRange()] of the image.
#' @param fill value outside the image. Default 255 for `rgb`, else `NA`.
#' @param tol relative tolerance for square pixels (default 1%)
#' @returns `imageTilePlan()`: an `imageTilePlan` list with `plan` (a
#'   tilework `pointTilePlan`), `raster`, `lyr`, `channels`, `ids`,
#'   `polygons` (in the raster's frame, field `.idx`), `um_per_px`,
#'   `tile_px`, `rgb` and `fill`.
#' @examples
#' r <- terra::rast(nrows = 100, ncols = 100, nlyrs = 3, vals = 1,
#'     ext = c(0, 50, 0, 50))
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' tp <- imageTilePlan(img, centers = cbind(x = c(10, 40), y = c(20, 30)),
#'     tile_um = 10)
#' tp
#' sizes <- imageTileApply(tp, function(k, tiles, masks) dim(tiles))
#' @family image building blocks
#' @export
imageTilePlan <- function(image, polygons = NULL, centers = NULL, tile_um,
        channels = NULL, rgb = FALSE, fill = NULL, value_range = NULL,
        tol = 0.01) {
    package_check("tilework", repository = "github:drieslab/tilework")
    if (!inherits(image, c("giottoLargeImage", "giottoAffineImage"))) {
        stop("[imageTilePlan] image must be a giottoLargeImage or ",
            "giottoAffineImage", call. = FALSE)
    }
    checkmate::assert_number(tile_um, lower = 0)
    checkmate::assert_flag(rgb)
    if (rgb) {
        value_range <- value_range %null% imageValueRange(image)
        .check_value_range(value_range, "imageTilePlan")
    } else {
        value_range <- NULL
    }
    if (is.null(polygons) == is.null(centers)) {
        stop("[imageTilePlan] give either polygons or centers", call. = FALSE)
    }

    um <- pixelSize(image)
    if (abs(um[[1L]] / um[[2L]] - 1) > tol) {
        stop(sprintf(paste("[imageTilePlan] tiles need square pixels, but",
            "the image's pixels are %.4g x %.4g in the object's units",
            "(unequal scale or shear in its transform)."), um[[1L]], um[[2L]]),
            call. = FALSE)
    }
    um_per_px <- mean(um)
    tile_px <- max(1L, as.integer(round(tile_um / um_per_px)))
    if (tile_px %% 2L == 0L) tile_px <- tile_px + 1L

    r <- image@raster_object
    nms <- names(r)
    if (is.null(nms) || anyDuplicated(nms) || !all(nzchar(nms))) {
        nms <- sprintf("channel_%d", seq_len(terra::nlyr(r)))
    }
    lyr <- .image_tile_lyr(channels, nms, rgb)
    is_aff <- inherits(image, "giottoAffineImage")

    if (!is.null(polygons)) {
        if (inherits(polygons, "SpatVector")) {
            polygons <- createGiottoPolygon(polygons, verbose = FALSE)
        }
        checkmate::assert_class(polygons, "giottoPolygon")
        ids <- polygons[]$poly_ID
        pr <- if (is_aff) affine(polygons, image@affine, inv = TRUE)[] else
            polygons[]
        pr <- pr[, "poly_ID"]
        pr$.idx <- seq_along(ids)
        xy <- terra::crds(terra::centroids(pr))
    } else {
        centers <- as.matrix(centers)
        checkmate::assert_matrix(centers, mode = "numeric", ncols = 2L)
        ids <- rownames(centers) %null% as.character(seq_len(nrow(centers)))
        pr <- NULL
        xy <- centers
        if (is_aff) {
            inv <- solve(image@affine$affine)
            xy <- t(inv %*% rbind(t(centers), 1))[, 1:2, drop = FALSE]
        }
    }

    plan <- tilework::pointTilePlan(input = "spatial", output = "pixel",
        coords = unname(as.matrix(xy[, 1:2, drop = FALSE])),
        width = tile_px, height = tile_px)
    plan$rast_dims <- dim(r)[1:2]
    plan$extent <- terra::ext(r)

    structure(list(plan = plan, raster = r, lyr = lyr, channels = nms[lyr],
        ids = ids, polygons = pr, um_per_px = um_per_px, tile_px = tile_px,
        rgb = rgb, fill = fill %null% (if (rgb) 255L else NA),
        value_range = value_range),
        class = "imageTilePlan")
}

# layer indices to read
.image_tile_lyr <- function(channels, nms, rgb) {
    if (is.null(channels)) {
        if (!rgb) return(seq_along(nms))
        return(if (length(nms) >= 3L) 1:3 else rep(1L, 3L))
    }
    idx <- if (is.numeric(channels)) as.integer(channels) else
        match(channels, nms)
    bad <- is.na(idx) | idx < 1L | idx > length(nms)
    if (any(bad)) {
        stop("[imageTilePlan] channels not in the image: ",
            toString(channels[bad]), ". It has: ", toString(nms),
            call. = FALSE)
    }
    idx
}

#' @export
print.imageTilePlan <- function(x, ...) {
    cat(sprintf("<imageTilePlan> %d tiles of %d px (%.4g units per px)%s\n",
        length(x$ids), x$tile_px, x$um_per_px,
        if (is.null(x$polygons)) "" else ", with polygon masks"))
    cat("channels:", toString(x$channels), if (x$rgb) "(RGB)", "\n")
    invisible(x)
}

#' @rdname imageTilePlan
#' @param x an `imageTilePlan`
#' @param FUN `function(k, tiles, masks)`: `k` the tile indices of the batch
#'   (into `x$ids`), `tiles` an array tiles x pixels x pixels x channels
#'   (row 1 = top), `masks` a logical array tiles x pixels x pixels (each
#'   tile's own polygon; `NULL` without polygons)
#' @param batch_size integer. tiles per call of `FUN`
#' @param block integer. tiles whose centres fall in the same `block` x
#'   `block` pixel square are cut from one window read
#' @param parallel logical. `FALSE` (default) runs in this session whatever
#'   the parallel settings, which suits `FUN`s that hold a model (such as a
#'   Python object). `TRUE` uses tilework's parallel backend (by default the
#'   current `future::plan()`): blocks are processed on workers, and `FUN`
#'   must work there.
#' @returns `imageTileApply()`: list of `FUN`'s results, one per batch, in
#'   block order
#' @export
imageTileApply <- function(x, FUN, batch_size = 64L, block = 2048L,
        parallel = FALSE) {
    package_check("tilework", repository = "github:drieslab/tilework")
    checkmate::assert_class(x, "imageTilePlan")
    checkmate::assert_function(FUN)
    checkmate::assert_int(batch_size, lower = 1L)
    checkmate::assert_int(block, lower = 1L)
    checkmate::assert_flag(parallel)
    r <- x$raster
    tg <- tilework::blockGroup(x$plan, block = block, raster = r)
    if (length(tg@groups) == 0L) return(list())

    # the raster is reopened from its file in each worker; in-memory data
    # (and the polygons) travel as packed terra objects
    rx <- if (all(nzchar(terra::sources(r)))) r else .tile_token(r)
    fill <- x$fill
    rgb <- x$rgb
    vr <- x$value_range %null% c(0, 255)
    prep <- function(tiles) .tile_rgb(tiles, vr, fill, rgb)
    a <- list(rx, tiles = tg, merge_read = TRUE, batch_size = batch_size,
        get_params_x = list(lyr = x$lyr, fill = if (rgb) NA else fill),
        simplify = TRUE)
    if (!parallel) a$parallel_params <- list(method = "sequential")
    if (is.null(x$polygons)) {
        a$FUN <- function(tiles, .I) FUN(.I, prep(tiles), NULL)
    } else {
        a$y <- .tile_token(x$polygons)
        a$get_params_y <- list(field = ".idx", background = 0L)
        # labels hold polygon indices; the first dimension is the tile, so
        # `.I` recycles per tile
        a$FUN <- function(tiles, labels, .I) {
            FUN(.I, prep(tiles), labels == .I)
        }
    }
    do.call(tilework::tileApply, a)
}

# RGB tiles as 0-255 integers: `value_range` mapped to 0-255 (values outside
# clipped), NA pixels inside the image set to `fill`
.tile_rgb <- function(tiles, value_range, fill, rgb = TRUE) {
    if (!rgb) return(tiles)
    if (!identical(as.numeric(value_range), c(0, 255))) {
        tiles <- (tiles - value_range[[1L]]) *
            (255 / (value_range[[2L]] - value_range[[1L]]))
        tiles[] <- pmin(pmax(tiles, 0), 255)
    }
    # NA pixels inside the image are rare: test before allocating
    if (anyNA(tiles)) tiles[is.na(tiles)] <- fill
    if (!is.integer(tiles)) {
        tiles <- round(tiles)
        storage.mode(tiles) <- "integer"
    }
    tiles
}

# a terra object as a tilework token, packed so it can travel to workers
.tile_token <- function(x) {
    methods::new(methods::getClass("token", where = asNamespace("tilework")),
        data = terra::wrap(x))
}
