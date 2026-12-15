#' @include generics.R
#' @include classes-images.R
NULL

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
#' @param ... additional params to pass
#' @returns named numeric `c(x = , y = )`. Equal values mean square pixels
#'   in the object's frame.
#' @examples
#' r <- terra::rast(nrows = 10, ncols = 20, vals = 1, ext = c(0, 10, 0, 5))
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' pixelSize(img)
#' pixelSize(affine(img, diag(c(2, 2))))
#' @family image building blocks
NULL

#' @rdname pixelSize
#' @export
setMethod("pixelSize", signature("giottoLargeImage"), function(x, ...) {
    res <- terra::res(x[])
    c(x = res[[1L]], y = res[[2L]])
})

#' @rdname pixelSize
#' @export
setMethod("pixelSize", signature("giottoAffineImage"), function(x, ...) {
    # scale of the transform applied to raster units
    lin <- affine(x)[][1:2, 1:2] %*% diag(terra::res(x[]), 2L)
    s <- abs(.decomp_affine(lin)$scale)
    c(x = s[["x"]], y = s[["y"]])
})


#' @title Layer indices of an image
#' @name imageLayerIndex
#' @description
#' Resolve layers given by name or index to layer indices of an image, with
#' an error naming the image's layers when one is not there. Layers without
#' unique names are called `channel_<i>`.
#' @param x a `giottoLargeImage` or `SpatRaster`
#' @param layers character (names) or integer (indices). `NULL`: all.
#' @param ... additional params to pass
#' @returns integer layer indices; attribute `"names"` holds the resolved
#'   layer names of the image.
#' @examples
#' r <- terra::rast(nrows = 2, ncols = 2, nlyrs = 3, vals = 1:12)
#' names(r) <- c("DAPI", "CD3", "CD8")
#' imageLayerIndex(r, c("CD8", "DAPI"))
#' @family image building blocks
NULL

#' @rdname imageLayerIndex
#' @export
setMethod("imageLayerIndex", signature("giottoLargeImage"),
    function(x, layers = NULL, ...) imageLayerIndex(x[], layers)
)

#' @rdname imageLayerIndex
#' @export
setMethod("imageLayerIndex", signature("SpatRaster"),
    function(x, layers = NULL, ...) {
        nms <- .image_layer_names(x)
        if (is.null(layers)) return(stats::setNames(seq_along(nms), nms))
        idx <- if (is.numeric(layers)) as.integer(layers) else
            match(layers, nms)
        bad <- is.na(idx) | idx < 1L | idx > length(nms)
        if (any(bad)) {
            stop("[imageLayerIndex] layers not in the image: ",
                toString(layers[bad]), ". It has: ", toString(nms),
                call. = FALSE)
        }
        stats::setNames(idx, nms[idx])
    }
)

# layer names, `channel_<i>` unless unique and non-empty
.image_layer_names <- function(r) {
    nms <- names(r)
    if (is.null(nms) || anyDuplicated(nms) || !all(nzchar(nms))) {
        nms <- sprintf("channel_%d", seq_len(terra::nlyr(r)))
    }
    nms
}


# imageTilePlan ####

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
#' [tilework::pointTileApply()]); these functions only put a Giotto image
#' and polygons into the raster's own frame. For a `giottoAffineImage` the
#' centres and polygons are mapped into the untransformed raster with
#' `affine(inv = TRUE)`, so pixels are never resampled. Tiles are square in
#' pixels, so the image's pixels must be square in the object's frame (see
#' [pixelSize()]).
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
#' @param fill value outside the image. Default 255 for `rgb`, else `NA`.
#' @param value_range numeric `c(min, max)` mapped to 0-255 when `rgb = TRUE`.
#'   Default [imageValueRange()] of the image.
#' @param tol relative tolerance for square pixels (default 1%)
#' @param ... additional params to pass
#' @returns `imageTilePlan()`: an `imageTilePlan` object. Its fields, read
#'   with `$`: `plan` (a tilework `pointTilePlan`), `raster`, `lyr`,
#'   `channels`, `ids`, `polygons` (in the raster's frame, field `.idx`),
#'   `um_per_px`, `tile_px`, `rgb`, `fill` and `value_range` (`NULL` unless
#'   `rgb`).
#' @examples
#' r <- terra::rast(nrows = 100, ncols = 100, nlyrs = 3, vals = 1,
#'     ext = c(0, 50, 0, 50))
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' tp <- imageTilePlan(img, centers = cbind(x = c(10, 40), y = c(20, 30)),
#'     tile_um = 10)
#' tp
#' sizes <- imageTileApply(tp, function(k, tiles, masks) dim(tiles))
#' @family image building blocks
NULL

#' @rdname imageTilePlan
#' @exportClass imageTilePlan
setClass("imageTilePlan", slots = list(
    plan = "ANY", raster = "ANY", lyr = "integer", channels = "character",
    ids = "character", polygons = "ANY", um_per_px = "numeric",
    tile_px = "integer", rgb = "logical", fill = "ANY", value_range = "ANY"
))

#' @rdname imageTilePlan
#' @param name field name
#' @export
setMethod("$", signature("imageTilePlan"), function(x, name) {
    methods::slot(x, name)
})

#' @export
.DollarNames.imageTilePlan <- function(x, pattern) {
    methods::slotNames("imageTilePlan")
}

#' @rdname imageTilePlan
#' @param object an `imageTilePlan`
#' @export
setMethod("show", signature("imageTilePlan"), function(object) {
    cat(sprintf("<imageTilePlan> %d tiles of %d px (%.4g units per px)%s\n",
        length(object@ids), object@tile_px, object@um_per_px,
        if (is.null(object@polygons)) "" else ", with polygon masks"))
    cat("channels:", toString(object@channels), if (object@rgb) "(RGB)",
        "\n")
    invisible(object)
})

#' @rdname imageTilePlan
#' @export
setMethod("imageTilePlan", signature("giottoLargeImage"),
    function(image, polygons = NULL, centers = NULL, tile_um,
        channels = NULL, rgb = FALSE, fill = NULL, value_range = NULL,
        tol = 0.01, ...) {
    .tilework_check()
    checkmate::assert_number(tile_um, lower = 0)
    checkmate::assert_flag(rgb)
    if (rgb) {
        value_range <- value_range %null% imageValueRange(image)
        .check_value_range(as.numeric(value_range), "imageTilePlan")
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

    r <- image[]
    nms <- .image_layer_names(r)
    lyr <- if (is.null(channels) && rgb) {
        if (length(nms) >= 3L) 1:3 else rep(1L, 3L)
    } else {
        unname(imageLayerIndex(r, channels))
    }
    # into the raster's own frame
    to_raster <- function(v) {
        if (inherits(image, "giottoAffineImage")) {
            affine(v, affine(image), inv = TRUE)
        } else {
            v
        }
    }

    if (!is.null(polygons)) {
        if (inherits(polygons, "SpatVector")) {
            polygons <- createGiottoPolygon(polygons, verbose = FALSE)
        }
        checkmate::assert_class(polygons, "giottoPolygon")
        ids <- polygons[]$poly_ID
        pr <- to_raster(polygons)[][, "poly_ID"]
        pr$.idx <- seq_along(ids)
        xy <- terra::crds(terra::centroids(pr))
    } else {
        centers <- as.matrix(centers)
        checkmate::assert_matrix(centers, mode = "numeric", ncols = 2L)
        ids <- rownames(centers) %null% as.character(seq_len(nrow(centers)))
        pr <- NULL
        xy <- terra::crds(to_raster(terra::vect(unname(centers))))
    }

    plan <- tilework::pointTilePlan(input = "spatial", output = "pixel",
        coords = unname(as.matrix(xy[, 1:2, drop = FALSE])),
        width = tile_px, height = tile_px)

    methods::new("imageTilePlan", plan = plan, raster = r,
        lyr = as.integer(lyr), channels = nms[lyr], ids = as.character(ids),
        polygons = pr, um_per_px = um_per_px, tile_px = tile_px, rgb = rgb,
        fill = fill %null% (if (rgb) 255L else NA),
        value_range = value_range)
})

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
setMethod("imageTileApply", signature("imageTilePlan", "function"),
    function(x, FUN, batch_size = 64L, block = 2048L, parallel = FALSE,
        ...) {
    .tilework_check()
    checkmate::assert_int(batch_size, lower = 1L)
    checkmate::assert_int(block, lower = 1L)
    checkmate::assert_flag(parallel)
    vr <- x@value_range %null% c(0, 255)
    rgb <- x@rgb
    fill <- x@fill
    # RGB tiles read NA outside the image and get the fill after rescaling
    tilework::pointTileApply(x@raster, x@plan,
        FUN = function(tiles, masks, i) {
            FUN(i, .tile_rgb(tiles, vr, fill, rgb), masks)
        },
        y = x@polygons, field = ".idx", lyr = x@lyr,
        fill = if (rgb) NA else fill, batch_size = batch_size, block = block,
        parallel_params = if (parallel) list() else list(method = "sequential"))
})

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

.tilework_check <- function() {
    package_check("tilework", repository = "github:drieslab/tilework")
    if (utils::packageVersion("tilework") < "1.0.0.9006") {
        stop("[image tiles] needs tilework >= 1.0.0.9006: ",
            "remotes::install_github(\"drieslab/tilework\")", call. = FALSE)
    }
}


# imageDownsample ####

#' @title Downsample an image window by block means
#' @name imageDownsample
#' @description
#' Reads a window of an image and averages it over blocks of `fact` x `fact`
#' pixels, giving a small in-memory raster of the same window, for example
#' an H&E overview to draw under spots or cells in a figure.
#'
#' The window is read in strips of `fact` rows with [terra::readValues()],
#' one sequential pass from top to bottom, and the block means are taken in
#' R. The result is the same on every run. A single large PNG or JPEG has no
#' random access in GDAL, and [terra::crop()] or [terra::aggregate()] on one
#' can return values that depend on how terra splits the work into chunks
#' (bands partly `NA`).
#'
#' `ext` is snapped to the nearest pixel edges and clipped to the image.
#' Blocks that do not hold `fact` x `fact` pixels, along the right and bottom
#' edges of the window, are `NA`, as with `terra::aggregate(na.rm = FALSE)`.
#' Block means are taken on the raster's own pixel grid, so a
#' `giottoAffineImage` is not supported.
#' @param x a `giottoLargeImage` or `SpatRaster`
#' @param ext the window: a `SpatExtent` or numeric `c(xmin, xmax, ymin,
#'   ymax)` in the image's coordinates. `NULL` (default): the whole image.
#' @param fact integer. Block size in pixels. `NULL` (default): the smallest
#'   block size that keeps the result at most `max_px` pixels wide and high.
#' @param max_px integer. Largest width or height of the result, used when
#'   `fact` is `NULL`.
#' @param layers layers to keep (names or indices, see [imageLayerIndex()]).
#'   `NULL` (default): all.
#' @param ... additional params to pass
#' @returns an in-memory `SpatRaster` of block means, with the window's
#'   extent (extended to whole blocks) and the image's layer names.
#' @examples
#' r <- terra::rast(nrows = 60, ncols = 80, nlyrs = 3, vals = 1,
#'     ext = c(0, 80, 0, 60))
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' small <- imageDownsample(img, ext = c(10, 50, 0, 40), fact = 4)
#' small
#' # as a PNG: values 0-255 to 0-1
#' # png::writePNG(terra::as.array(small) / 255, "overview.png")
#' @family image building blocks
NULL

#' @rdname imageDownsample
#' @export
setMethod("imageDownsample", signature("giottoLargeImage"), function(x, ...) {
    imageDownsample(x[], ...)
})

#' @rdname imageDownsample
#' @export
setMethod("imageDownsample", signature("giottoAffineImage"), function(x, ...) {
    stop("[imageDownsample] a giottoAffineImage is drawn through its affine ",
        "transform; block means are only defined on the raster's own grid. ",
        "Use the raster (x[]) and its own coordinates.", call. = FALSE)
})

#' @rdname imageDownsample
#' @export
setMethod("imageDownsample", signature("SpatRaster"),
    function(x, ext = NULL, fact = NULL, max_px = 2000L, layers = NULL,
        ...) {
    checkmate::assert_count(fact, positive = TRUE, null.ok = TRUE)
    checkmate::assert_count(max_px, positive = TRUE)
    lyr <- imageLayerIndex(x, layers)

    # window: snapped to pixel edges, clipped to the image
    e <- if (is.null(ext)) terra::ext(x) else
        terra::align(terra::ext(ext), x, snap = "near")
    e <- terra::intersect(e, terra::ext(x))
    if (is.null(e)) {
        stop("[imageDownsample] `ext` does not overlap the image.",
            call. = FALSE)
    }
    rs <- terra::res(x)
    c0 <- terra::colFromX(x, terra::xmin(e) + rs[[1L]] / 2)
    c1 <- terra::colFromX(x, terra::xmax(e) - rs[[1L]] / 2)
    r0 <- terra::rowFromY(x, terra::ymax(e) - rs[[2L]] / 2)
    r1 <- terra::rowFromY(x, terra::ymin(e) + rs[[2L]] / 2)
    if (anyNA(c(c0, c1, r0, r1)) || c1 < c0 || r1 < r0) {
        stop("[imageDownsample] `ext` holds no whole pixel of the image.",
            call. = FALSE)
    }
    nc <- c1 - c0 + 1L
    nr <- r1 - r0 + 1L
    fact <- fact %null% max(1L, as.integer(ceiling(max(nr, nc) / max_px)))
    oc <- as.integer(ceiling(nc / fact))
    orow <- as.integer(ceiling(nr / fact))

    # column -> block; blocks narrower than `fact` (right edge) become NA
    gcol <- rep(seq_len(oc), each = fact)[seq_len(nc)]
    ncol_block <- tabulate(gcol, oc)
    out <- array(NA_real_, c(orow, oc, length(lyr)))
    terra::readStart(x)
    on.exit(terra::readStop(x), add = TRUE)
    for (i in seq_len(orow)) {
        row <- r0 + (i - 1L) * fact
        n <- min(fact, r1 - row + 1L)
        v <- terra::readValues(x, row = row, nrows = n, col = c0,
            ncols = nc, mat = TRUE)  # (n * nc) x layers, row-major cells
        if (n < fact) next            # bottom edge: incomplete blocks stay NA
        for (b in seq_along(lyr)) {
            m <- matrix(v[, lyr[[b]]], nrow = n, byrow = TRUE)
            mu <- rowSums(rowsum(t(m), gcol, reorder = TRUE)) /
                (n * ncol_block)
            mu[ncol_block < fact] <- NA
            out[i, , b] <- mu
        }
    }

    res <- terra::rast(nrows = orow, ncols = oc, nlyrs = length(lyr),
        extent = terra::ext(
            terra::xmin(x) + (c0 - 1L) * rs[[1L]],
            terra::xmin(x) + (c0 - 1L + oc * fact) * rs[[1L]],
            terra::ymax(x) - (r0 - 1L + orow * fact) * rs[[2L]],
            terra::ymax(x) - (r0 - 1L) * rs[[2L]]),
        crs = terra::crs(x))
    terra::values(res) <- vapply(seq_along(lyr),
        function(b) as.vector(t(out[, , b])), numeric(orow * oc))
    names(res) <- names(lyr)
    res
})
