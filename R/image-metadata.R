#' @include generics.R
#' @include classes-images.R
NULL

# Image metadata ####
#
# What a giottoLargeImage knows about itself beyond its pixels and extent:
#   um_per_px  physical size of one pixel of the raster as read, in
#              micrometres (x, y), or NULL when unknown. This is a property of
#              the acquisition, independent of the coordinate frame the image
#              is placed in (`pixelSize()` gives map units per pixel).
#   channels   data.frame with one row per layer: `name` (the layer names)
#              plus whatever the file describes (OME `Channel` attributes such
#              as `Fluor`, `EmissionWavelength`, `ExposureTime`).
#   level      overview (pyramid) level read: 0 is full resolution.
#   history    list of processing steps that produced the pixels, appended by
#              the functions that write new images.
# Stored in the `metadata` slot; read and set with imageMetadata().

#' @title Image metadata
#' @name imageMetadata
#' @description
#' Get or set the metadata of a `giottoLargeImage`: its physical pixel size,
#' a table describing its channels, the pyramid level it was read from and
#' the processing history of its pixels.
#'
#' `createGiottoLargeImage()` fills it from OME-XML when the file has it.
#' @param x a `giottoLargeImage` (or `giottoAffineImage`)
#' @param value list with any of the fields below. Fields not given are
#'   kept.
#' @param ... additional params to pass
#' @returns For the getter, a list with
#'   * `um_per_px`: numeric (x, y) micrometres per pixel of the raster as
#'     read, or `NULL` when unknown. Independent of the coordinate frame;
#'     [pixelSize()] gives map units per pixel.
#'   * `channels`: data.frame with a `name` column (the layer names, always
#'     current) and any further per-channel columns. After the layers are
#'     subset or reordered, rows follow them by name.
#'   * `level`: integer, the overview level read (0 = full resolution).
#'   * `history`: list of processing records.
#'   * any other fields that were set, such as `value_range` (see
#'     [imageValueRange()]).
#'
#' The setter returns `x`. Setting `channels` with a `name` column renames
#' the layers.
#' @seealso [imageLevels()], [pixelSize()]
#' @examples
#' r <- terra::rast(nrows = 10, ncols = 10, nlyrs = 2, vals = runif(200))
#' names(r) <- c("DAPI", "CD3")
#' img <- createGiottoLargeImage(r, use_rast_ext = TRUE, verbose = FALSE)
#' imageMetadata(img) <- list(um_per_px = 0.5)
#' imageMetadata(img)
NULL

#' @rdname imageMetadata
#' @export
setMethod("imageMetadata", signature("giottoLargeImage"), function(x, ...) {
    md <- .image_metadata_slot(x)
    nm <- names(x@raster_object)
    ch <- .image_channel_table(md$channels, nm)
    core <- list(um_per_px = md$um_per_px, channels = ch,
        level = md$level %null% 0L, history = md$history %null% list())
    c(core, md[setdiff(names(md), names(core))])
})

#' @rdname imageMetadata
#' @export
setMethod("imageMetadata<-", signature("giottoLargeImage"),
    function(x, ..., value) {
        checkmate::assert_list(value, names = "unique")
        md <- .image_metadata_slot(x)
        if ("um_per_px" %in% names(value) && !is.null(value$um_per_px)) {
            checkmate::assert_numeric(value$um_per_px, lower = 0,
                finite = TRUE, any.missing = FALSE, min.len = 1L,
                max.len = 2L)
            value$um_per_px <- rep_len(as.numeric(value$um_per_px), 2L)
        }
        if ("level" %in% names(value)) {
            checkmate::assert_int(value$level, lower = 0L)
            value$level <- as.integer(value$level)
        }
        if ("history" %in% names(value)) {
            checkmate::assert_list(value$history)
        }
        if ("value_range" %in% names(value) && !is.null(value$value_range)) {
            .check_value_range(value$value_range, "imageMetadata")
            value$value_range <- as.numeric(value$value_range)
        }
        if ("channels" %in% names(value) && !is.null(value$channels)) {
            ch <- as.data.frame(value$channels)
            nl <- terra::nlyr(x@raster_object)
            if (nrow(ch) != nl) {
                stop(wrap_txt("imageMetadata: `channels` needs one row per",
                    "layer (", nl, ")"), call. = FALSE)
            }
            if ("name" %in% names(ch)) {
                names(x@raster_object) <- as.character(ch$name)
            } else {
                ch$name <- names(x@raster_object)
            }
            value$channels <- ch
        }
        md[names(value)] <- value
        x@metadata <- md
        x
    }
)

# imageFile ####

#' @title Image file
#' @name imageFile
#' @description
#' The file a `giottoLargeImage` was read from, which [reconnect()] and
#' [imageLevels()] use. Set it when the raster is replaced by one read from
#' another file.
#' @param x a `giottoLargeImage`
#' @param value character. path of the file
#' @param ... additional params to pass
#' @returns The getter: the path, or `NULL` for an image not read from a
#'   file. The setter: `x`.
#' @examples
#' f <- tempfile(fileext = ".tif")
#' terra::writeRaster(terra::rast(nrows = 5, ncols = 5, vals = 1:25), f)
#' img <- createGiottoLargeImage(f, verbose = FALSE)
#' imageFile(img)
NULL

#' @rdname imageFile
#' @export
setMethod("imageFile", signature("giottoLargeImage"), function(x, ...) {
    x@file_path
})

#' @rdname imageFile
#' @export
setMethod("imageFile<-", signature("giottoLargeImage"),
    function(x, ..., value) {
        if (!is.null(value)) checkmate::assert_string(value)
        x@file_path <- value
        x
    }
)


# imageValueRange ####

#' @title Value range of an image
#' @name imageValueRange
#' @description
#' The range of values an image's pixels can take: what black and white (or
#' no and full signal) are. Image processing, tiles for image models and
#' exports scale pixel values with it, so an 8-bit, 16-bit or float image is
#' treated the same way.
#'
#' In order of precedence:
#' 1. `imageMetadata(x)$value_range`, when set (for example a 16-bit file
#'    that holds 12-bit camera data: `list(value_range = c(0, 4095))`).
#' 2. The full range of the file's integer data type (`0..255` for uint8,
#'    `0..65535` for uint16, and so on).
#' 3. For integer values without a stored type (in-memory rasters): the
#'    smallest of the 8, 16 or 32-bit unsigned ranges that holds them.
#' 4. For floating point values: `0..1` when the values lie within it, else
#'    their minimum and maximum (from terra's stored statistics or, for
#'    large images, a sample).
#' @param x a `giottoLargeImage` or `SpatRaster`
#' @param ... additional params to pass
#' @returns numeric `c(min, max)` with attribute `"integer"`: whether the
#'   pixels hold integers (an integer file type or integer values; for a set
#'   `value_range`, whether its ends are whole numbers).
#' @seealso [imageMetadata()]
#' @examples
#' r <- terra::rast(nrows = 10, ncols = 10, vals = sample(0:200, 100, TRUE))
#' imageValueRange(r)
#' imageValueRange(r / 200)
#' @rdname imageValueRange
#' @export
setMethod("imageValueRange", signature("giottoLargeImage"), function(x, ...) {
    vr <- .image_metadata_slot(x)$value_range
    if (!is.null(vr)) {
        return(structure(vr, integer = all(vr == round(vr)) &&
            !isTRUE(x@is_int == FALSE)))
    }
    mm <- c(x@min_intensity, x@max_intensity)
    is_int <- x@is_int
    if (length(mm) != 2L || anyNA(mm) || !length(is_int) || is.na(is_int)) {
        mm <- is_int <- NULL
    }
    .raster_value_range(x@raster_object, minmax = mm, is_int = is_int)
})

#' @rdname imageValueRange
#' @export
setMethod("imageValueRange", signature("SpatRaster"), function(x, ...) {
    .raster_value_range(x)
})

# full ranges of terra's integer data types
.int_type_range <- list(
    INT1U = c(0, 255), INT2U = c(0, 65535), INT4U = c(0, 2^32 - 1),
    INT1S = c(-128, 127), INT2S = c(-32768, 32767),
    INT4S = c(-2^31, 2^31 - 1)
)

# `minmax` and `is_int` as stored by giottoLargeImage, else computed here
.raster_value_range <- function(r, minmax = NULL, is_int = NULL) {
    dt <- unique(terra::datatype(r))
    if (length(dt) == 1L && dt %in% names(.int_type_range)) {
        return(structure(.int_type_range[[dt]], integer = TRUE))
    }
    if (is.null(minmax) || is.null(is_int)) {
        sv <- .spatraster_sample_values(r)
        minmax <- unname(.spatraster_intensity_range(r, sv))
        is_int <- .spatraster_is_int(r, sv)
    }
    minmax <- as.numeric(minmax)
    is_int <- isTRUE(is_int)
    out <- minmax
    if (is_int && minmax[[1L]] >= 0) {
        bits <- c(8, 16, 32)
        b <- bits[which(2^bits - 1 >= minmax[[2L]])[1L]]
        if (!is.na(b)) out <- c(0, 2^b - 1)
    } else if (minmax[[1L]] >= 0 && minmax[[2L]] <= 1) {
        out <- c(0, 1)
    } else if (minmax[[2L]] <= minmax[[1L]]) {
        out <- c(minmax[[1L]], minmax[[1L]] + 1)
    }
    structure(out, integer = is_int)
}

.check_value_range <- function(x, fn) {
    if (!is.numeric(x) || length(x) != 2L || anyNA(x) || !all(is.finite(x)) ||
            x[[2L]] <= x[[1L]]) {
        stop("[", fn, "] `value_range` must be two finite numbers, ",
            "min < max", call. = FALSE)
    }
    invisible(x)
}


# The stored channel table for the current layers `nm`: rows matched by
# name when the layers were subset or reordered, by position when they were
# renamed (same count), else a table of names only.
.image_channel_table <- function(ch, nm) {
    if (is.null(ch) || !nrow(ch)) return(data.frame(name = nm))
    if ("name" %in% names(ch)) {
        i <- match(nm, ch$name)
        if (!anyNA(i)) {
            ch <- ch[i, , drop = FALSE]
            rownames(ch) <- NULL
            return(ch)
        }
    }
    if (nrow(ch) == length(nm)) {
        ch$name <- nm
        return(ch)
    }
    data.frame(name = nm)
}

# metadata slot of `x`, empty for objects made before the slot existed
.image_metadata_slot <- function(x) {
    md <- attr(x, "metadata")
    if (is.null(md)) list() else md
}



# imageLevels ####

#' @title Pyramid levels of an image
#' @name imageLevels
#' @description
#' List the resolution levels stored in an image file: the full-resolution
#' image (level 0) and its overviews. Pass a level to
#' `createGiottoLargeImage(level = )` to read a coarser one, for example the
#' level closest to the resolution a model was trained at.
#' @param x a `giottoLargeImage` or a path to an image file
#' @param ... additional params to pass
#' @returns data.frame with columns `level`, `ncol`, `nrow` and `downsample`
#'   (full-resolution pixels per pixel of the level, along x).
#' @examples
#' f <- tempfile(fileext = ".tif")
#' r <- terra::rast(nrows = 1024, ncols = 1024, vals = runif(1024^2))
#' terra::writeRaster(r, f, filetype = "COG", gdal = "OVERVIEWS=AUTO")
#' imageLevels(f)
#' @rdname imageLevels
#' @export
setMethod("imageLevels", signature("character"), function(x, ...) {
    checkmate::assert_string(x)
    r <- .create_terra_spatraster(x)
    .image_levels(r)
})

#' @rdname imageLevels
#' @export
setMethod("imageLevels", signature("giottoLargeImage"), function(x, ...) {
    f <- x@file_path
    if (is.null(f) || !file.exists(f)) {
        r <- x@raster_object
    } else {
        r <- .create_terra_spatraster(f)
    }
    .image_levels(r)
})

# Levels of the (first) source of `r`, from GDAL's description. A raster
# with no file has one level.
.image_levels <- function(r) {
    full <- data.frame(level = 0L, ncol = terra::ncol(r), nrow = terra::nrow(r),
        downsample = 1)
    src <- terra::sources(r)[[1L]]
    if (!nzchar(src)) return(full)
    d <- suppressWarnings(try(terra::describe(src), silent = TRUE))
    if (inherits(d, "try-error")) return(full)
    ov <- grep("^\\s*Overviews:", d, value = TRUE)
    if (!length(ov)) return(full)
    sizes <- strsplit(trimws(sub("^\\s*Overviews:", "", ov[[1L]])), ",\\s*")[[1L]]
    wh <- do.call(rbind, lapply(strsplit(sizes, "x"), as.integer))
    out <- data.frame(level = seq_len(nrow(wh)), ncol = wh[, 1L],
        nrow = wh[, 2L])
    out$downsample <- full$ncol / out$ncol
    rbind(full, out)
}


# OME metadata ####

# Physical pixel size and channel table from a file's OME-XML, or NULL when
# it has none. Reads only the ImageDescription tag (no pixels, no python).
.image_ome_metadata <- function(path, nlyr = NULL) {
    if (!is.character(path) || length(path) != 1L || !file.exists(path) ||
            !grepl("\\.(ome\\.)?tiff?$|\\.qptiff$", path, ignore.case = TRUE) ||
            !requireNamespace("xml2", quietly = TRUE)) {
        return(NULL)
    }
    xml <- try(.tif_metadata_xml(path), silent = TRUE)
    if (inherits(xml, "try-error") || is.null(xml) ||
            !grepl("<OME", xml[[1L]], fixed = TRUE)) {
        return(NULL)
    }
    parse <- function(node) {
        res <- try(.tif_metadata_parse(xml[[1L]], node = node,
            type = "attribute", output = "data.frame"), silent = TRUE)
        if (inherits(res, "try-error") || !is.data.frame(res)) NULL else res
    }
    out <- list()
    pix <- parse("Pixels")
    if (!is.null(pix) && nrow(pix) && "PhysicalSizeX" %in% names(pix)) {
        um <- c(
            .ome_to_um(pix$PhysicalSizeX[[1L]], pix$PhysicalSizeXUnit[[1L]]),
            .ome_to_um(pix$PhysicalSizeY[[1L]] %null% pix$PhysicalSizeX[[1L]],
                pix$PhysicalSizeYUnit[[1L]])
        )
        if (all(is.finite(um)) && all(um > 0)) out$um_per_px <- um
    }
    ch <- parse("Channel")
    if (!is.null(ch) && nrow(ch) && (is.null(nlyr) || nrow(ch) == nlyr)) {
        if ("Name" %in% names(ch)) {
            # repeated names (a DAPI per cycle) become unique layer names;
            # the file's name stays as `ome_name`
            nm <- ch$Name
            ch <- cbind(name = if (anyDuplicated(nm)) make.unique(nm) else nm,
                ome_name = nm, ch[setdiff(names(ch), "Name")])
        }
        out$channels <- ch
    }
    if (!length(out)) NULL else out
}

# OME length to micrometres; OME's default unit is the micrometre
.ome_to_um <- function(value, unit = NULL) {
    v <- suppressWarnings(as.numeric(value))
    if (is.null(unit) || is.na(unit) || !nzchar(unit)) return(v)
    f <- switch(unit,
        "µm" = , "um" = , "μm" = 1,
        "nm" = 1e-3,
        "mm" = 1e3,
        "cm" = 1e4,
        "m" = 1e6,
        NA_real_
    )
    v * f
}

# Whether layer names are the ones terra makes up from the file name
.terra_default_names <- function(nm, path) {
    base <- tools::file_path_sans_ext(basename(path))
    base <- sub("\\.ome$", "", base)
    if (length(nm) == 1L) return(nm %in% c(base, paste0(base, "_1"), "lyr.1"))
    all(nm == paste0(base, "_", seq_along(nm))) ||
        all(nm == paste0("lyr.", seq_along(nm)))
}
