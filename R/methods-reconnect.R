#' @name reconnect
#' @title Reconnect a GiottoClass object
#' @param x object to reconnect
#' @description
#' Reopen what an object reads from disk, such as an image's file after the
#' object was read back with `readRDS()`. An image reconnected to the file it
#' was made from keeps its stored intensity range and integer flag (the
#' defaults for its colour scaling); given a different `path`, they are
#' sampled from the new file.
#' @param path character. (optional) New filepath to associate with the object.
#' Only needed if the filepath is not normally carried by the object or the path
#' has changed.
#' @param ... additional params to pass
#' @returns GiottoClass object
#' @examples
#' temp <- tempfile()
#' f <- system.file("extdata/toy_intensity.tif", package = "GiottoClass")
#' a <- createGiottoLargeImage(f)
#' saveRDS(a, temp)
#'
#' b <- readRDS(temp) # expected to be null pointer
#' b <- reconnect(b) # reconnected to source image
NULL



#' @rdname reconnect
#' @export
setMethod("reconnect", signature("giottoAffineImage"), function(x, path = NULL, ...) {
    same_file <- .same_image_file(path, x)
    path <- path %null% slot(x, "file_path")
    .image_path_checks(path)

    # replace old raster objects
    slot(x, "raster_object") <- .reconnect_raster(x, path, same_file)

    # inherit tracked extents (image extent and user-facing extent)
    img_ext <- x@affine@anchor
    user_ext <- x@extent

    # this method affects multiple slots, including the extent of the image, so do first
    ext(x) <- user_ext
    # this only affects the image extent, so do second
    ext(x@raster_object) <- img_ext

    return(initialize(x, .keep_stats = same_file))
})


#' @rdname reconnect
#' @export
setMethod("reconnect", signature("giottoLargeImage"), function(x, path = NULL, ...) {
    same_file <- .same_image_file(path, x)
    path <- path %null% slot(x, "file_path")
    .image_path_checks(path)

    # replace old raster objects and inherit tracked extents
    slot(x, "raster_object") <- .reconnect_raster(x, path, same_file)
    ext(slot(x, "raster_object")) <- slot(x, "extent")

    return(initialize(x, .keep_stats = same_file))
})

# Open `path` for reconnecting image `x`. The file the image was made from is
# reopened at the pyramid level it was read from, with its layer names.
.reconnect_raster <- function(x, path, same_file) {
    md <- .image_metadata_slot(x)
    level <- if (same_file) md$level else NULL
    raster_object <- .create_terra_spatraster(image_path = path,
        level = level)
    nm <- md$channels$name
    if (same_file && length(nm) == terra::nlyr(raster_object)) {
        names(raster_object) <- nm
    }
    raster_object
}

# Whether reconnecting opens the file the image was made from: no `path`, or
# the same one. Its stored intensity range and integer flag still hold then,
# so they are kept rather than sampled again.
.same_image_file <- function(path, x) {
    old <- slot(x, "file_path")
    is.null(path) || (!is.null(old) &&
        identical(normalizePath(path, mustWork = FALSE),
            normalizePath(old, mustWork = FALSE)))
}


#' @rdname reconnect
#' @export
setMethod("reconnect", signature("giottoImage"), function(x, path = NULL, ...) {
    path <- path %null% slot(x, "file_path")
    .image_path_checks(path)

    # replace old magick object
    mg_object <- magick::image_read(path)
    slot(x, "mg_object") <- mg_object

    return(x)
})



# internals ####

.image_path_checks <- function(path) {
    if (is.null(path)) {
        stop(wrap_txt(
            "No filepath recorded in image object and no 'path' value provided."
        ))
    }
    if (!file.exists(path)) {
        stop(wrap_txt(sprintf(
            "image reconnection attempted, but %s does not exist", path
        )))
    }
    invisible(NULL)
}
