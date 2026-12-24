#' @title Set giotto subobjects into giotto object
#' @name setGiotto
#' @param gobject `giotto` or `giottoMulti` object. On a `giottoMulti`,
#'   locations, polygons, points and images belong to one sample each; pass
#'   `sample =` naming it
#' @param x giottoSubobject to set. On a `giottoMulti`, also a `giotto` (with
#'   `sample =` naming it) or a [gmultiSample][gmultiSample-class], which adds
#'   or replaces that sample, or a list of these and subobjects, such as
#'   [as.list()] of a multi returns.
#' @param verbose be verbose
#' @param \dots additional params to pass to specific Giotto setter functions
#' @family functions to set data in giotto object
#' @details
#' A sample is added or replaced only while the multi holds no results built
#' over its samples: no joint subobjects, and no frozen subset unless every
#' sample's IDs stay as they were. In a list, samples are set before the
#' subobjects, which may be built over them.
#' @returns giottoSubobject
#' @examples
#' g <- createGiottoObject()
#' g_expression <- GiottoData::loadSubObjectMini("exprObj")
#'
#' setGiotto(gobject = g, x = g_expression)
NULL



# methods ####

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "list"),
    function(gobject, x, verbose = TRUE, ...) {
        # suspend init and checking until all items are added
        a <- list(...)
        init <- !isFALSE(a$initialize)

        init_opt <- getOption("giotto.init", TRUE)
        cv_opt <- getOption("giotto.check_valid", TRUE)

        .reset_opts <- function() {
            options("giotto.init" = init_opt)
            options("giotto.check_valid" = cv_opt)
        }

        on.exit(.reset_opts(), add = TRUE)
        options("giotto.init" = FALSE)
        options("giotto.check_valid" = FALSE)

        # a multi's samples first, as one edit: its joint subobjects in the
        # list may be built over them
        if (inherits(gobject, "giottoMulti")) {
            is_smp <- vapply(x, methods::is, logical(1L), "gmultiSample")
            if (any(is_smp)) {
                smp <- x[is_smp]
                nms <- vapply(smp, methods::slot, "", "name")
                gobject <- .gm_put_samples(gobject,
                    stats::setNames(lapply(smp, methods::slot, "object"), nms),
                    initialize = FALSE,
                    positions = stats::setNames(
                        vapply(smp, methods::slot, 1L, "position"), nms))
                x <- x[!is_smp]
            }
        }

        for (item in x) {
            gobject <- setGiotto(gobject, item, verbose = verbose, ...)
        }

        .reset_opts()
        if (init) gobject <- initialize(gobject)
        return(gobject)
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "cellMetaObj"),
    function(gobject, x, ...) {
        gobject <- setCellMetadata(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "featMetaObj"),
    function(gobject, x, ...) {
        gobject <- setFeatureMetadata(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "exprObj"),
    function(gobject, x, ...) {
        gobject <- setExpression(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoPoints"),
    function(gobject, x, ...) {
        gobject <- setFeatureInfo(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoPolygon"),
    function(gobject, x, ...) {
        gobject <- setPolygonInfo(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "dimObj"),
    function(gobject, x, ...) {
        gobject <- setDimReduction(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "spatLocsObj"),
    function(gobject, x, ...) {
        gobject <- setSpatialLocations(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "spatEnrObj"),
    function(gobject, x, ...) {
        gobject <- setSpatialEnrichment(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "nnNetObj"),
    function(gobject, x, ...) {
        gobject <- setNearestNetwork(gobject = gobject, x = x, ...)
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "spatialNetworkObj"),
    function(gobject, x, ...) {
        gobject <- setSpatialNetwork(gobject = gobject, x = x, ...)
        gobject
    }
)

# TODO update this
#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoLargeImage"),
    function(gobject, x, ...) {
        gobject <- setGiottoImage(
            gobject = gobject,
            x = x,
            name = x@name,
            ...
        )
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoImage"),
    function(gobject, x, ...) {
        gobject <- setGiottoImage(
            gobject = gobject,
            x = x,
            name = x@name,
            ...
        )
        gobject
    }
)

# recipes ####

# A recipe is keyed by name in `@view` / `@spaces`, so it can place itself
# the way every other named subobject does. The name is not optional here:
# `setGiotto()` has nowhere to put a recipe that does not say where it goes,
# and inventing a key would put a frame somewhere nothing resolves against.
# Use `giottoView(x, "<name>") <- ` to name and place in one step.
.recipe_set_name <- function(x, what) {
    nm <- objName(x)
    if (length(nm) != 1L || is.na(nm) || !nzchar(nm)) {
        stop("[setGiotto] this ", what, " has no name, so there is no slot ",
            "to place it in. Name it with `objName(x) <- \"<name>\"`, or ",
            "place it directly with `", what, "(gobject, \"<name>\") <- x`.",
            call. = FALSE)
    }
    nm
}

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoView"),
    function(gobject, x, ...) {
        giottoView(gobject, .recipe_set_name(x, "giottoView")) <- x
        gobject
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("gAny", "giottoSpace"),
    function(gobject, x, ...) {
        giottoSpace(gobject, .recipe_set_name(x, "giottoSpace")) <- x
        gobject
    }
)

#' @rdname setGiotto
#' @param sample `character` name of the sample a `giotto` is set as
#' @param initialize `logical` whether to initialize the object afterwards
#' @export
setMethod(
    "setGiotto", signature("giottoMulti", "giotto"),
    function(gobject, x, sample = NULL, verbose = TRUE, initialize = TRUE,
        ...) {
        if (!checkmate::test_string(sample, min.chars = 1L)) {
            stop("[setGiotto] a giotto set into a giottoMulti is a sample; ",
                "name it with `sample =`", call. = FALSE)
        }
        init <- isTRUE(initialize) && !isFALSE(getOption("giotto.init", TRUE))
        .gm_put_samples(gobject, stats::setNames(list(x), sample),
            initialize = init)
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("giottoMulti", "gmultiSample"),
    function(gobject, x, verbose = TRUE, initialize = TRUE, ...) {
        init <- isTRUE(initialize) && !isFALSE(getOption("giotto.init", TRUE))
        .gm_put_samples(gobject, stats::setNames(list(x@object), x@name),
            initialize = init,
            positions = stats::setNames(x@position, x@name))
    }
)

#' @rdname setGiotto
#' @export
setMethod(
    "setGiotto", signature("giotto", "gmultiSample"),
    function(gobject, x, verbose = TRUE, ...) {
        stop("[setGiotto] '", x@name, "' is a sample of a giottoMulti; set ",
            "it into one", call. = FALSE)
    }
)
