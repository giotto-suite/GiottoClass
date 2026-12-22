#' @include generics.R
NULL

# docs ----------------------------------------------------------- #
#' @title Dimensions of giotto objects
#' @name dims-generic
#' @description Find the dimensions of an object
#' @param x object to check dimensions of
#' @returns numeric
#' @keywords internal
#' @examples
#' g <- GiottoData::loadSubObjectMini("giottoPoints")
#'
#' nrow(g)
NULL
# ---------------------------------------------------------------- #




# nrow ####

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("giotto"), function(x) nrow(fDataDT(x)))

#' @rdname dims-generic
#' @export
setMethod(
    "nrow", signature("giottoPoints"),
    function(x) terra::nrow(x@spatVector)
)

#' @rdname dims-generic
#' @export
setMethod(
    "nrow", signature("giottoPolygon"),
    function(x) {
        g <- x@geometry
        if (is.null(g)) 0L else nrow(g)
    }
)

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("spatLocsObj"), function(x) nrow(x@coordinates))


# TODO
# setMethod('dims', signature('coordDataMT'), function(x) nrow(x@coordinates))

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("exprData"), function(x) nrow(x@exprMat))

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("metaData"), function(x) nrow(x@metaDT))

#' @rdname dims-generic
#' @export
setMethod(
    "nrow", signature("spatialNetworkObj"),
    function(x) {
        # report edge count regardless of underlying network backend
        if (inherits(x@network, "igraph")) {
            return(igraph::ecount(x@network))
        }
        nrow(x@network)
    }
)

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("enrData"), function(x) nrow(x@enrichDT))

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("dimObj"), function(x) nrow(x@coordinates))

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("overlapPointDT"), function(x) nrow(x@data))

#' @rdname dims-generic
#' @export
setMethod("nrow", signature("overlapIntensityDT"), function(x) nrow(x@data))

# ncol ####

# setMethod('nrow', signature = 'giotto', function(x) {
#   avail_exp = list_expression(x)
#   get_expression_values(x,
#                         spat_unit = avail_exp$spat_unit[1],
#                         feat_type = avail_exp$feat_type[1],
#                         values = avail_exp$name[1]) %>%
#     nrow()
# })


#' @rdname dims-generic
#' @export
setMethod("ncol", signature("giotto"), function(x) nrow(pDataDT(x)))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("exprData"), function(x) ncol(x@exprMat))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("metaData"), function(x) ncol(x@metaDT))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("enrData"), function(x) ncol(x@enrichDT))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("dimObj"), function(x) ncol(x@coordinates))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("overlapPointDT"), function(x) ncol(x@data))

#' @rdname dims-generic
#' @export
setMethod("ncol", signature("overlapIntensityDT"), function(x) ncol(x@data))


## dim() generic ####

#' @rdname dims-generic
#' @export
setMethod("dim", signature("giotto"), function(x) {
    c(nrow(x), ncol(x))
})

#' @rdname dims-generic
#' @export
setMethod("dim", signature("spatLocsObj"), function(x) dim(x@coordinates))

#' @rdname dims-generic
#' @export
setMethod("dim", signature("exprData"), function(x) dim(x@exprMat))

#' @rdname dims-generic
#' @export
setMethod("dim", signature("metaData"), function(x) dim(x@metaDT))

#' @rdname dims-generic
#' @export
setMethod("dim", signature("enrData"), function(x) dim(x@enrichDT))

#' @rdname dims-generic
#' @export
setMethod(
    "dim", signature("giottoLargeImage"),
    function(x) dim(x@raster_object)
)

#' @rdname dims-generic
#' @export
setMethod("dim", signature("giottoPolygon"), function(x) {
    g <- x@geometry
    # polygons by attributes, as for the SpatVector this held before 0.9.2
    if (data.table::is.data.table(g)) {
        return(c(nrow(g), ncol(g) - length(.gpoly_core_cols) + 1L))
    }
    dim(g)
})

#' @rdname dims-generic
#' @export
setMethod("dim", signature("giottoPoints"), function(x) dim(x[]))

#' @rdname dims-generic
#' @export
setMethod("dim", signature("overlapPointDT"), function(x) dim(x@data))

#' @rdname dims-generic
#' @export
setMethod("dim", signature("overlapIntensityDT"), function(x) dim(x@data))
