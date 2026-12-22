#' @importMethodsFrom terra centroids
NULL

# docs ----------------------------------------------------------- #
#' @title centroids-generic
#' @name centroids-generic
#' @description Access centroids information from polygon objects
#' @param x object
#' @aliases centroids
#' @details For giottoPolygon, the cells' stored points (`x_index`,
#' `y_index`) as a terra points `SpatVector` carrying the polygon attributes.
#' @returns SpatVector
#' @examples
#' g <- GiottoData::loadSubObjectMini("giottoPolygon")
#'
#' centroids(g)
NULL
# ---------------------------------------------------------------- #

#' @rdname centroids-generic
#' @param append_gpolygon kept for compatibility: the points are part of the
#' geometry, so `TRUE` returns `x` unchanged
#' @export
setMethod(
    "centroids", signature(x = "giottoPolygon"),
    function(x, append_gpolygon = FALSE) {
        if (isTRUE(append_gpolygon)) return(x)
        g <- x@geometry
        if (data.table::is.data.table(g)) return(.gpoly_dt_to_points(g))
        terra::centroids(g)
    }
)
