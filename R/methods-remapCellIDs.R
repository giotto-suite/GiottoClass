#' @include generics.R
NULL

#' @title Namespace cell IDs
#' @name remapCellIDs
#' @description
#' Prefix the cell IDs of a subobject, its data, or an ID vector with a sample
#' name, giving the `sample::cell_ID` form that everything read through a
#' `giottoMulti` carries. Only adds a prefix: a child's own IDs are reached
#' through the child, never by stripping.
#'
#' Called with only `x`, a subobject remaps each piece of data it holds.
#' Called with `x` and `y`, the subobject class says where `y` keeps its
#' IDs. In-memory data is rewritten. Disk-backed data records the prefix and
#' applies it when read.
#' @param x subobject, or a character vector of cell IDs
#' @param y data held by `x`, such as a matrix, `data.table` or `igraph`.
#'   Omit to remap everything `x` holds
#' @param prefix character. The sample name. Must not contain `::`
#' @param ... additional params to pass
#' @returns `x` (or `y`, when given) with namespaced cell IDs
#' @keywords internal
#' @examples
#' remapCellIDs(c("c1", "c2"), prefix = "a")
NULL

# This only adds a prefix. Children are never modified and everything read
# through a multi is namespaced, so nothing needs to go back to local IDs.
# Renaming a sample changes the prefix on IDs that are already global, in
# joint slots holding every sample, and is done by `names<-`, not here.

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("character", "missing"),
    function(x, y, prefix, ...) {
        # paste() recycles an empty vector into one bare prefix
        if (length(x) == 0L) return(x)
        paste(prefix, x, sep = .gm_id_sep)
    }
)

# an empty slot (e.g. no unfiltered network) has no IDs
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("ANY", "NULL"),
    function(x, y, prefix, ...) NULL
)


# subobject: everything it holds ####

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatLocsObj", "missing"),
    function(x, y, prefix, ...) {
        x@coordinates <- remapCellIDs(x, x@coordinates, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("cellMetaObj", "missing"),
    function(x, y, prefix, ...) {
        x@metaDT <- remapCellIDs(x, x@metaDT, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatEnrObj", "missing"),
    function(x, y, prefix, ...) {
        x@enrichDT <- remapCellIDs(x, x@enrichDT, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("exprObj", "missing"),
    function(x, y, prefix, ...) {
        x@exprMat <- remapCellIDs(x, x@exprMat, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("dimObj", "missing"),
    function(x, y, prefix, ...) {
        x@coordinates <- remapCellIDs(x, x@coordinates, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("nnNetObj", "missing"),
    function(x, y, prefix, ...) {
        x@network <- remapCellIDs(x, x@network, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatialNetworkObj", "missing"),
    function(x, y, prefix, ...) {
        x@network <- remapCellIDs(x, x@network, prefix = prefix)
        x@unfiltered <- remapCellIDs(x, x@unfiltered, prefix = prefix)
        x
    }
)


# subobject + its data ####

# The table may be shared with the child, so it is copied before the
# `cell_ID` column is written by reference.
.remap_dt_cell_id <- function(x, y, prefix, ...) {
    cell_ID <- NULL # NSE
    if (!"cell_ID" %in% names(y)) return(y)
    y <- data.table::copy(y)
    y[, cell_ID := remapCellIDs(as.character(cell_ID), prefix = prefix)]
    y
}

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatLocsObj", "data.table"),
    .remap_dt_cell_id)
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("cellMetaObj", "data.table"),
    .remap_dt_cell_id)
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatEnrObj", "data.table"),
    .remap_dt_cell_id)

# cells are columns of an expression matrix, rows of a dim reduction
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("exprObj", "allMatrix"),
    function(x, y, prefix, ...) {
        cn <- colnames(y)
        if (!is.null(cn)) colnames(y) <- remapCellIDs(cn, prefix = prefix)
        y
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("dimObj", "allMatrix"),
    function(x, y, prefix, ...) {
        rn <- rownames(y)
        if (!is.null(rn)) rownames(y) <- remapCellIDs(rn, prefix = prefix)
        y
    }
)

# Edges are stored by vertex index, so only the vertex names change.
.remap_igraph_names <- function(x, y, prefix, ...) {
    vn <- names(igraph::V(y))
    if (is.null(vn)) return(y)
    igraph::set_vertex_attr(y, "name",
        value = remapCellIDs(vn, prefix = prefix))
}

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("nnNetObj", "igraph"),
    .remap_igraph_names)
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatialNetworkObj", "igraph"),
    .remap_igraph_names)


# giottoPolygon ####

# A polygon's cell IDs are its poly_IDs: in the geometry, the centroids, the
# ID cache, and every overlap. Rewriting an in-memory SpatVector copies it;
# that is the price of reading in-memory polygons through a multi, which only
# a store can avoid by applying the prefix when it is read.

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("giottoPolygon", "missing"),
    function(x, y, prefix, ...) {
        x@spatVector <- remapCellIDs(x, x@spatVector, prefix = prefix)
        x@spatVectorCentroids <- remapCellIDs(x, x@spatVectorCentroids,
            prefix = prefix)
        if (!all(is.na(x@unique_ID_cache))) {
            x@unique_ID_cache <- remapCellIDs(x@unique_ID_cache,
                prefix = prefix)
        }
        x@overlaps <- .remap_overlaps(x, x@overlaps, prefix)
        x
    }
)

# Point overlaps sit by feat_type; intensity overlaps one level down, under
# `intensity`, by image.
.remap_overlaps <- function(x, ovlps, prefix) {
    if (length(ovlps) == 0L) return(ovlps)
    for (nm in names(ovlps)) {
        ovlps[[nm]] <- if (identical(nm, "intensity")) {
            lapply(ovlps[[nm]], function(o) remapCellIDs(x, o, prefix = prefix))
        } else {
            remapCellIDs(x, ovlps[[nm]], prefix = prefix)
        }
    }
    ovlps
}

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("giottoPolygon", "SpatVector"),
    function(x, y, prefix, ...) {
        if (!"poly_ID" %in% names(y)) return(y)
        # Read through as.list() and write the whole attribute table back:
        # with terra 1.9.27 on 169k polygons, as.list() reads a column in half
        # the time of `$`, and values<- beats `$<-` for one column at every
        # width measured (2-22 columns: 92-266 ms against 168-475 ms).
        attrs <- terra::as.list(y)
        attrs$poly_ID <- remapCellIDs(as.character(attrs$poly_ID),
            prefix = prefix)
        terra::values(y) <- as.data.frame(attrs)
        y
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("giottoPolygon", "overlapPointDT"),
    function(x, y, prefix, ...) {
        y@spat_ids <- remapCellIDs(y@spat_ids, prefix = prefix)
        y
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("giottoPolygon", "overlapIntensityDT"),
    function(x, y, prefix, ...) {
        poly_ID <- NULL # NSE
        if (!"poly_ID" %in% names(y@data)) return(y)
        dt <- data.table::copy(y@data)
        dt[, poly_ID := remapCellIDs(as.character(poly_ID), prefix = prefix)]
        y@data <- dt
        y
    }
)
