#' @include generics.R
NULL

#' @title Namespace cell IDs
#' @name remapCellIDs
#' @description
#' Prefix the cell IDs of a subobject, payload, or ID vector with a sample
#' name, giving the `sample::cell_ID` form that everything read through a
#' `giottoMulti` carries. Only adds a prefix: a child's own IDs are reached
#' through the child, never by stripping.
#'
#' Called with only `x`, a subobject remaps each payload it holds. Called
#' with `x` and `payload`, the subobject class says where the payload keeps
#' its IDs. In-memory payloads are rewritten. Disk-backed payloads record
#' the prefix and apply it when read.
#' @param x subobject, or a character vector of cell IDs
#' @param payload payload held by `x`. Omit to remap all of `x`'s payloads
#' @param prefix character. The sample name. Must not contain `::`
#' @param ... additional params to pass
#' @returns `x` (or `payload`, when given) with namespaced cell IDs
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
    function(x, payload, prefix, ...) {
        # paste() recycles an empty vector into one bare prefix
        if (length(x) == 0L) return(x)
        paste(prefix, x, sep = .gm_id_sep)
    }
)

# an empty payload slot (e.g. no unfiltered network) has no IDs
#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("ANY", "NULL"),
    function(x, payload, prefix, ...) NULL
)


# subobject: each payload ####

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatLocsObj", "missing"),
    function(x, payload, prefix, ...) {
        x@coordinates <- remapCellIDs(x, x@coordinates, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("cellMetaObj", "missing"),
    function(x, payload, prefix, ...) {
        x@metaDT <- remapCellIDs(x, x@metaDT, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatEnrObj", "missing"),
    function(x, payload, prefix, ...) {
        x@enrichDT <- remapCellIDs(x, x@enrichDT, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("exprObj", "missing"),
    function(x, payload, prefix, ...) {
        x@exprMat <- remapCellIDs(x, x@exprMat, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("dimObj", "missing"),
    function(x, payload, prefix, ...) {
        x@coordinates <- remapCellIDs(x, x@coordinates, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("nnNetObj", "missing"),
    function(x, payload, prefix, ...) {
        x@network <- remapCellIDs(x, x@network, prefix = prefix)
        x
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("spatialNetworkObj", "missing"),
    function(x, payload, prefix, ...) {
        x@network <- remapCellIDs(x, x@network, prefix = prefix)
        x@unfiltered <- remapCellIDs(x, x@unfiltered, prefix = prefix)
        x
    }
)


# subobject + payload ####

# The payload may be shared with the child, so it is copied before the
# `cell_ID` column is written by reference.
.remap_dt_cell_id <- function(x, payload, prefix, ...) {
    cell_ID <- NULL # NSE
    if (!"cell_ID" %in% names(payload)) return(payload)
    payload <- data.table::copy(payload)
    payload[, cell_ID := remapCellIDs(as.character(cell_ID), prefix = prefix)]
    payload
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
    function(x, payload, prefix, ...) {
        cn <- colnames(payload)
        if (!is.null(cn)) colnames(payload) <- remapCellIDs(cn, prefix = prefix)
        payload
    }
)

#' @rdname remapCellIDs
#' @export
setMethod("remapCellIDs", signature("dimObj", "allMatrix"),
    function(x, payload, prefix, ...) {
        rn <- rownames(payload)
        if (!is.null(rn)) rownames(payload) <- remapCellIDs(rn, prefix = prefix)
        payload
    }
)

# Edges are stored by vertex index, so only the vertex names change.
.remap_igraph_names <- function(x, payload, prefix, ...) {
    vn <- names(igraph::V(payload))
    if (is.null(vn)) return(payload)
    igraph::set_vertex_attr(payload, "name",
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
