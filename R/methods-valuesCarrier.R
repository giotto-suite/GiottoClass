#' @include generics.R classes-resolver.R
NULL

# valuesCarrier — what spatValues() reads its values into
#
# The carrier is picked by the object's view coordinator, as view resolution
# is: an object held in memory reads into data.tables, and a backed one's
# coordinator may offer lazy queries (GiottoDisk). The rest of spatValues()
# only calls the carrier's functions, so it never branches on storage.

#' @title valuesCarrier
#' @name valuesCarrier
#' @description What [spatValues()] reads values into, for an object whose
#' view coordinator is `coordinator`. GiottoClass provides the in-memory one
#' (`data.table`) for [dataTableCoordinator-class]; a backed coordinator
#' registers its own method to return lazy queries for the other `output`s.
#'
#' A carrier is a list of functions, each taking or returning a table in the
#' carrier's form, keyed by a `cell_ID` column:
#' * `read(poly, feats)`: a `giottoPolygon`'s attributes `feats`, and its
#'   geometry as WKB when `feats` holds `"geom"`
#' * `lift(x)`: a `data.table` in the carrier's form (a carrier table is
#'   returned as is)
#' * `names(x)`, `rename(x, old, new)`, `select(x, cols)`
#' * `join(tables, how, base)`: join on `cell_ID`. `how` is `"full"`
#'   (first-appearance order), `"inner"`, or `"left"` onto `tables[[base]]`
#' * `finish(x)`: the value returned to the caller
#' @param coordinator a [viewCoordinator-class]
#' @param output character. The `output` asked of `spatValues()`
#' @param ... reserved
#' @returns a carrier: a named list of functions (see Description)
#' @examples
#' valuesCarrier(dataTableCoordinator(), output = "data.table")
#' @export
NULL

#' @rdname valuesCarrier
#' @export
setMethod("valuesCarrier", signature(coordinator = "dataTableCoordinator"),
    function(coordinator, output = "data.table", ...) {
        if (!identical(output, "data.table")) {
            stop(sprintf(paste0("[spatValues] output = \"%s\" is a lazy ",
                "query of a disk-backed object, provided by GiottoDisk. ",
                "This object's coordinator (%s) has none."),
                output, class(coordinator)[[1L]]), call. = FALSE)
        }
        .sv_dt_carrier
    }
)

.sv_dt_carrier <- list(
    read = function(poly, feats) {
        x <- poly[]
        attrs <- setdiff(feats, "geom")
        if ("geom" %in% feats && !inherits(x, "SpatVector")) {
            stop(sprintf(paste0("[spatValues] polygon '%s' is disk-backed; ",
                "its geometry is read by GiottoDisk's values carrier, which ",
                "is not available."), objName(poly)), call. = FALSE)
        }
        vals <- data.table::as.data.table(x)
        data.table::setnames(vals, old = "poly_ID", new = "cell_ID")
        vals <- vals[, unique(c("cell_ID", attrs)), with = FALSE]
        if ("geom" %in% feats) {
            # terra writes the WKB GiottoDisk's stores hold
            data.table::set(vals, j = "geom",
                value = list(terra::geom(x, wkb = TRUE)))
        }
        vals[, unique(c("cell_ID", feats)), with = FALSE]
    },
    lift = function(x) x,
    names = function(x) colnames(x),
    rename = function(x, old, new) {
        x <- data.table::copy(x)
        data.table::setnames(x, old, new)
        x
    },
    select = function(x, cols) x[, cols, with = FALSE],
    join = function(tables, how = c("full", "inner", "left"), base = NULL) {
        how <- match.arg(how)
        if (length(tables) == 1L) return(tables[[1L]])
        ids <- switch(how,
            full = unique(unlist(lapply(tables, `[[`, "cell_ID"))),
            inner = Reduce(intersect, lapply(tables, `[[`, "cell_ID")),
            left = tables[[base]]$cell_ID
        )
        out <- data.table::data.table(cell_ID = ids)
        for (tb in tables) {
            vcols <- setdiff(colnames(tb), "cell_ID")
            idx <- match(ids, tb$cell_ID)
            out[, (vcols) := tb[idx, vcols, with = FALSE]]
        }
        out
    },
    finish = function(x) x[]
)
