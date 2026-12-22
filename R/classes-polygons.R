#' @include classes-virtuals.R
NULL

# * definition ####

#' @title Giotto polygon classes
#' @name giottoPolygon-class
#' @aliases giottoPolygon
#' @description
#' `giottoPolygon` is the virtual class for a spatial unit's cells as areas:
#' a [cellGeom][cellGeom-class] with an outline per cell. It holds what needs
#' an area, the feature overlaps. `wkbPolygon` stores one outline per cell as
#' WKB (adr/0020, adr/0021).
#' @slot name name of polygon shapes
#' @slot overlaps information about overlapping points and polygons
#' @slot unique_ID_cache cached unique spatial IDs
#' @returns giottoPolygon
#' @export
setClass("giottoPolygon",
    contains = c("VIRTUAL", "cellGeom"),
    slots = c(
        overlaps = "ANY",
        unique_ID_cache = "character"
    ),
    prototype = list(
        overlaps = NULL,
        unique_ID_cache = NA_character_
    )
)

.check_wkb_polygon <- function(object) {
    geom <- object@geometry
    if (is.null(geom)) return(TRUE)
    # a store's columns are checked when it is written
    if (!is.data.frame(geom)) {
        if (inherits(geom, "dataStore")) return(TRUE)
        return("geometry must be a data.table, a store or NULL")
    }
    missing <- setdiff(.gpoly_core_cols, names(geom))
    if (length(missing)) {
        return(sprintf("geometry is missing column(s): %s",
            paste(missing, collapse = ", ")))
    }
    TRUE
}

#' @title wkbPolygon class
#' @name wkbPolygon-class
#' @aliases wkbPolygon
#' @description
#' One polygon per cell, stored as data: `poly_ID`, the cell's point
#' (`x_index`, `y_index`), its outline as WKB (`geom`) and any attributes, in
#' a `data.table` in memory or a store with the same columns on disk-backed
#' objects. The stored point is authoritative; it is the polygon centroid
#' only when the source gave none.
#'
#' `x[]` returns the table (the store on disk-backed objects); `x[] <-`
#' takes a table, a store or a terra `SpatVector`, which is stored as WKB.
#' `vect(x)` builds a `SpatVector` when terra is needed.
#' @slot geometry `data.table`, store, or `NULL`
#' @returns wkbPolygon
#' @examples
#' g <- GiottoData::loadSubObjectMini("giottoPolygon")
#' g@geometry
#' @exportClass wkbPolygon
setClass("wkbPolygon",
    contains = "giottoPolygon",
    slots = c(geometry = "ANY"),
    prototype = list(geometry = NULL),
    validity = .check_wkb_polygon
)


# * geometry table ####

# columns every in-memory polygon table carries, in this order
.gpoly_core_cols <- c("poly_ID", "x_index", "y_index", "geom")

# the in-memory table, or NULL for a store or an empty object
.gpoly_dt <- function(x) {
    g <- x@geometry
    if (data.table::is.data.table(g)) g else NULL
}

.gpoly_is_backed <- function(x) {
    !is.null(x@geometry) && !data.table::is.data.table(x@geometry)
}

# SpatVector -> polygon table. `xy` (two columns) supplies the cells' points;
# otherwise they are the polygon centroids.
.sv_to_gpoly_dt <- function(sv, xy = NULL) {
    vals <- data.table::as.data.table(terra::values(sv))
    clash <- intersect(c("x_index", "y_index", "geom"), names(vals))
    if (length(clash)) {
        stop("[giottoPolygon] attribute names reserved for the geometry: ",
            paste(clash, collapse = ", "), call. = FALSE)
    }
    wkb <- terra::geom(sv, wkb = TRUE)
    if (is.null(xy)) {
        # terra at entry: it takes the degenerate shapes GEOS refuses before
        # makeValid(); an empty polygon has no point
        xy <- matrix(NA_real_, nrow = length(wkb), ncol = 2L)
        if (length(wkb)) {
            full <- !geos::geos_is_empty(geos::geos_read_wkb(wkb))
            if (any(full)) {
                xy[full, ] <- terra::crds(terra::centroids(sv[full]))
            }
        }
    }
    xy <- as.matrix(xy)
    if (nrow(xy) != length(wkb)) {
        stop("[giottoPolygon] number of points does not equal number of ",
            "polygons", call. = FALSE)
    }
    dt <- data.table::data.table(
        poly_ID = if ("poly_ID" %in% names(vals)) vals$poly_ID else
            rep(NA_character_, length(wkb)),
        x_index = as.numeric(xy[, 1L]),
        y_index = as.numeric(xy[, 2L]),
        geom = wkb
    )
    other <- setdiff(names(vals), "poly_ID")
    if (length(other)) dt <- cbind(dt, vals[, other, with = FALSE])
    dt
}

# polygon table -> SpatVector, attributes included
.gpoly_dt_to_sv <- function(dt) {
    attrs <- setdiff(names(dt), c("x_index", "y_index", "geom"))
    if (nrow(dt) == 0L) {
        sv <- terra::vect("POLYGON ((0 0, 1 0, 1 1, 0 0))")[0]
    } else {
        sv <- terra::vect(dt$geom)
    }
    terra::values(sv) <- as.data.frame(dt[, attrs, with = FALSE])
    sv
}

# the cells' points as a SpatVector, with the polygons' attributes
.gpoly_dt_to_points <- function(dt) {
    attrs <- setdiff(names(dt), c("x_index", "y_index", "geom"))
    terra::vect(
        as.matrix(dt[, c("x_index", "y_index"), with = FALSE]),
        type = "points",
        atts = as.data.frame(dt[, attrs, with = FALSE])
    )
}

# What `@spatVector` held before 0.9.2: a SpatVector for in-memory polygons,
# the store on disk-backed ones, NULL when empty
.gpoly_sv <- function(x) {
    g <- x@geometry
    if (data.table::is.data.table(g)) .gpoly_dt_to_sv(g) else g
}

# Set a wkbPolygon's geometry from a SpatVector, a polygon table or a store.
# `xy` as in .sv_to_gpoly_dt(): pass the moved points when a transform moves
# the outlines, so a platform's own cell points are kept.
.gpoly_set <- function(x, value, xy = NULL) {
    if (inherits(value, "SpatVector")) {
        if (!is.null(value) && nrow(value) > 0L) terra::crs(value) <- NULL
        value <- .sv_to_gpoly_dt(value, xy = xy)
    }
    x@geometry <- value
    x
}


# * legacy ####

# A concrete giottoPolygon saved before GiottoClass 0.9.2 (`@spatVector`,
# `@spatVectorCentroids`) deserializes as the now virtual class; its slots are
# read as attributes. `sv` replaces a SpatVector read back from disk.
.is_legacy_gpoly <- function(x) {
    isS4(x) && identical(as.character(class(x)), "giottoPolygon")
}

.as_wkb_polygon <- function(x, sv = attr(x, "spatVector")) {
    if (!.is_legacy_gpoly(x)) return(x)
    ctr <- attr(x, "spatVectorCentroids")
    out <- new("wkbPolygon",
        name = attr(x, "name"),
        overlaps = attr(x, "overlaps"),
        unique_ID_cache = attr(x, "unique_ID_cache") %||% NA_character_
    )
    if (inherits(sv, "SpatVector")) {
        xy <- if (inherits(ctr, "SpatVector") && nrow(ctr) == nrow(sv)) {
            terra::crds(ctr)
        }
        out <- .gpoly_set(out, sv, xy = xy)
    } else {
        out@geometry <- sv # a store, or NULL
    }
    out
}

#' @title Update giotto polygon object
#' @name updateGiottoPolygonObject
#' @param gpoly giotto polygon object
#' @returns wkbPolygon
#' @examples
#' g <- GiottoData::loadSubObjectMini("giottoPolygon")
#'
#' updateGiottoPolygonObject(g)
#' @export
updateGiottoPolygonObject <- function(gpoly) {
    if (!inherits(gpoly, "giottoPolygon")) {
        stop("This function is only for giottoPolygon")
    }
    gpoly <- .as_wkb_polygon(gpoly)

    # 3.2.X adds cacheing of IDs
    if (is.null(attr(gpoly, "unique_ID_cache")) ||
        identical(gpoly@unique_ID_cache, NA_character_)) {
        gpoly@unique_ID_cache <- spatIDs(gpoly, use_cache = FALSE)
    }

    # 0.4.7 changes overlaps representation
    # intersection `SpatVector` -> `overlapInfo`-inheriting classes
    gpoly <- .update_overlaps(gpoly)

    gpoly
}




# * packed classes ####

# for use with wrap() generic
setClass("packedGiottoPolygon",
    contains = c("nameData", "giottoSubobject"),
    slots = c(
        packed_spatVector = "ANY",
        packed_spatVectorCentroids = "ANY",
        packed_overlaps = "ANY",
        unique_ID_cache = "character"
    ),
    prototype = list(
        packed_spatVector = NULL,
        packed_spatVectorCentroids = NULL,
        packed_overlaps = NULL,
        unique_ID_cache = NA_character_
    )
)
