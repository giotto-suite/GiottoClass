#' @include generics.R
NULL

#' @title Remap IDs
#' @name remapIDs
#' @description
#' Change the cell or feature IDs of a giotto object, a subobject, its data,
#' or an ID vector. Give one of:
#' * `rename`, a named character vector `c(old = "new")`. Each old ID becomes
#'   its new one; the rest stay. On a giotto object the rename reaches every
#'   subobject of the spatial unit (`ids = "cell"`) or feature type
#'   (`ids = "feat"`) in one step.
#'   On a [giottoMulti-class] the rename reaches a sample's child and the
#'   multi's own results together: one sample's cells (`sample =`), or a
#'   feature type's features in every sample.
#' * `namespace`, a sample name, which gives cell IDs the `sample::cell_ID`
#'   form that everything read through a [giottoMulti-class] carries. For
#'   subobjects only: a giotto object takes no namespace, and one whose cell
#'   IDs carry one cannot join a multi.
#'
#' In-memory data is rewritten. Disk-backed data whose IDs are in its files
#' records the namespace or rename and applies it when read; data that keeps
#' its IDs in memory (expression and edge stores) is rewritten.
#' @param x giotto object, subobject, or character vector of IDs
#' @param y data held by `x`, such as a matrix, `data.table` or `igraph`.
#'   Omit to remap everything `x` holds
#' @param namespace character. The sample name. Must not contain `::`
#' @param rename named character vector: old IDs as names, new IDs as values.
#'   New IDs must be unique, and not already used by an ID that stays. A new
#'   ID contains `::` only to change the namespace of one that has it
#' @param ids `"cell"` (default) or `"feat"`: which IDs to remap
#' @param spat_unit,feat_type giotto object only: the spatial unit
#'   (`ids = "cell"`) or feature type (`ids = "feat"`) to remap; the active
#'   one by default
#' @param ... additional params to pass
#' @returns `x` (or `y`, when given) with remapped IDs
#' @examples
#' remapIDs(c("c1", "c2"), namespace = "a")
#' remapIDs(c("c1", "c2"), rename = c(c2 = "cell_2"))
#'
#' g <- GiottoData::loadGiottoMini("visium")
#' g <- remapIDs(g, rename = c("AAACAAGTATCTCCCA-1" = "spot_1"))
#' g <- remapIDs(g, ids = "feat", rename = c(Gna12 = "GNA12"))
NULL

# A namespace only adds a prefix. Children are never modified and everything
# read through a multi is namespaced, so nothing needs to go back to local
# IDs. Renaming a sample changes the namespace on IDs that are already global,
# in joint slots holding every sample, and is done by `names<-`, not here.

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("character", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (length(x) == 0L) return(x)
        if (!is.null(namespace)) {
            # inside a multi read, its cached globals (see .gm_with_id_map())
            return(.gm_cached_globals(x, namespace) %||%
                paste(namespace, x, sep = .gm_id_sep))
        }
        .rename_ids(x, rename)
    }
)

# an empty slot (e.g. no unfiltered network) has no IDs
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("ANY", "NULL"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") NULL
)


# giotto object ####

# One rename across every subobject of a spatial unit or feature type.
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giotto", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        site <- "[remapIDs]"
        # S4 keeps the generic's arguments after `...` last, so these two
        # arrive through it
        dots <- list(...)
        spat_unit <- dots$spat_unit
        feat_type <- dots$feat_type
        if (!is.null(namespace)) {
            stop(site, " a giotto object takes no namespace; a giottoMulti ",
                "applies its samples' namespaces when it reads",
                call. = FALSE)
        }
        nest <- if (ids == "cell") {
            set_default_spat_unit(x, spat_unit = spat_unit)
        } else {
            set_default_feat_type(x, spat_unit = spat_unit,
                feat_type = feat_type)
        }
        x <- .gobject_map_subobjects(x, function(s) {
            if (!.remap_in_space(s, ids, nest)) return(s)
            remapIDs(s, rename = rename, ids = ids,
                feat_type = if (ids == "feat") nest)
        })
        id_slot <- if (ids == "cell") "cell_ID" else "feat_ID"
        known <- slot(x, id_slot)[[nest]]
        if (!is.null(known)) {
            slot(x, id_slot)[[nest]] <- .rename_ids(known, rename, site)
        }
        initialize(x)
    }
)

# giottoMulti ####

# A multi holds its IDs twice: in its children, in their own form, and in its
# joint slots, as `sample::id` for cells and as they are for features. A
# rename changes both in one step, so they cannot drift apart. Renaming a
# sample is `names<-`.

#' @rdname remapIDs
#' @param sample giottoMulti, `ids = "cell"`: the one sample whose cells are
#'   renamed. Old and new IDs may be the sample's own or `sample::id`
#' @export
setMethod("remapIDs", signature("giottoMulti", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        site <- "[remapIDs]"
        dots <- list(...)
        if (!is.null(namespace)) {
            stop(site, " a giottoMulti gives its samples their namespaces ",
                "when it reads; rename a sample with names()", call. = FALSE)
        }
        x <- if (ids == "cell") {
            .gm_rename_cells(x, rename, dots$sample, dots$spat_unit, site)
        } else {
            if (!is.null(dots$sample)) {
                stop(site, " features are shared by every sample, so a ",
                    "feature rename takes no `sample`", call. = FALSE)
            }
            .gm_rename_feats(x, rename, dots$feat_type, site)
        }
        # a rename is not a new population, so the subset is kept, renamed
        narrowing <- x@cell_ID
        feat_narrowing <- x@feat_ID
        x <- initialize(x)
        x@cell_ID <- narrowing
        x@feat_ID <- feat_narrowing
        x
    }
)

# One sample's cells, in the child and in every joint subobject of a handle
# that reads the same child unit
.gm_rename_cells <- function(x, rename, sample, spat_unit, site) {
    if (!checkmate::test_string(sample)) {
        stop(site, " a giottoMulti renames one sample's cells: give ",
            "`sample =`", call. = FALSE)
    }
    .gm_resolve_samples(x, sample, "remapIDs")
    su <- spat_unit %||% .gm_default_handle(x, "spat_unit")
    child_su <- .gm_resolve_axis(x, "spat_unit", su)$map[sample]
    if (is.na(child_su)) {
        stop(sprintf("%s sample '%s' does not carry spat_unit '%s' (see ",
            "gmultiMapping(mg))", site, sample, su), call. = FALSE)
    }
    child_su <- unname(child_su)
    loc <- stats::setNames(
        .gm_localize_ids(unname(rename), sample, "remapIDs"),
        .gm_localize_ids(names(rename), sample, "remapIDs"))
    x@objects[[sample]] <- remapIDs(x@objects[[sample]], rename = loc,
        spat_unit = child_su)

    handles <- names(Filter(function(entry) {
        identical(unname(entry[sample]), child_su)
    }, x@mapping$spat_unit))
    glob <- stats::setNames(remapIDs(unname(loc), namespace = sample),
        remapIDs(names(loc), namespace = sample))
    x <- .gobject_map_subobjects(x, function(s) {
        held <- vapply(handles, function(h) .remap_in_space(s, "cell", h),
            logical(1L))
        if (!any(held)) return(s)
        remapIDs(s, rename = glob)
    }, slots = .gm_joint_slots)
    for (h in intersect(handles, names(x@cell_ID))) {
        x@cell_ID[[h]] <- .rename_ids(x@cell_ID[[h]], glob, site)
    }
    x
}

# Features, in every sample carrying the feature type and in the joint
# subobjects of it
.gm_rename_feats <- function(x, rename, feat_type, site) {
    ft <- feat_type %||% .gm_default_handle(x, "feat_type")
    names_of <- .gm_resolve_axis(x, "feat_type", ft)$map
    for (s in names(names_of)) {
        x@objects[[s]] <- remapIDs(x@objects[[s]], ids = "feat",
            rename = rename, feat_type = unname(names_of[[s]]))
    }
    x <- .gobject_map_subobjects(x, function(s) {
        if (!.remap_in_space(s, "feat", ft)) return(s)
        remapIDs(s, rename = rename, ids = "feat", feat_type = ft)
    }, slots = .gm_joint_slots)
    if (!is.null(x@feat_ID[[ft]])) {
        x@feat_ID[[ft]] <- .rename_ids(x@feat_ID[[ft]], rename, site)
    }
    x
}

# Whether subobject `s` carries the IDs of this spatial unit or feature type
.remap_in_space <- function(s, ids, nest) {
    if (ids == "cell") {
        if (inherits(s, "featMetaObj") || inherits(s, "giottoPoints")) {
            return(FALSE)
        }
        if (inherits(s, "dimObj") && identical(s@reduction, "feats")) {
            return(FALSE)
        }
        return(identical(tryCatch(spatUnit(s), error = function(e) NA), nest))
    }
    if (inherits(s, "giottoPolygon")) return(nest %in% names(s@overlaps))
    if (inherits(s, c("exprObj", "featMetaObj", "giottoPoints")) ||
        (inherits(s, "dimObj") && identical(s@reduction, "feats"))) {
        return(identical(tryCatch(featType(s), error = function(e) NA), nest))
    }
    FALSE
}

# Apply `f` to every subobject a giotto object (or the given slots of
# another object) holds, at any nesting depth
.gobject_map_subobjects <- function(x, f, slots = c("expression",
    "cell_metadata", "feat_metadata", "spatial_locs", "spatial_enrichment",
    "dimension_reduction", "nn_network", "spatial_network", "spatial_info",
    "feat_info")) {
    walk <- function(v) {
        if (is.list(v) && !isS4(v)) return(lapply(v, walk))
        if (isS4(v) && methods::is(v, "giottoSubobject")) return(f(v))
        v
    }
    for (s in slots) {
        v <- slot(x, s)
        if (!is.null(v)) slot(x, s) <- walk(v)
    }
    x
}


# subobject: everything it holds ####

# The data in slot `s` of a subobject, remapped
.remap_slot <- function(x, s, namespace, rename, ids) {
    slot(x, s) <- remapIDs(x, slot(x, s), namespace = namespace,
        rename = rename, ids = ids)
    x
}

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("exprObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        .remap_slot(x, "exprMat", namespace, rename, ids)
    }
)

# a reduction's rows are its cells, or its features for a feature reduction
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("dimObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        rows <- if (identical(x@reduction, "feats")) "feat" else "cell"
        if (rows != ids) return(x)
        .remap_slot(x, "coordinates", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("cellMetaObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "cell") return(x)
        .remap_slot(x, "metaDT", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("featMetaObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "feat") return(x)
        .remap_slot(x, "metaDT", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatLocsObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "cell") return(x)
        .remap_slot(x, "coordinates", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatEnrObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "cell") return(x)
        .remap_slot(x, "enrichDT", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("nnNetObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "cell") return(x)
        .remap_slot(x, "network", namespace, rename, ids)
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatialNetworkObj", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "cell") return(x)
        x <- .remap_slot(x, "network", namespace, rename, ids)
        .remap_slot(x, "unfiltered", namespace, rename, ids)
    }
)


# subobject + its data ####

# The table may be shared with the child, so it is copied before the ID
# column is written by reference.
.remap_dt_ids <- function(x, y, ..., namespace = NULL, rename = NULL,
    ids = "cell") {
    col <- if (ids == "feat") "feat_ID" else "cell_ID"
    if (!col %in% names(y)) return(y)
    y <- data.table::copy(y)
    data.table::set(y, j = col, value = remapIDs(as.character(y[[col]]),
        namespace = namespace, rename = rename, ids = ids))
    y
}

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatLocsObj", "data.table"), .remap_dt_ids)
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("cellMetaObj", "data.table"), .remap_dt_ids)
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("featMetaObj", "data.table"), .remap_dt_ids)
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatEnrObj", "data.table"), .remap_dt_ids)

# cells are columns of an expression matrix, features its rows
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("exprObj", "allMatrix"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids == "feat") {
            rn <- rownames(y)
            if (!is.null(rn)) rownames(y) <- remapIDs(rn, rename = rename)
            return(y)
        }
        cn <- colnames(y)
        if (!is.null(cn)) {
            colnames(y) <- remapIDs(cn, namespace = namespace,
                rename = rename, ids = ids)
        }
        y
    }
)

# a dim reduction's rows are its cells or features
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("dimObj", "allMatrix"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        rn <- rownames(y)
        if (!is.null(rn)) {
            rownames(y) <- remapIDs(rn, namespace = namespace,
                rename = rename, ids = ids)
        }
        y
    }
)

# Edges are stored by vertex index, so only the vertex names change.
.remap_igraph_names <- function(x, y, ..., namespace = NULL, rename = NULL,
    ids = "cell") {
    vn <- names(igraph::V(y))
    if (is.null(vn)) return(y)
    igraph::set_vertex_attr(y, "name", value = remapIDs(vn,
        namespace = namespace, rename = rename, ids = ids))
}

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("nnNetObj", "igraph"), .remap_igraph_names)
#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("spatialNetworkObj", "igraph"),
    .remap_igraph_names)


# giottoPolygon ####

# A polygon's cell IDs are its poly_IDs: in the geometry, the centroids, the
# ID cache, and every overlap. Its feature IDs are those its point overlaps
# name. Rewriting an in-memory SpatVector copies it; that is the price of
# reading in-memory polygons through a multi, which only a store can avoid
# by applying the namespace when it is read.

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPolygon", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids == "feat") {
            ft <- list(...)$feat_type %||% setdiff(names(x@overlaps),
                "intensity")
            for (nm in intersect(ft, names(x@overlaps))) {
                x@overlaps[[nm]] <- remapIDs(x, x@overlaps[[nm]],
                    rename = rename, ids = ids)
            }
            return(x)
        }
        if (!is.null(x@geometry)) {
            x@geometry <- remapIDs(x, x@geometry,
                namespace = namespace, rename = rename, ids = ids)
        }
        if (!all(is.na(x@unique_ID_cache))) {
            x@unique_ID_cache <- remapIDs(x@unique_ID_cache,
                namespace = namespace, rename = rename, ids = ids)
        }
        x@overlaps <- .remap_overlaps(x, x@overlaps,
            namespace = namespace, rename = rename, ids = ids)
        x
    }
)

# Point overlaps sit by feat_type; intensity overlaps one level down, under
# `intensity`, by image.
.remap_overlaps <- function(x, ovlps, ...) {
    if (length(ovlps) == 0L) return(ovlps)
    for (nm in names(ovlps)) {
        ovlps[[nm]] <- if (identical(nm, "intensity")) {
            lapply(ovlps[[nm]], function(o) remapIDs(x, o, ...))
        } else {
            remapIDs(x, ovlps[[nm]], ...)
        }
    }
    ovlps
}

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPolygon", "data.table"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (!"poly_ID" %in% names(y)) return(y)
        y <- data.table::copy(y)
        data.table::set(y, j = "poly_ID", value = remapIDs(
            as.character(y$poly_ID),
            namespace = namespace, rename = rename, ids = ids))
        y
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPolygon", "SpatVector"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (!"poly_ID" %in% names(y)) return(y)
        # Read through as.list() and write the whole attribute table back:
        # with terra 1.9.27 on 169k polygons, as.list() reads a column in half
        # the time of `$`, and values<- beats `$<-` for one column at every
        # width measured (2-22 columns: 92-266 ms against 168-475 ms).
        attrs <- terra::as.list(y)
        attrs$poly_ID <- remapIDs(as.character(attrs$poly_ID),
            namespace = namespace, rename = rename, ids = ids)
        terra::values(y) <- as.data.frame(attrs)
        y
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPolygon", "overlapPointDT"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids == "feat") {
            y@feat_ids <- remapIDs(y@feat_ids, rename = rename)
            return(y)
        }
        y@spat_ids <- remapIDs(y@spat_ids,
            namespace = namespace, rename = rename, ids = ids)
        y
    }
)

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPolygon", "overlapIntensityDT"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        poly_ID <- NULL # NSE
        if (ids != "cell" || !"poly_ID" %in% names(y@data)) return(y)
        dt <- data.table::copy(y@data)
        dt[, poly_ID := remapIDs(as.character(poly_ID),
            namespace = namespace, rename = rename, ids = ids)]
        y@data <- dt
        y
    }
)


# giottoPoints ####

# Points name their features in the geometry's feat_ID column; the ID cache
# follows it. A store renames as it is read, and its cache is renamed in
# place rather than read again from every point.

#' @rdname remapIDs
#' @export
setMethod("remapIDs", signature("giottoPoints", "missing"),
    function(x, y, ..., namespace = NULL, rename = NULL, ids = "cell") {
        if (ids != "feat") return(x)
        if (!inherits(x@spatVector, "SpatVector")) {
            x@spatVector <- remapIDs(x, x@spatVector, rename = rename,
                ids = ids)
            if (!all(is.na(x@unique_ID_cache))) {
                x@unique_ID_cache <- remapIDs(x@unique_ID_cache,
                    rename = rename)
            }
            return(x)
        }
        attrs <- terra::as.list(x@spatVector)
        attrs$feat_ID <- remapIDs(as.character(attrs$feat_ID),
            rename = rename)
        terra::values(x@spatVector) <- as.data.frame(attrs)
        .refresh_id_cache(x)
    }
)


# renames ####

# `c(old = "new")`: names and values unique non-empty IDs, no separator
.check_rename <- function(rename, site) {
    old <- names(rename)
    ok <- is.character(rename) && length(rename) > 0L && !is.null(old) &&
        !anyNA(old) && all(nzchar(old)) && !anyDuplicated(old) &&
        !anyNA(rename) && all(nzchar(rename)) && !anyDuplicated(rename)
    if (!ok) {
        stop(site, " `rename` must be a named character vector of unique ",
            "IDs, c(old = \"new\")", call. = FALSE)
    }
    # a rename may change an ID's namespace but never add or nest one
    new_ns <- lengths(regmatches(rename, gregexpr(.gm_id_sep, rename,
        fixed = TRUE)))
    old_ns <- grepl(.gm_id_sep, old, fixed = TRUE)
    if (any(new_ns > 1L | (new_ns == 1L & !old_ns))) {
        stop(site, " new IDs can contain '", .gm_id_sep, "' only to change ",
            "the namespace of an ID that has one; set one with `namespace =`",
            call. = FALSE)
    }
    invisible(rename)
}

# Rename the matching entries of an ID vector. A new ID that an entry not
# being renamed already uses would merge two IDs into one, so it is refused.
.rename_ids <- function(ids, rename, site = "[remapIDs]") {
    hit <- match(ids, names(rename))
    renamed <- !is.na(hit)
    if (!any(renamed)) return(ids)
    taken <- intersect(unname(rename[unique(hit[renamed])]), ids[!renamed])
    if (length(taken)) {
        stop(site, " new IDs already in use: ",
            toString(taken[seq_len(min(5L, length(taken)))]), call. = FALSE)
    }
    ids[renamed] <- unname(rename[hit[renamed]])
    ids
}
