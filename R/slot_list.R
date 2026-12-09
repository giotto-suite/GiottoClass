# List functions ####

# Every list_*() reads the keys walk of objManifest(), so on a giottoMulti
# they report what its getters return - stored, assemblable and per-sample
# content - rather than whatever its own slots happen to hold (adr/0011).
# Code pointer: they are to be retired in favour of
# objManifest(output = "data.table").

# list_*() are deprecated in favour of objManifest(output = "data.table")
# (adr/0011). Called from each one, so the user's frame is two up.
.list_deprecated <- function(fun, slot) {
    deprecate_soft("0.8.7", paste0(fun, "()"), "objManifest()",
        details = sprintf(paste0("Use `objManifest(gobject, slots = \"%s\", ",
            "output = \"data.table\")`."), slot),
        env = parent.frame(), user_env = parent.frame(2L))
}

# The key records of one slot that match `filters` (a NULL filter keeps
# everything). On a giotto these are the walk's entries, read straight off
# the nesting; a multi's come from its records method, which knows what its
# getters return.
.list_recs <- function(gobject, slot, filters = list()) {
    filters <- filters[!vapply(filters, is.null, logical(1L))]
    recs <- if (inherits(gobject, "giottoMulti")) {
        .manifest_records(gobject, slots = slot, detail = "keys",
            wenv = .manifest_wenv(), tags = FALSE)
    } else if (slot %in% c("cell_ID", "feat_ID")) {
        .manifest_ids(gobject, .manifest_wenv(), slot, detail = "keys")
    } else {
        lapply(.manifest_walk(gobject, slot, filters), function(e) {
            list(keys = e$keys, class = class(e$obj)[[1L]])
        })
    }
    .manifest_keep(recs, filters)
}

# One key across matching records, once each. NULL when there are none, as
# the list_*_names() functions have always returned.
.list_names <- function(gobject, slot, key, filters = list()) {
    out <- unique(vapply(.list_recs(gobject, slot, filters), function(r) {
        r$keys[[key]] %||% NA_character_
    }, character(1L)))
    if (length(out) == 0L) NULL else out
}

# The rows of one slot's key table: `cols` kept (keys, or `class`), one row
# per item - a multi's per-sample records collapse - and columns renamed to
# the list_*() names. NULL when empty, as the list_*() functions have always
# returned.
.list_slot <- function(gobject, slot, cols, filters = list(), rename = NULL) {
    recs <- .list_recs(gobject, slot, filters)
    if (length(recs) == 0L) return(NULL)
    out <- lapply(cols, function(cn) {
        vapply(recs, function(r) {
            v <- if (cn == "class") r$class else r$keys[[cn]]
            if (is.null(v)) NA_character_ else v
        }, character(1L))
    })
    names(out) <- if (is.null(rename)) cols else {
        ifelse(cols %in% names(rename), rename[cols], cols)
    }
    keep <- !duplicated(do.call(paste, c(out, sep = "\r")))
    data.table::setDT(lapply(out, `[`, keep))
}

# `return_uniques = TRUE`: the distinct names at each level of the slot.
.list_uniques <- function(gobject, slot, cols) {
    dt <- .list_slot(gobject, slot, cols)
    if (is.null(dt)) return(list())
    lapply(as.list(dt), unique)
}

#' @title list_giotto_data
#' @name list_giotto_data
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' list the available data within specified giotto object slot
#' @param gobject giotto object
#' @param slot giotto object slot of
#' interest (e.g. "expression", "spatial_locs", etc.)
#' @param ... additional params to pass
#' @returns names and locations of data within giotto object slot
#' @keywords internal
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_giotto_data(gobject = g, slot = "expression")
#' @export
list_giotto_data <- function(gobject = NULL,
    slot = NULL,
    ...) {
    .list_deprecated("list_giotto_data", slot)
    .list_giotto_data(gobject = gobject, slot = slot, ...)
}

.list_giotto_data <- function(gobject = NULL,
    slot = NULL,
    ...) {
    if (slot == "expression") {
        return(.list_expression(gobject = gobject, ...))
    }
    if (slot == "cell_metadata") {
        return(.list_cell_metadata(gobject = gobject, ...))
    }
    if (slot == "feat_metadata") {
        return(.list_feat_metadata(gobject = gobject, ...))
    }
    if (slot == "spatial_locs") {
        return(.list_spatial_locations(gobject = gobject, ...))
    }
    if (slot == "spatial_enrichment") {
        return(.list_spatial_enrichments(gobject = gobject, ...))
    }
    if (slot == "dimension_reduction") {
        return(.list_dim_reductions(gobject = gobject, ...))
    }
    if (slot == "nn_network") {
        return(.list_nearest_networks(gobject = gobject, ...))
    }
    if (slot == "spatial_info") {
        return(.list_spatial_info(gobject = gobject))
    }
    if (slot == "feat_info") {
        return(.list_feature_info(gobject = gobject))
    }
    if (slot == "spatial_network") {
        return(.list_spatial_networks(gobject = gobject, ...))
    }
    if (slot == "spatial_grid") {
        return(.list_spatial_grids(gobject = gobject, ...))
    }
    if (slot == "images") {
        return(.list_images_names(gobject = gobject, ...))
    }
}


#' @title list_expression
#' @name list_expression
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available matrices
#' @inheritParams data_access_params
#' @returns names and locations of available matrices as data.table.
#' col order matters.
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_expression(g)
#' @export
list_expression <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_deprecated("list_expression", "expression")
    .list_expression(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type)
}

.list_expression <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_slot(gobject, "expression", c("spat_unit", "feat_type", "name"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}



#' @title list_expression_names
#' @name list_expression_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available matrices names for a given spatial unit
#' and feature type
#' @inheritParams data_access_params
#' @returns vector with names of available matrices
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_expression_names(g, spat_unit = "cell", feat_type = "rna")
#' @export
list_expression_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_deprecated("list_expression_names", "expression")
    .list_expression_names(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type)
}

.list_expression_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    if (is.null(feat_type)) stop("feat_type must be given\n")
    .list_names(gobject, "expression", "name",
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}



#' @title List cell ID names
#' @name list_cell_id_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available cell id names. In effect, these names are
#' the spat_units and poly info in the gobject
#' @inheritParams data_access_params
#' @returns vector with names of available sets of cell_IDs
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_cell_id_names(g)
#' @export
list_cell_id_names <- function(gobject) {
    .list_deprecated("list_cell_id_names", "cell_ID")
    .list_cell_id_names(gobject = gobject)
}

.list_cell_id_names <- function(gobject) {
    .list_names(gobject, "cell_ID", "spat_unit")
}


#' @title List feat ID names
#' @name list_feat_id_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available feat id names In effect, these names are the
#' feat_types and feature info in the gobject
#' @inheritParams data_access_params
#' @returns vector with names of available sets of feat_IDs
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_feat_id_names(g)
#' @export
list_feat_id_names <- function(gobject) {
    .list_deprecated("list_feat_id_names", "feat_ID")
    .list_feat_id_names(gobject = gobject)
}

.list_feat_id_names <- function(gobject) {
    .list_names(gobject, "feat_ID", "feat_type")
}


#' @title list_cell_metadata
#' @name list_cell_metadata
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available cell metadata.
#' @inheritParams data_access_params
#' @returns names and locations of available cell metadata as data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_cell_metadata(g)
#' @export
list_cell_metadata <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_cell_metadata", "cell_metadata")
    .list_cell_metadata(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, return_uniques = return_uniques)
}

.list_cell_metadata <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "cell_metadata",
            c("spat_unit", "feat_type")))
    }
    .list_slot(gobject, "cell_metadata", c("spat_unit", "feat_type"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}



#' @title list_feat_metadata
#' @name list_feat_metadata
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available feature metadata
#' @inheritParams data_access_params
#' @returns names and locations of available feature metadata as data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_feat_metadata(g)
#' @export
list_feat_metadata <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_feat_metadata", "feat_metadata")
    .list_feat_metadata(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, return_uniques = return_uniques)
}

.list_feat_metadata <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "feat_metadata",
            c("spat_unit", "feat_type")))
    }
    .list_slot(gobject, "feat_metadata", c("spat_unit", "feat_type"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}



#' @title list_spatial_locations
#' @name list_spatial_locations
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' shows the available spatial locations
#' @inheritParams data_access_params
#' @returns names and locations of available data.table as data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_spatial_locations(g)
#' @export
list_spatial_locations <- function(gobject,
    spat_unit = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_spatial_locations", "spatial_locs")
    .list_spatial_locations(gobject = gobject, spat_unit = spat_unit,
        return_uniques = return_uniques)
}

.list_spatial_locations <- function(gobject,
    spat_unit = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "spatial_locs", c("spat_unit", "name")))
    }
    .list_slot(gobject, "spatial_locs", c("spat_unit", "name"),
        filters = list(spat_unit = spat_unit))
}




#' @title list_spatial_locations_names
#' @name list_spatial_locations_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' lists the available spatial location names for a given spatial
#' unit
#' @inheritParams data_access_params
#' @returns vector with names of available spatial locations
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_spatial_locations_names(g, spat_unit = "cell")
#' @export
list_spatial_locations_names <- function(gobject,
    spat_unit = NULL) {
    .list_deprecated("list_spatial_locations_names", "spatial_locs")
    .list_spatial_locations_names(gobject = gobject, spat_unit = spat_unit)
}

.list_spatial_locations_names <- function(gobject,
    spat_unit = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    .list_names(gobject, "spatial_locs", "name",
        filters = list(spat_unit = spat_unit))
}



#' @title list_spatial_enrichments
#' @name list_spatial_enrichments
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available spatial enrichment results
#' @inheritParams data_access_params
#' @returns names and locations of available data as data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_spatial_enrichments(g)
#' @export
list_spatial_enrichments <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_deprecated("list_spatial_enrichments", "spatial_enrichment")
    .list_spatial_enrichments(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type)
}

.list_spatial_enrichments <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_slot(gobject, "spatial_enrichment",
        c("spat_unit", "feat_type", "name"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}





#' @title list_spatial_enrichments_names
#' @name list_spatial_enrichments_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' returns the available spatial enrichment names for a given
#' spatial unit
#' @inheritParams data_access_params
#' @returns vector of names for available spatial enrichments
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_spatial_enrichments_names(g, spat_unit = "aggregate", feat_type = "rna")
#' @export
list_spatial_enrichments_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    .list_deprecated("list_spatial_enrichments_names", "spatial_enrichment")
    .list_spatial_enrichments_names(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type)
}

.list_spatial_enrichments_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    if (is.null(feat_type)) stop("feat_type must be given\n")
    .list_names(gobject, "spatial_enrichment", "name",
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}





#' @title list_dim_reductions
#' @name list_dim_reductions
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available dimension reductions
#' @inheritParams data_access_params
#' @param data_type "cells" or "feats" data used in dim reduction
#' @param dim_type dimensional reduction method (e.g. "pca", "umap")
#' @returns names and locations of dimension reduction as a data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_dim_reductions(g)
#' @export
list_dim_reductions <- function(gobject,
    data_type = NULL,
    spat_unit = NULL,
    feat_type = NULL,
    dim_type = NULL) {
    .list_deprecated("list_dim_reductions", "dimension_reduction")
    .list_dim_reductions(gobject = gobject, data_type = data_type,
        spat_unit = spat_unit, feat_type = feat_type, dim_type = dim_type)
}

.list_dim_reductions <- function(gobject,
    data_type = NULL,
    spat_unit = NULL,
    feat_type = NULL,
    dim_type = NULL) {
    .list_slot(gobject, "dimension_reduction",
        c("reduction", "spat_unit", "feat_type", "reduction_method", "name"),
        filters = list(reduction = data_type, spat_unit = spat_unit,
            feat_type = feat_type, reduction_method = dim_type),
        rename = c(reduction = "data_type", reduction_method = "dim_type"))
}



#' @title list_dim_reductions_names
#' @name list_dim_reductions_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available dimension reductions object names
#' @inheritParams data_access_params
#' @param data_type cells or feats dim reduction
#' @param dim_type dimensional reduction type (method)
#' @returns names of dimension reduction object
#' @details function that can be used to find which names have been used
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_dim_reductions_names(g,
#'     spat_unit = "cell", feat_type = "rna",
#'     dim_type = "pca"
#' )
#' @export
list_dim_reductions_names <- function(gobject,
    data_type = "cells",
    spat_unit = NULL,
    feat_type = NULL,
    dim_type = NULL) {
    .list_deprecated("list_dim_reductions_names", "dimension_reduction")
    .list_dim_reductions_names(gobject = gobject, data_type = data_type,
        spat_unit = spat_unit, feat_type = feat_type, dim_type = dim_type)
}

.list_dim_reductions_names <- function(gobject,
    data_type = "cells",
    spat_unit = NULL,
    feat_type = NULL,
    dim_type = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    if (is.null(feat_type)) stop("feat_type must be given\n")
    if (is.null(dim_type)) stop("dim_type must be given\n")
    .list_names(gobject, "dimension_reduction", "name",
        filters = list(reduction = data_type, spat_unit = spat_unit,
            feat_type = feat_type, reduction_method = dim_type))
}



#' @title list_nearest_networks
#' @name list_nearest_networks
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available nearest neighbor network information
#' @inheritParams data_access_params
#' @param nn_type nearest neighbor method (e.g. "sNN", "kNN")
#' @returns names and locations of nearest neighbor networks as a data.table
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_nearest_networks(g)
#' @export
list_nearest_networks <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    nn_type = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_nearest_networks", "nn_network")
    .list_nearest_networks(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, nn_type = nn_type,
        return_uniques = return_uniques)
}

.list_nearest_networks <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    nn_type = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "nn_network",
            c("spat_unit", "feat_type", "nn_type", "name")))
    }
    .list_slot(gobject, "nn_network",
        c("spat_unit", "feat_type", "nn_type", "name"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type,
            nn_type = nn_type))
}



#' @title list_nearest_networks_names
#' @name list_nearest_networks_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available nearest neighbor network object names
#' @inheritParams data_access_params
#' @param nn_type nearest neighbor method (e.g. "sNN", "kNN")
#' @returns names of nearest neighbor network object
#' @details function that can be used to find which names have been used
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_nearest_networks_names(g,
#'     spat_unit = "cell", feat_type = "rna",
#'     nn_type = "sNN"
#' )
#' @export
list_nearest_networks_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    nn_type = NULL) {
    .list_deprecated("list_nearest_networks_names", "nn_network")
    .list_nearest_networks_names(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, nn_type = nn_type)
}

.list_nearest_networks_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    nn_type = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    if (is.null(feat_type)) stop("feat_type must be given\n")
    if (is.null(nn_type)) stop("nn_type must be given\n")
    .list_names(gobject, "nn_network", "name",
        filters = list(spat_unit = spat_unit, feat_type = feat_type,
            nn_type = nn_type))
}



#' @title list_spatial_info
#' @name list_spatial_info
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available giotto spatial polygon information
#' @param gobject giotto object
#' @returns names of available spatial polygon information
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_spatial_info(g)
#' @export
list_spatial_info <- function(gobject) {
    .list_deprecated("list_spatial_info", "spatial_info")
    .list_spatial_info(gobject = gobject)
}

.list_spatial_info <- function(gobject) {
    .list_slot(gobject, "spatial_info", "name",
        rename = c(name = "spat_info"))
}




#' @title list_spatial_info_names
#' @name list_spatial_info_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available names for giotto spatial polygon
#' information
#' @param gobject giotto object
#' @returns vector with names of available spatial polygon information
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_spatial_info_names(g)
#' @export
list_spatial_info_names <- function(gobject) {
    .list_deprecated("list_spatial_info_names", "spatial_info")
    .list_spatial_info_names(gobject = gobject)
}

.list_spatial_info_names <- function(gobject) {
    .list_names(gobject, "spatial_info", "name")
}



#' @title list_feature_info
#' @name list_feature_info
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available giotto spatial feature information
#' @param gobject giotto object
#' @returns names of available feature information
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_feature_info(g)
#' @export
list_feature_info <- function(gobject) {
    .list_deprecated("list_feature_info", "feat_info")
    .list_feature_info(gobject = gobject)
}

.list_feature_info <- function(gobject) {
    .list_slot(gobject, "feat_info", "feat_type",
        rename = c(feat_type = "feat_info"))
}


#' @title list_feature_info_names
#' @name list_feature_info_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available names for giotto feature information
#' @param gobject giotto object
#' @returns vector with names of available feature information
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_feature_info_names(g)
#' @export
list_feature_info_names <- function(gobject) {
    .list_deprecated("list_feature_info_names", "feat_info")
    .list_feature_info_names(gobject = gobject)
}

.list_feature_info_names <- function(gobject) {
    .list_names(gobject, "feat_info", "feat_type")
}



#' @title list_spatial_networks
#' @name list_spatial_networks
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available spatial networks that are attached to
#' the Giotto object
#' @inheritParams data_access_params
#' @returns data.table of names and locations of available spatial networks,
#' col order matters or list of unique nestings
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#'
#' list_spatial_networks(g)
#' @export
list_spatial_networks <- function(gobject,
    spat_unit = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_spatial_networks", "spatial_network")
    .list_spatial_networks(gobject = gobject, spat_unit = spat_unit,
        return_uniques = return_uniques)
}

.list_spatial_networks <- function(gobject,
    spat_unit = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "spatial_network",
            c("spat_unit", "name")))
    }
    .list_slot(gobject, "spatial_network", c("spat_unit", "name"),
        filters = list(spat_unit = spat_unit))
}


#' @title list_spatial_networks_names
#' @name list_spatial_networks_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available names for giotto feature information
#' @inheritParams data_access_params
#' @returns vector with names of available feature information
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' list_spatial_networks_names(g, spat_unit = "cell")
#' @export
list_spatial_networks_names <- function(gobject,
    spat_unit = NULL) {
    .list_deprecated("list_spatial_networks_names", "spatial_network")
    .list_spatial_networks_names(gobject = gobject, spat_unit = spat_unit)
}

.list_spatial_networks_names <- function(gobject,
    spat_unit = NULL) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    .list_names(gobject, "spatial_network", "name",
        filters = list(spat_unit = spat_unit))
}




#' @title list_spatial_grids
#' @name list_spatial_grids
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available spatial grids that are attached to the
#' Giotto object
#' @inheritParams data_access_params
#' @returns data.table of names and locations of available spatial grids.
#' col order matters
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#' g <- createSpatialGrid(g, sdimx_stepsize = 5, sdimy_stepsize = 5)
#'
#' list_spatial_grids(g)
#' @export
list_spatial_grids <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_spatial_grids", "spatial_grid")
    .list_spatial_grids(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, return_uniques = return_uniques)
}

.list_spatial_grids <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    if (isTRUE(return_uniques)) {
        return(.list_uniques(gobject, "spatial_grid",
            c("spat_unit", "feat_type", "name")))
    }
    .list_slot(gobject, "spatial_grid", c("spat_unit", "feat_type", "name"),
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}




#' @title list_spatial_grids_names
#' @name list_spatial_grids_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available spatial grids name for a given spatial
#' unit that are attached to the Giotto object
#' @inheritParams data_access_params
#' @param return_uniques return unique nesting
#' names (ignores if final object exists/is correct class)
#' @returns vector with names of available spatial grids names
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#' g <- createSpatialGrid(g, sdimx_stepsize = 5, sdimy_stepsize = 5)
#'
#' list_spatial_grids_names(g, spat_unit = "cell", feat_type = "rna")
#' @export
list_spatial_grids_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    .list_deprecated("list_spatial_grids_names", "spatial_grid")
    .list_spatial_grids_names(gobject = gobject, spat_unit = spat_unit,
        feat_type = feat_type, return_uniques = return_uniques)
}

.list_spatial_grids_names <- function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    return_uniques = FALSE) {
    if (is.null(spat_unit)) stop("spat_unit must be given\n")
    if (is.null(feat_type)) stop("feat_type must be given\n")
    .list_names(gobject, "spatial_grid", "name",
        filters = list(spat_unit = spat_unit, feat_type = feat_type))
}


#' @title list_images
#' @name list_images
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' Prints the available giotto images that are attached to the
#' Giotto object
#' @param gobject giotto object
#' @param img_type "image" or "largeImage"
#' @returns data.table of giotto image names attached to the giotto object
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#' list_images(g)
#' list_images(g, img_type = "largeImage")
#' @export
list_images <- function(gobject,
    img_type = NULL) {
    .list_deprecated("list_images", "images")
    .list_images(gobject = gobject, img_type = img_type)
}

.list_images <- function(gobject,
    img_type = NULL) {
    dt <- .list_slot(gobject, "images", c("name", "class"))
    if (is.null(dt)) return(NULL)
    types <- ifelse(dt$class == "giottoImage", "image", "largeImage")
    dt <- data.table::data.table(name = dt$name, img_type = types)
    if (!is.null(img_type)) dt <- dt[types %in% img_type]
    if (nrow(dt) == 0L) NULL else dt
}



#' @title list_images_names
#' @name list_images_names
#' @description
#' `r lifecycle::badge("deprecated")` Use [objManifest()] with
#' `output = "data.table"` instead, which lists every slot.
#'
#' return the available image names for a given image type that
#' are attached to the Giotto object
#' @param gobject a giotto object
#' @param img_type passing NULL (default) gets all image names. Can further
#' specify "image" or "largeImage"
#' @returns vector with names of available image names
#' @examples
#' g <- GiottoData::loadGiottoMini("vizgen")
#' list_images_names(g)
#' list_images_names(g, img_type = "largeImage")
#' @export
list_images_names <- function(gobject,
    img_type = NULL) {
    .list_deprecated("list_images_names", "images")
    .list_images_names(gobject = gobject, img_type = img_type)
}

.list_images_names <- function(gobject,
    img_type = NULL) {
    if (!is.null(img_type)) {
        img_type <- match.arg(img_type, choices = c("image", "largeImage"))
    }

    img_names <- .list_images(gobject, img_type = img_type)$name
    return(img_names)
}
