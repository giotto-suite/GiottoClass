#' @include classes-utils.R manifest.R
NULL


# getGiotto() and gkey: fetch one subobject by its keys ####
#
# The read counterpart of setGiotto() (adr/0012). getGiotto() runs the keys
# walk of objManifest() (adr/0011), keeps the records matching what it is
# given, and fetches the one match through that slot's typed getter, so
# narrowing, `sample::` namespacing, assembly and store handling stay where
# they are. It never reads a slot itself.

# The typed getter for each slot, called with a record's keys and the read
# settings, returning the subobject.
.GETGIOTTO_FETCH <- list(
    expression = function(x, k, ...) getExpression(x, spat_unit = k$spat_unit,
        feat_type = k$feat_type, values = k$name, output = "exprObj", ...),
    cell_metadata = function(x, k, ...) getCellMetadata(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type,
        output = "cellMetaObj", ...),
    feat_metadata = function(x, k, ...) getFeatureMetadata(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type,
        output = "featMetaObj", ...),
    spatial_locs = function(x, k, ...) getSpatialLocations(x,
        spat_unit = k$spat_unit, name = k$name, output = "spatLocsObj", ...),
    spatial_info = function(x, k, ...) getPolygonInfo(x, name = k$name,
        return_giottoPolygon = TRUE, ...),
    feat_info = function(x, k, ...) getFeatureInfo(x, feat_type = k$feat_type,
        return_giottoPoints = TRUE, ...),
    dimension_reduction = function(x, k, ...) getDimReduction(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type, name = k$name,
        reduction = k$reduction, reduction_method = k$reduction_method,
        output = "dimObj", ...),
    nn_network = function(x, k, ...) getNearestNetwork(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type, nn_type = k$nn_type,
        name = k$name, output = "nnNetObj", ...),
    spatial_network = function(x, k, ...) getSpatialNetwork(x,
        spat_unit = k$spat_unit, name = k$name, output = "spatialNetworkObj",
        ...),
    spatial_enrichment = function(x, k, ...) getSpatialEnrichment(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type, name = k$name,
        output = "spatEnrObj", ...),
    spatial_grid = function(x, k, ...) getSpatialGrid(x,
        spat_unit = k$spat_unit, feat_type = k$feat_type, name = k$name,
        return_grid_Obj = TRUE, ...),
    images = function(x, k, ...) getGiottoImage(x, name = k$name, ...)
)

#' @title Get one subobject by its keys
#' @name getGiotto
#' @description
#' The read counterpart of [setGiotto()]: fetch the one subobject the keys
#' given name, whichever slot it is in. The keys are matched against
#' [objManifest()]'s records as [gkey()] describes; `spat_unit` and
#' `feat_type` not given are the object's defaults. One match
#' is fetched through that slot's typed getter (such as [getExpression()]),
#' so it comes back exactly as that getter returns it. No match is an error
#' listing what exists. Several matches in one slot are left to its getter's
#' default, so `getGiotto(g, slot = "expression")` reads what
#' `getExpression(g)` does. Matches in several slots are an error naming the
#' key that tells them apart: `raw` is both an expression matrix and a set of
#' spatial locations, so `getGiotto(g, name = "raw")` asks for `slot =`.
#'
#' On a `giottoMulti`, one item across its samples is one match, read as the
#' multi's getter returns it. Locations, polygons, points and images are read
#' one sample at a time, so name the sample with `samples =` or the
#' `"sample::name"` shorthand.
#' @param gobject `giotto` or `giottoMulti` object
#' @param slot character. The slot, such as `"expression"`. `NULL` searches
#'   every slot
#' @param spat_unit,feat_type,name character. Keys of the subobject. On a
#'   `giottoMulti`, `name` takes the `"sample::name"` shorthand for
#'   `samples =` (see [getExpression()])
#' @param ... the remaining keys, named as the typed getters name them
#'   (`reduction`, `reduction_method`, `nn_type`), or name params such as
#'   `expression_values` (see [gkey()])
#' @param key a [gkey()], or its string form. Keys given beside it take
#'   precedence over its own (see [gkey()]). A list of them reads one
#'   subobject per key, each matching exactly one, and returns them as a list
#'   with the names of `key`
#' @param view,space,samples settings of the read, passed to the typed
#'   getter where it takes them
#' @returns the subobject, as its typed getter returns it, or a list of them
#'   for a list of keys
#' @seealso [gkey()], [objManifest()]
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' getGiotto(g, slot = "expression", name = "normalized")
#' getGiotto(g, name = "pca")
#' getGiotto(g, key = gkey(slot = "spatial_locs", name = "raw"))
#' @export
getGiotto <- function(gobject, slot = NULL, spat_unit = NULL,
    feat_type = NULL, name = NULL, ..., key = NULL, view = NULL,
    space = NULL, samples = NULL) {
    site <- "getGiotto"
    dots <- list(...)
    if (length(dots) > 0L && is.null(names(dots))) {
        stop("[getGiotto] `...` takes named keys", call. = FALSE)
    }
    given <- .key_fields(c(list(slot = slot, spat_unit = spat_unit,
        feat_type = feat_type, name = name), dots), site)
    # On a giotto the read resolves its view once for every key it reads
    # (.view_keeps()). A giottoMulti's getters narrow samples and frames by
    # the view themselves, so there each getter resolves it.
    keeps <- if (!is.null(view) && !inherits(gobject, "giottoMulti")) {
        checkmate::assert_string(view, .var.name = "view")
        .view_keeps(gobject, view)
    }
    # a list of keys reads one subobject per key, as spatValues() reads one
    # table per svkey; what the call gives refines each
    if (is.list(key) && !isS4(key)) {
        checkmate::assert_list(key, min.len = 1L, .var.name = "key")
        return(lapply(key, function(k) {
            .getgiotto_one(gobject, .key_over(gkey(k), given), view = view,
                space = space, samples = samples, site = site,
                keeps = keeps)
        }))
    }
    # a key is a template the call refines (adr/0012)
    k <- .key_over(if (is.null(key)) methods::new("gkey") else gkey(key),
        given)
    .getgiotto_one(gobject, k, view = view, space = space,
        samples = samples, site = site, keeps = keeps)
}

# The one subobject a key matches, read under the settings.
.getgiotto_one <- function(gobject, k, view = NULL, space = NULL,
    samples = NULL, site = "getGiotto", keeps = NULL) {
    # a search runs in one spat_unit; an svkey's several are spatValues()'s
    if (length(k@spat_unit) > 1L) {
        stop(sprintf(paste0("[%s] a key reads one spat_unit, got: %s. Pass ",
            "a list of keys, one per unit."), site,
            paste(k@spat_unit, collapse = ", ")), call. = FALSE)
    }
    # `sample::name` narrows the read; it never selects a different record
    if (inherits(gobject, "giottoMulti") && !is.null(k@name)) {
        p <- .gm_parse_name_samples(gobject, k@name, samples, site)
        k@name <- p$name
        samples <- p$samples
    }

    hits <- .key_unique(.key_lookup(gobject, k, site = site))
    if (length(hits) == 0L) {
        .getgiotto_none(.key_lookup(gobject, methods::new("gkey"),
            slots = k@slot, all = TRUE), .gkey_keys(k), site)
    }
    # matches across slots are different kinds of object, so naming one is
    # the caller's; within a slot, the getter's default chooses
    if (length(unique(vapply(hits, `[[`, "", "slot"))) > 1L) {
        .getgiotto_many(hits, .gkey_keys(k), site)
    }

    sn <- hits[[1L]]$slot
    settings <- list(view = view, space = space, samples = samples)
    settings <- settings[!vapply(settings, is.null, logical(1L))]
    # the read's shared surviving sets, applied by the step these slots'
    # giotto getters end with
    if (!is.null(keeps) && sn %in% .GETGIOTTO_VIEWED) {
        obj <- do.call(.GETGIOTTO_FETCH[[sn]],
            c(list(gobject, .key_fetch_keys(hits, k)),
                settings[names(settings) == "samples"]))
        return(.apply_view_space(obj, gobject, view = view, space = space,
            keeps = keeps))
    }
    do.call(.GETGIOTTO_FETCH[[sn]],
        c(list(gobject, .key_fetch_keys(hits, k)), settings))
}

# The slots whose giotto getter applies view / space by .apply_view_space()
# as its last step.
.GETGIOTTO_VIEWED <- c("expression", "cell_metadata", "feat_metadata",
    "spatial_locs", "spatial_info", "feat_info", "dimension_reduction",
    "nn_network", "spatial_network", "spatial_enrichment", "images")

# The keys to fetch a slot's matches by: the one match's, or, with several,
# theirs less the fields the key leaves open, so the typed getter's default
# chooses among them as a read naming none always did.
.key_fetch_keys <- function(hits, k) {
    ids <- unique(lapply(hits, `[[`, "keys"))
    keys <- ids[[1L]]
    if (length(ids) > 1L) {
        for (f in c("name", "reduction_method", "nn_type")) {
            if (is.null(slot(k, f))) keys[[f]] <- NULL
        }
    }
    keys
}


# Key lookup ####
#
# One narrowing for every consumer of a key: getGiotto() fetches the one
# record it leaves, spatValues() reads values from the records of each slot
# it searches, in its order. A key with no slot searches every slot. A
# search runs in one spat_unit; spatValues() runs one per unit of an svkey.

# The records of `gobject` a key matches, at `detail`, in `slots` order.
# `all = TRUE` skips the matching, for listing what exists.
.key_lookup <- function(gobject, k, slots = NULL, detail = "keys",
    site = "getGiotto", all = FALSE) {
    slots <- k@slot %||% slots %||% names(.GETGIOTTO_FETCH)
    bad <- setdiff(slots, names(.GETGIOTTO_FETCH))
    if (length(bad) > 0L) {
        stop(sprintf("[%s] unknown slot '%s'. Slots: %s", site, bad[[1L]],
            paste(names(.GETGIOTTO_FETCH), collapse = ", ")), call. = FALSE)
    }
    given <- .gkey_keys(k)
    given$slot <- NULL
    su_default <- .getgiotto_default(gobject, "spat_unit")
    # on a giotto the walk prunes by spat_unit, so a lookup reads only the
    # units it asks for; a multi's records are kept or dropped whole, which
    # would lose the slots not keyed by it
    filters <- if (!all && !inherits(gobject, "giottoMulti")) {
        list(spat_unit = given$spat_unit %||% su_default)
    }
    recs <- .manifest_records(gobject, slots = slots, detail = detail,
        wenv = .manifest_wenv(), tags = FALSE,
        filters = filters[!vapply(filters, is.null, logical(1L))])
    recs <- recs[vapply(recs, function(r) r$slot %in% slots, logical(1L))]
    if (all) return(recs)
    recs <- .key_match(gobject, recs, given, su_default)
    recs[order(match(vapply(recs, `[[`, "", "slot"), slots))]
}

# The records matching a key's fields (adr/0012). The axes, `spat_unit` and
# `feat_type`, narrow only the records keyed by them, given or not: not
# given, they are the object's defaults, as the typed getters fill them, as
# is a reduction's `"cells"`. The other fields name a subobject, so a record
# without them does not match. A polygon set's name is its spat_unit.
.key_match <- function(gobject, recs, given,
    su_default = .getgiotto_default(gobject, "spat_unit")) {
    # one default feat_type per spat_unit, looked up once
    ft_defaults <- new.env(parent = emptyenv())
    ft_default <- function(su) {
        at <- su %||% "\001"
        if (is.null(ft_defaults[[at]])) {
            ft_defaults[[at]] <- list(.getgiotto_default(gobject,
                "feat_type", spat_unit = su))
        }
        ft_defaults[[at]][[1L]]
    }
    keep <- vapply(recs, function(r) {
        rk <- r$keys
        polys <- r$slot == "spatial_info"
        if (polys) rk$spat_unit <- rk$name
        for (f in setdiff(names(given), c("spat_unit", "feat_type"))) {
            if (!isTRUE(rk[[f]] %in% given[[f]])) return(FALSE)
        }
        su <- given$spat_unit %||%
            if (!(polys && !is.null(given$name))) su_default
        if (!is.null(su) && !is.null(rk$spat_unit) &&
            !rk$spat_unit %in% su) {
            return(FALSE)
        }
        ft <- given$feat_type %||% ft_default(rk$spat_unit)
        if (!is.null(ft) && !is.null(rk$feat_type) &&
            !rk$feat_type %in% ft) {
            return(FALSE)
        }
        if (is.null(given$reduction) && !is.null(rk$reduction) &&
            rk$reduction != "cells") {
            return(FALSE)
        }
        TRUE
    }, logical(1L))
    recs[keep]
}

# One record per subobject: a multi's per-sample records of one item are
# one match.
.key_unique <- function(recs) {
    ids <- vapply(recs, function(r) {
        paste(c(r$slot, unlist(r$keys)), collapse = "\r")
    }, character(1L))
    recs[!duplicated(ids)]
}

.getgiotto_default <- function(gobject, axis, spat_unit = NULL) {
    out <- tryCatch(suppressWarnings(if (inherits(gobject, "giottoMulti")) {
        .gm_default_handle(gobject, axis)
    } else if (axis == "spat_unit") {
        set_default_spat_unit(gobject)
    } else {
        set_default_feat_type(gobject,
            spat_unit = spat_unit %||% set_default_spat_unit(gobject))
    }), error = function(e) NULL)
    if (length(out) == 0L || is.na(out[[1L]])) NULL else as.character(out)
}

.getgiotto_describe <- function(r) {
    keys <- unlist(r$keys)
    sprintf("%s (%s)", r$slot,
        paste(sprintf("%s = \"%s\"", names(keys), keys), collapse = ", "))
}

.getgiotto_none <- function(recs, given, site) {
    near <- if (!is.null(given$name)) {
        Filter(function(r) identical(r$keys$name, given$name), recs)
    }
    shown <- if (length(near) > 0L) near else recs
    stop(sprintf(paste0("[%s] nothing matches %s.%s%s"), site,
        paste(sprintf("%s = \"%s\"", names(given), unlist(given)),
            collapse = ", "),
        if (length(near) > 0L) " Under that name: " else " Available: ",
        paste(utils::head(unique(vapply(shown, .getgiotto_describe,
            character(1L))), 20L), collapse = "; ")), call. = FALSE)
}

# More than one match: name the keys that tell the candidates apart.
.getgiotto_many <- function(hits, given, site) {
    fields <- c("slot", .MANIFEST_KEY_FIELDS)
    vals <- lapply(fields, function(f) {
        vapply(hits, function(r) {
            if (f == "slot") r$slot else r$keys[[f]] %||% NA_character_
        }, character(1L))
    })
    names(vals) <- fields
    split_by <- fields[vapply(vals, function(v) {
        length(unique(v)) > 1L
    }, logical(1L))]
    stop(sprintf(paste0("[%s] %d subobjects match: %s. Pass %s to pick ",
        "one."), site, length(hits),
        paste(vapply(hits, .getgiotto_describe, character(1L)),
            collapse = "; "),
        paste(sprintf("`%s =`", split_by), collapse = " or ")),
        call. = FALSE)
}


## gkey ####

#' @title Subobject key
#' @name gkey
#' @description
#' Where a subobject is, as a value: its `slot` and the keys of its
#' [objManifest()] record. [getGiotto()] reads one with `key =`, and the
#' analysis verbs take one for their input. A key may leave its slot out,
#' to be searched for in every slot: `getGiotto()` then needs it to match
#' exactly one subobject, while [spatValues()] reads from the first slot
#' holding the values. A key names one spat_unit, since a search runs in
#' one; an [svkey()] may name several, each searched in turn and the values
#' stacked. A key carries no `view`, `space`
#' or `samples`: one subobject has one key, read under any setting. A
#' consumer that must remember how something was read keeps the key and the
#' settings side by side. [svkey()] makes the same key plus the values to read
#' from there.
#'
#' The slot can be given by a name param that implies it, as for
#' [spatValues()]: `expression_values = "raw"` is `slot = "expression",
#' name = "raw"`. See *Name params*.
#'
#' A key matches the subobjects whose records carry its fields. `spat_unit`
#' and `feat_type` narrow only the slots keyed by them, so a `feat_type`
#' does not rule out spatial locations; not given, they are the object's
#' defaults. The other fields name a subobject and rule out slots without
#' them. A polygon set's name is its `spat_unit`.
#'
#' A key is a template: params given beside it, to `getGiotto()`, a verb or
#' `spatValues()`, take precedence over its own fields, since a stored key may
#' be stale. One that names another slot replaces the key's slot and the
#' fields that only meant something there.
#'
#' The string form is `@slot/feat_type/name/method`, each part
#' percent-encoded, where `method` is the reduction method of a dimension
#' reduction or the type of a nearest-neighbour network. A value key appends
#' the item, such as a gene: `@expression/rna/normalized//Gfap`. The string
#' form leaves `spat_unit` (and a reduction's `cells` / `feats`) to the
#' object's defaults.
#' @section Name params:
#' Each names a subobject in one slot:
#' * `expression_values`: an expression matrix
#' * `spat_loc_name`: spatial locations
#' * `spat_enr_name`: a spatial enrichment
#' * `poly_info`: a polygon set
#' * `dim_reduction_to_use`, `dim_reduction_name`: a dimension reduction's
#'   method and name
#' * `nn_network_to_use`, `network_name`: a nearest-neighbour network's type
#'   and name
#' * `spatial_network_name`: a spatial network
#' @param slot character. The slot, such as `"expression"`, or a key's
#'   string form. `NULL` searches every slot
#' @param spat_unit character. The spatial unit
#' @param feat_type,name character. Keys of the subobject
#' @param ... the remaining keys, `reduction`, `reduction_method`, `nn_type`,
#'   or name params (see *Name params*)
#' @returns a `gkey`
#' @seealso [getGiotto()], [svkey()]
#' @examples
#' k <- gkey(slot = "expression", feat_type = "rna", name = "normalized")
#' k
#' as.character(k)
#' gkey(expression_values = "normalized", feat_type = "rna")
#' gkey("@dimension_reduction/rna/pca/pca")
#' @export
gkey <- function(slot = NULL, spat_unit = NULL, feat_type = NULL,
    name = NULL, ...) {
    if (inherits(slot, "gkey")) return(slot)
    dots <- list(...)
    reading <- intersect(names(dots), c("view", "space", "samples"))
    if (length(reading) > 0L) {
        stop(sprintf(paste0("[gkey] a key is identity only and takes no `%s`; ",
            "pass it to the read instead (getGiotto(..., %s = ))."),
            reading[[1L]], reading[[1L]]), call. = FALSE)
    }
    checkmate::assert_string(spat_unit, null.ok = TRUE, .var.name = "spat_unit")
    if (is.character(slot) && length(slot) == 1L && startsWith(slot, "@")) {
        if (!is.null(spat_unit) || !is.null(feat_type) || !is.null(name) ||
            length(dots) > 0L) {
            stop("[gkey] pass a key's string form alone", call. = FALSE)
        }
        return(.gkey_parse(slot))
    }
    fields <- .key_fields(c(list(slot = slot, spat_unit = spat_unit,
        feat_type = feat_type, name = name), dots), "gkey")
    do.call(methods::new, c(list(Class = "gkey"), fields))
}

# The name params, each naming a subobject in one slot: the slot it implies
# and the key field it sets. Kept from spatValues()'s signature, so a param
# says which slot it reads without the caller knowing slot names.
.KEY_NAME_PARAMS <- list(
    expression_values = c("expression", "name"),
    spat_loc_name = c("spatial_locs", "name"),
    spat_enr_name = c("spatial_enrichment", "name"),
    poly_info = c("spatial_info", "name"),
    dim_reduction_to_use = c("dimension_reduction", "reduction_method"),
    dim_reduction_name = c("dimension_reduction", "name"),
    nn_network_to_use = c("nn_network", "nn_type"),
    network_name = c("nn_network", "name"),
    spatial_network_name = c("spatial_network", "name")
)

# Key fields from keys and name params given together: name params set the
# field they name and imply their slot. Params implying two slots, or a slot
# other than `slot =`, are an error, since they would search different
# places. Returns the non-NULL fields; `slot` NULL means unscoped.
.key_fields <- function(args, site) {
    args <- args[!vapply(args, is.null, logical(1L))]
    known <- c("slot", .MANIFEST_KEY_FIELDS, names(.KEY_NAME_PARAMS))
    bad <- setdiff(names(args), known)
    if (length(bad) > 0L) {
        stop(sprintf(paste0("[%s] unknown key(s): %s. Keys: %s"), site,
            paste(bad, collapse = ", "), paste(known, collapse = ", ")),
            call. = FALSE)
    }
    if (!is.null(args$slot) && !args$slot %in% names(.MANIFEST_NESTING)) {
        stop(sprintf("[%s] unknown slot '%s'. Slots: %s", site, args$slot,
            paste(names(.MANIFEST_NESTING), collapse = ", ")), call. = FALSE)
    }
    named <- intersect(names(args), names(.KEY_NAME_PARAMS))
    implied <- vapply(named, function(p) .KEY_NAME_PARAMS[[p]][[1L]],
        character(1L))
    slots <- unique(c(args$slot, implied))
    if (length(slots) > 1L) {
        clash <- named[implied != slots[[1L]]][[1L]]
        stop(sprintf(paste0("[%s] `%s` searches \"%s\", which conflicts ",
            "with \"%s\""), site, clash, .KEY_NAME_PARAMS[[clash]][[1L]],
            slots[[1L]]), call. = FALSE)
    }
    for (f in setdiff(names(args), "spat_unit")) {
        checkmate::assert_string(args[[f]], .var.name = f)
    }
    checkmate::assert_character(args$spat_unit, min.len = 1L,
        any.missing = FALSE, null.ok = TRUE, .var.name = "spat_unit")
    out <- args[intersect(names(args), c("slot", .MANIFEST_KEY_FIELDS))]
    if (length(slots) == 1L) out$slot <- slots
    for (p in named) {
        f <- .KEY_NAME_PARAMS[[p]][[2L]]
        if (!is.null(args[[f]]) && !identical(args[[f]], args[[p]])) {
            stop(sprintf("[%s] `%s = \"%s\"` and `%s = \"%s\"` disagree",
                site, f, out[[f]], p, args[[p]]), call. = FALSE)
        }
        out[[f]] <- args[[p]]
    }
    # a gkey is identity only (adr/0012); an svkey describes a column of a
    # spatValues() report, which reads its `sample::` prefix as `samples =`
    if (!is.null(out$name) && grepl(.gm_id_sep, out$name, fixed = TRUE) &&
        site == "gkey") {
        stop(sprintf(paste0("[%s] a key's name cannot contain '%s': ",
            "\"<sample>::<name>\" narrows a read, so pass samples = to the ",
            "read instead."), site, .gm_id_sep), call. = FALSE)
    }
    out
}

# A key with fields laid over it: they take precedence, a key being a
# template the call refines (adr/0012). Fields in another slot than the
# key's replace its slot and drop what only meant something there; a key
# with no slot keeps them. Works on any gkey, svkeys included; `fields` may
# also carry an svkey's `feats`.
.key_over <- function(k, fields) {
    if (!is.null(fields$slot) && !is.null(k@slot) &&
        !identical(fields$slot, k@slot)) {
        for (f in c("name", "reduction", "reduction_method", "nn_type")) {
            slot(k, f) <- NULL
        }
    }
    for (f in names(fields)) slot(k, f) <- fields[[f]]
    k
}

# The key a verb reads: the caller's key, or the verb's default under a key
# that names no slot, so its fields refine the default rather than search
# every slot.
.key_or_default <- function(key, default) {
    if (is.null(key)) return(default)
    key <- gkey(key)
    if (!is.null(key@slot)) return(key)
    .key_over(default, .gkey_keys(key))
}

# The keys a gkey carries, with `slot`.
.gkey_keys <- function(k) {
    out <- lapply(c("slot", .MANIFEST_KEY_FIELDS), function(f) slot(k, f))
    names(out) <- c("slot", .MANIFEST_KEY_FIELDS)
    out[!vapply(out, is.null, logical(1L))]
}

# Percent-encode every byte but letters, digits and `_.~-`, as GiottoLens'
# item keys do.
.gkey_enc <- function(s) {
    b <- as.integer(charToRaw(enc2utf8(as.character(s %||% ""))))
    keep <- (b >= 48L & b <= 57L) | (b >= 65L & b <= 90L) |
        (b >= 97L & b <= 122L) | b %in% c(45L, 46L, 95L, 126L)
    paste(ifelse(keep, vapply(b, intToUtf8, ""), sprintf("%%%02X", b)),
        collapse = "")
}

.gkey_dec <- function(s) {
    out <- utils::URLdecode(s)
    Encoding(out) <- "UTF-8"
    out
}

# The part of the string form after name: a reduction's method or a
# network's type.
.gkey_method_key <- function(slot) {
    switch(slot %||% "", dimension_reduction = "reduction_method",
        nn_network = "nn_type", NULL)
}

.gkey_parse <- function(s) {
    p <- strsplit(substring(s, 2L), "/", fixed = TRUE)[[1L]]
    # strsplit() drops a trailing empty part
    p <- c(p, rep("", max(0L, 4L - length(p))))
    if (length(p) != 4L) {
        stop(sprintf(paste0("[gkey] '%s' is not a key's string form, ",
            "@slot/feat_type/name/method"), s), call. = FALSE)
    }
    p <- vapply(p, .gkey_dec, character(1L), USE.NAMES = FALSE)
    part <- function(i) if (nzchar(p[[i]])) p[[i]]
    args <- list(slot = part(1L), feat_type = part(2L), name = part(3L))
    mk <- .gkey_method_key(part(1L))
    if (!is.null(part(4L))) {
        if (is.null(mk)) {
            stop(sprintf("[gkey] slot '%s' has no method part ('%s')",
                p[[1L]], s), call. = FALSE)
        }
        args[[mk]] <- part(4L)
    }
    do.call(gkey, args[!vapply(args, is.null, logical(1L))])
}

#' @rdname gkey
#' @param x a `gkey`
#' @export
setMethod("as.character", signature("gkey"), function(x, ...) {
    mk <- .gkey_method_key(x@slot)
    method <- if (is.null(mk)) NULL else slot(x, mk)
    paste0("@", paste(vapply(list(x@slot, x@feat_type, x@name, method),
        .gkey_enc, character(1L)), collapse = "/"))
})

#' @rdname gkey
#' @export
setMethod("as.list", signature("gkey"), function(x, ...) .gkey_keys(x))

# An svkey's content as a list, for JSON: its key fields and feats. `get`
# is a convenience, not content.
#' @rdname gkey
#' @export
setMethod("as.list", signature("svkey"), function(x, ...) {
    c(.gkey_keys(x), list(feats = x@feats))
})
