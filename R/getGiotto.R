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
#' [objManifest()]'s records; `spat_unit` and `feat_type` not given are
#' filled from the object's defaults where a record carries them. One match
#' is fetched through that slot's typed getter (such as [getExpression()]),
#' so it comes back exactly as that getter returns it. No match is an error
#' listing what exists, and more than one is an error naming the key that
#' tells them apart: `raw` is both an expression matrix and a set of spatial
#' locations, so `getGiotto(g, name = "raw")` asks for `slot =`.
#'
#' On a `giottoMulti`, one item across its samples is one match, read as the
#' multi's getter returns it.
#' @param gobject `giotto` or `giottoMulti` object
#' @param slot character. The slot, such as `"expression"`
#' @param spat_unit,feat_type,name character. Keys of the subobject. On a
#'   `giottoMulti`, `name` takes the `"sample::name"` shorthand for
#'   `samples =` (see [getExpression()])
#' @param ... the remaining keys, named as the typed getters name them:
#'   `reduction`, `reduction_method`, `nn_type`
#' @param key a [gkey()], or its string form. Separate keys fill what it
#'   leaves out where its slot is keyed by them, so a verb can pass its
#'   `spat_unit` / `feat_type` beside a caller's key; one that contradicts it
#'   is an error
#' @param view,space,samples settings of the read, passed to the typed
#'   getter where it takes them
#' @returns the subobject, as its typed getter returns it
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
    extra <- setdiff(names(dots), c("reduction", "reduction_method",
        "nn_type"))
    if (length(extra) > 0L || (length(dots) > 0L && is.null(names(dots)))) {
        stop(sprintf(paste0("[%s] unknown argument(s): %s. `...` takes the ",
            "keys reduction, reduction_method and nn_type."), site,
            paste(extra, collapse = ", ")), call. = FALSE)
    }
    given <- c(list(slot = slot, spat_unit = spat_unit, feat_type = feat_type,
        name = name), dots)
    given <- given[!vapply(given, is.null, logical(1L))]
    if (!is.null(key)) given <- .gkey_merge(gkey(key), given, site)

    # `sample::name` narrows the read; it never selects a different record
    if (inherits(gobject, "giottoMulti") && !is.null(given$name)) {
        p <- .gm_parse_name_samples(gobject, given$name, samples, site)
        given$name <- p$name
        samples <- p$samples
    }

    slots <- given$slot %||% names(.GETGIOTTO_FETCH)
    if (!all(slots %in% names(.GETGIOTTO_FETCH))) {
        stop(sprintf("[%s] unknown slot '%s'. Slots: %s", site, given$slot,
            paste(names(.GETGIOTTO_FETCH), collapse = ", ")), call. = FALSE)
    }
    recs <- .manifest_records(gobject, slots = slots, detail = "keys",
        wenv = .manifest_wenv(), tags = FALSE)
    recs <- recs[vapply(recs, function(r) r$slot %in% slots, logical(1L))]
    hits <- .getgiotto_match(gobject, recs, given)

    if (length(hits) == 0L) .getgiotto_none(recs, given, site)
    if (length(hits) > 1L) .getgiotto_many(hits, given, site)

    rec <- hits[[1L]]
    settings <- list(view = view, space = space, samples = samples)
    settings <- settings[!vapply(settings, is.null, logical(1L))]
    do.call(.GETGIOTTO_FETCH[[rec$slot]], c(list(gobject, rec$keys),
        settings))
}

# The records matching every key given. `spat_unit` / `feat_type` not given
# are the object's defaults, applied only to records that carry them. A
# multi's per-sample records of one item are one match.
.getgiotto_match <- function(gobject, recs, given) {
    defaults <- list(
        spat_unit = .getgiotto_default(gobject, "spat_unit"),
        feat_type = .getgiotto_default(gobject, "feat_type"))
    keep <- vapply(recs, function(r) {
        for (k in setdiff(names(given), "slot")) {
            if (!identical(r$keys[[k]], as.character(given[[k]]))) {
                return(FALSE)
            }
        }
        for (k in setdiff(names(defaults), names(given))) {
            d <- defaults[[k]]
            if (!is.null(d) && !is.null(r$keys[[k]]) &&
                !identical(r$keys[[k]], d)) {
                return(FALSE)
            }
        }
        TRUE
    }, logical(1L))
    hits <- recs[keep]
    ids <- vapply(hits, function(r) {
        paste(c(r$slot, unlist(r$keys)), collapse = "\r")
    }, character(1L))
    hits[!duplicated(ids)]
}

.getgiotto_default <- function(gobject, axis) {
    out <- tryCatch(suppressWarnings(if (inherits(gobject, "giottoMulti")) {
        .gm_default_handle(gobject, axis)
    } else if (axis == "spat_unit") {
        set_default_spat_unit(gobject)
    } else {
        set_default_feat_type(gobject,
            spat_unit = set_default_spat_unit(gobject))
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
#' A subobject's identity as a value: its `slot` and the keys of its
#' [objManifest()] record. [getGiotto()] reads one with `key =`. A key is
#' identity only, so it carries no `view`, `space` or `samples`: one
#' subobject has one key, read under any setting. A consumer that must
#' remember how something was read keeps the key and the settings side by
#' side.
#'
#' The string form is `@slot/feat_type/name/method`, each part
#' percent-encoded, where `method` is the reduction method of a dimension
#' reduction or the type of a nearest-neighbour network. A value key appends
#' the item, such as a gene: `@expression/rna/normalized//Gfap`. The string
#' form leaves `spat_unit` (and a reduction's `cells` / `feats`) to the
#' object's defaults.
#' @param slot character. The slot, such as `"expression"`, or a key's
#'   string form
#' @param spat_unit,feat_type,name character. Keys of the subobject
#' @param ... the remaining keys: `reduction`, `reduction_method`, `nn_type`
#' @returns a `gkey`
#' @seealso [getGiotto()]
#' @examples
#' k <- gkey(slot = "expression", feat_type = "rna", name = "normalized")
#' k
#' as.character(k)
#' gkey("@dimension_reduction/rna/pca/pca")
#' @export
gkey <- function(slot, spat_unit = NULL, feat_type = NULL, name = NULL,
    ...) {
    if (inherits(slot, "gkey")) return(slot)
    checkmate::assert_string(slot)
    dots <- list(...)
    reading <- intersect(names(dots), c("view", "space", "samples"))
    if (length(reading) > 0L) {
        stop(sprintf(paste0("[gkey] a key is identity only and takes no `%s`; ",
            "pass it to the read instead (getGiotto(..., %s = ))."),
            reading[[1L]], reading[[1L]]), call. = FALSE)
    }
    extra <- setdiff(names(dots), c("reduction", "reduction_method",
        "nn_type"))
    if (length(extra) > 0L) {
        stop("[gkey] unknown key(s): ", paste(extra, collapse = ", "),
            call. = FALSE)
    }
    if (startsWith(slot, "@")) {
        if (!is.null(spat_unit) || !is.null(feat_type) || !is.null(name) ||
            length(dots) > 0L) {
            stop("[gkey] pass a key's string form alone", call. = FALSE)
        }
        return(.gkey_parse(slot))
    }
    if (!slot %in% names(.GETGIOTTO_FETCH)) {
        stop(sprintf("[gkey] unknown slot '%s'. Slots: %s", slot,
            paste(names(.GETGIOTTO_FETCH), collapse = ", ")), call. = FALSE)
    }
    keys <- c(list(spat_unit = spat_unit, feat_type = feat_type,
        name = name), dots)
    for (k in names(keys)) {
        if (!is.null(keys[[k]])) checkmate::assert_string(keys[[k]],
            .var.name = k)
    }
    if (!is.null(name) && grepl(.gm_id_sep, name, fixed = TRUE)) {
        stop(sprintf(paste0("[gkey] a key's name cannot contain '%s': ",
            "\"<sample>::<name>\" narrows a read, so pass samples = to the ",
            "read instead."), .gm_id_sep), call. = FALSE)
    }
    do.call(methods::new, c(list(Class = "gkey", slot = slot),
        keys[!vapply(keys, is.null, logical(1L))]))
}

# A key with the `spat_unit` / `feat_type` it leaves out filled in, where its
# slot is keyed by them: what a verb's own arguments add to a key.
.gkey_fill <- function(k, spat_unit = NULL, feat_type = NULL) {
    k <- gkey(k)
    nest <- .MANIFEST_NESTING[[k@slot]]
    if (is.null(k@spat_unit) && !is.null(spat_unit) &&
        "spat_unit" %in% nest) {
        k@spat_unit <- spat_unit
    }
    if (is.null(k@feat_type) && !is.null(feat_type) &&
        "feat_type" %in% nest) {
        k@feat_type <- feat_type
    }
    k
}

# A verb's input key from `key` or the deprecated selector that names the
# same input (adr/0013): the key when given, else the one the selector
# builds, else the method's default. Passing both is an error; the selector
# warns once as deprecated.
.deprecated_key <- function(fun, key, old_name, old_value, build, default,
    arg = "key") {
    if (!is.null(old_value)) {
        if (!is.null(key)) {
            stop(sprintf("[%s] pass `%s` or the deprecated `%s`, not both",
                fun, arg, old_name), call. = FALSE)
        }
        deprecate_soft("0.8.7", sprintf("%s(%s = )", fun, old_name),
            sprintf("%s(%s = )", fun, arg))
        return(build(old_value))
    }
    if (is.null(key)) default else gkey(key)
}

# A key's fields, with the separate keys filling what it leaves out where its
# slot is keyed by them. A separate key that says otherwise is an error, so
# a key is never silently overridden.
.gkey_merge <- function(k, given, site) {
    out <- .gkey_keys(k)
    nest <- c("slot", .MANIFEST_NESTING[[k@slot]])
    for (f in names(given)) {
        v <- as.character(given[[f]])
        if (!is.null(out[[f]])) {
            if (!identical(out[[f]], v)) {
                stop(sprintf(paste0("[%s] `%s = \"%s\"` contradicts the key ",
                    "(%s = \"%s\")"), site, f, v, f, out[[f]]), call. = FALSE)
            }
        } else if (f %in% nest) {
            out[[f]] <- v
        }
    }
    out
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
    switch(slot, dimension_reduction = "reduction_method",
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
    args <- list(slot = p[[1L]], feat_type = part(2L), name = part(3L))
    mk <- .gkey_method_key(p[[1L]])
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
