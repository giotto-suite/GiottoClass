#' @include generics.R
NULL

#### giotto object manifest ####

# The manifest is a machine-readable inventory of what a giotto object
# contains: one record per subobject, grouped by slot, keyed by the accessor
# arguments that retrieve it, with cheap per-record statistics and optional
# content fingerprints. It is DERIVED, never stored, so it cannot go stale.
#
# DESIGN RULE (do not relax): every accessor call is individually guarded. An
# accessor that errors degrades one field to NULL and records its path in
# `warnings`; it never errors the manifest. A state report that crashes is
# worse than no state report.

.MANIFEST_SCHEMA_VERSION <- "0.2.0"

# Record fields that identify an item within its slot, in identity order.
# These are the accessor arguments, so a record's `keys` map straight to a
# getter call. A record carries only the ones that apply to it.
.MANIFEST_KEY_FIELDS <- c(
    "reduction", "spat_unit", "feat_type", "reduction_method", "nn_type",
    "name"
)

# Where each slot's subobjects sit: the keys of its nesting, in order. A
# record is keyed by its position here, which is what a getter fetches by,
# not by the subobject's own tags (adr/0011). A polygon set sits under its
# name and a point set under its feat_type, which is all their getters take.
# `spatial_grid` is walked only when asked for by `slots =`.
.MANIFEST_NESTING <- list(
    expression = c("spat_unit", "feat_type", "name"),
    spatial_locs = c("spat_unit", "name"),
    spatial_info = "name",
    feat_info = "feat_type",
    cell_metadata = c("spat_unit", "feat_type"),
    feat_metadata = c("spat_unit", "feat_type"),
    dimension_reduction = c("reduction", "spat_unit", "feat_type",
        "reduction_method", "name"),
    nn_network = c("spat_unit", "feat_type", "nn_type", "name"),
    spatial_network = c("spat_unit", "name"),
    spatial_enrichment = c("spat_unit", "feat_type", "name"),
    spatial_grid = c("spat_unit", "feat_type", "name"),
    images = "name"
)

# Everything objManifest() can report, in the order `slots =` names them:
# the subobject slots, the recipes, and the ID sets.
.MANIFEST_ALL_SLOTS <- c(names(.MANIFEST_NESTING), "view", "spaces",
    "cell_ID", "feat_ID")

.MANIFEST_DETAIL <- c("full", "contents", "keys")

## guarded field collection ####

# Collector shared by every leaf describer of a single manifest build.
# `wenv` accumulates dotted paths of fields that could not be read.
.manifest_wenv <- function() {
    e <- new.env(parent = emptyenv())
    e$warnings <- character()
    e
}

# Evaluate `f()`, degrading to NULL and recording `path` when it ERRORS.
# A field that reads cleanly and is simply absent (an empty slot, a subobject
# with no provenance) returns NULL without being reported: `warnings` means
# "could not be read", not "is empty".
.mfield <- function(wenv, path, f) {
    ok <- TRUE
    v <- tryCatch(f(), error = function(e) {
        ok <<- FALSE
        NULL
    })
    if (!ok) .mwarn(wenv, path)
    v
}

.mwarn <- function(wenv, path) {
    if (!is.null(wenv)) wenv$warnings <- c(wenv$warnings, path)
    invisible(NULL)
}

## uid ####

# Object uid, minted at creation so it survives renames and copies. Uses
# tempfile() for entropy rather than the RNG, so a user's seed is untouched
# and results stay reproducible.
.make_gobject_uid <- function() {
    rand <- sub("^gid", "", basename(tempfile("gid")))
    sprintf(
        "g-%s-%s",
        format(as.POSIXlt(Sys.time(), tz = "UTC"), "%Y%m%d%H%M%S"), rand
    )
}

# Objects serialized before the `versions` slot existed are repaired by
# updateGiottoObject(), which runs during initialize(). Until then the slot is
# genuinely absent, so both accessors treat that as "no uid" rather than
# erroring - a legacy object must still be loadable.
.gobject_uid <- function(gobject) {
    if (!methods::.hasSlot(gobject, "versions")) return(NULL)
    v <- slot(gobject, "versions")
    if (!is.list(v)) return(NULL)
    v$uid
}

`.gobject_uid<-` <- function(gobject, value) {
    if (!methods::.hasSlot(gobject, "versions")) return(gobject)
    v <- slot(gobject, "versions")
    if (!is.list(v)) v <- list()
    v$uid <- value
    slot(gobject, "versions") <- v
    gobject
}

#' @title Giotto object uid
#' @name objUID
#' @description
#' The identifier a `giotto` or [giottoMulti-class] object is given when it
#' is created. It stays with the object as it is changed, copied, subset,
#' sliced, saved and loaded, so it says which object this is, not what it
#' holds: two states of one object share it. Compare [objManifest()] contents
#' to tell states apart.
#'
#' A new object, such as one built by a reader or by [joinGiottoObjects()],
#' gets a new uid. So does one assembled from another's parts, for example
#' with `setGiotto(giotto(), as.list(g))`. A `giottoMulti` has its own uid;
#' each of its samples keeps its own.
#' @param x giotto or giottoMulti object
#' @returns `character(1)`, or `NULL` for an object that has none
#' @examples
#' g <- giotto()
#' objUID(g)
#' g2 <- g
#' identical(objUID(g), objUID(g2))
#' @export
objUID <- function(x) {
    checkmate::assert_multi_class(x, c("giotto", "giottoMulti"))
    .gobject_uid(x)
}

# mint on first sight; a uid already present is never replaced
.gobject_uid_init <- function(gobject) {
    if (is.null(.gobject_uid(gobject))) {
        .gobject_uid(gobject) <- .make_gobject_uid()
    }
    gobject
}

## snapshot pointer ####

# Tags of the snapshots an object last passed, `@versions$snapshot`: NULL
# until a backend's load or save sets one (GiottoDisk sets one tag; a save
# records the previous value as its parents). An object combined from others
# starts with all of theirs, so its first save shows the merge.
.gobject_snapshot <- function(gobject) {
    if (!methods::.hasSlot(gobject, "versions")) return(NULL)
    v <- slot(gobject, "versions")
    if (is.list(v)) v$snapshot
}

.gobject_snapshot_from <- function(gobject, objects) {
    tags <- unique(unlist(lapply(objects, .gobject_snapshot)))
    if (!length(tags)) return(gobject)
    v <- slot(gobject, "versions")
    if (!is.list(v)) v <- list()
    v$snapshot <- tags
    slot(gobject, "versions") <- v
    gobject
}

#' @name objManifest
#' @title Giotto object manifest
#' @description
#' Machine-readable inventory of a `giotto` object's contents: identity,
#' a summary block, and one record per subobject grouped by slot. Each record
#' carries the keys that retrieve it under `keys` (`spat_unit`, `feat_type`,
#' `name`, and `reduction` / `reduction_method` / `nn_type` where they apply),
#' named as the accessor arguments. Derived on demand, so it is always current.
#'
#' A record is keyed by where its subobject sits in the slot, which is what a
#' getter fetches it by. A record whose subobject's own tags disagree with
#' that position carries `tags_disagree`, and is listed in `warnings`. The
#' `data.table` output is a lookup by position and does not check.
#'
#' Companion to [objHistory()], which records *why* an object looks the way it
#' does. The manifest records *what it is*. Object state is never reconstructed
#' by replaying history.
#'
#' Every accessor used is individually guarded: a field that cannot be read
#' becomes `NULL` and its path is listed in the `warnings` element, rather than
#' erroring the manifest.
#'
#' @section Levels of detail:
#' `detail` sets how much is read per record, and the manifest records it.
#' * `"keys"`: the keys and class only. It reads tags, never payloads, so its
#'   cost follows the number of subobjects, not their size.
#' * `"contents"`: also what each subobject holds, from what is cached: cell
#'   and feature IDs, column names and dimensions. A field that would need a
#'   store query is listed in `unread` instead of being read.
#' * `"full"` (default): the record's description and a content fingerprint
#'   from [fingerprint_data()]. That is what detects a step that overwrites a
#'   matrix or a column in place, which leaves every name unchanged.
#'   In-memory content is hashed in full; disk-backed payloads are identified
#'   from their handle; images from their pixels at display resolution.
#'   Geometry is stride-sampled, with coordinates compared to 12 significant
#'   digits so a shapefile round trip does not read as a change. Sizes and
#'   extents are not reported: on a disk-backed object they cost a scan.
#'
#' [manifestDiff()] compares fingerprints only between two `"full"`
#' manifests.
#'
#' @section giottoMulti:
#' A `giottoMulti`'s records describe what its getters return, and carry a
#' `source`:
#' * `"stored"`: content in the multi's own joint slots.
#' * `"assemblable"`: expression and metadata the getters assemble from the
#'   samples through [gmultiMapping()], keyed by the mapping's handles, with
#'   their `contributors` and, for expression and feature metadata, `join`. A
#'   contributor whose sample cannot produce the item is listed in
#'   `unsatisfiable`, since the read errors on it. An item no sample holds has
#'   no record. A stored record shadows an assemblable one with the same keys.
#' * `"sample"`: spatial content that belongs to one `sample`, one record per
#'   sample, under the mapping's handles. Spatial locations list the
#'   `combinedSpace`s they fold under in `combined_in`.
#'
#' A sample's own content in a joint-type slot, such as its own PCA, is not a
#' record of the multi. The frozen subset is applied to `"contents"`; views
#' are not, since a view is a setting of a read.
#'
#' @section Reading back:
#' A manifest can also be read back without loading the object: pass the
#' folder written by [saveGiotto()], or the path to its `manifest.json`. The
#' result is the manifest as it was at save time, in the same form
#' `objManifest()` returns for a live object, so it can go to
#' [manifestDiff()].
#'
#' The JSON form follows the schema shipped in
#' `inst/schema/giotto-manifest-<version>.json`. Records are sorted by their
#' keys so two manifests of the same state serialize identically, and `NA`,
#' `NaN` and `Inf` are encoded as the strings `"NA"`, `"NaN"`, `"Inf"` and
#' `"-Inf"`.
#' @param x giotto object, a manifest from `objManifest()`, or the path to a
#' [saveGiotto()] folder or its `manifest.json`. A disk-backed project directory is read through its
#' source: pass `name` to pick a snapshot (the most recent by default).
#' @param slots character. Slots to report, such as `"expression"` or
#' `"view"`. `NULL` (default) reports all of them; `"spatial_grid"` is
#' reported only when named.
#' @param spat_unit,feat_type,name character. Report only the records with
#' these keys. A record that has no such key is left out
#' @param ... further keys to filter by, as for `spat_unit`: `reduction`,
#' `reduction_method`, `nn_type`
#' @param detail character. `"full"` (default), `"contents"` or `"keys"`; see
#' *Levels of detail*. With `output = "data.table"`, defaults to `"keys"`.
#' @param levels logical. Whether to count the distinct values of each
#' metadata column (`n_levels`), which shows a clustering result with its number
#' of groups. Off by default: it is a full pass over every column, and the
#' per-column fingerprints already detect the change. The id column is never
#' counted. Not used when reading from a path.
#' @param output character. `"gmanifest"` (default) returns the manifest as an
#' R list; `"json"` returns it as a JSON string; `"data.table"` returns one row
#' per record: `slot`, the key columns and `class`, plus `source` and `sample`
#' on a `giottoMulti`.
#' @param file character. Optional path to write the manifest to as JSON.
#' When given, the path is returned invisibly and `output` is ignored.
#' @param pretty logical. Whether to indent JSON output
#' @returns list of class `gmanifest`, a JSON string, a `data.table`, or the
#' `file` path invisibly
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' m <- objManifest(g)
#' names(m$slots)
#'
#' objManifest(g, output = "data.table")
#' objManifest(g, slots = "expression", detail = "contents")
#' objManifest(g, slots = "dimension_reduction", reduction_method = "umap",
#'     output = "data.table")$name
#'
#' cat(substr(objManifest(g, output = "json"), 1, 200))
#' @export
setMethod("objManifest", signature("gAny"), function(
        x, slots = NULL, spat_unit = NULL, feat_type = NULL, name = NULL,
        ..., detail = c("full", "contents", "keys"),
        levels = FALSE, output = c("gmanifest", "json", "data.table"),
        file = NULL, pretty = TRUE) {
    checkmate::assert_flag(levels)
    output <- match.arg(output)
    # a table of keys is what the table output is for, so it reads nothing
    # else unless asked
    detail <- if (missing(detail) && output == "data.table") {
        "keys"
    } else {
        match.arg(detail)
    }
    slots <- .manifest_slots_arg(slots)
    filters <- .manifest_filters_arg(c(list(spat_unit = spat_unit,
        feat_type = feat_type, name = name), list(...)))
    if (output == "data.table" && is.null(file)) {
        # a lookup by position, which is what a getter fetches by; whether
        # the tags agree is the full manifest's to report, and the table has
        # nowhere to show it
        return(.manifest_table(.manifest_keep(.manifest_records(x,
            slots = slots, detail = detail, wenv = .manifest_wenv(),
            levels = levels, tags = FALSE, filters = filters), filters)))
    }
    .manifest_output(.manifest_build(x, slots = slots, detail = detail,
        levels = levels, filters = filters), output = output, file = file,
        pretty = pretty)
})

# Key filters a call gives, checked once: only record keys, NULLs dropped.
.manifest_filters_arg <- function(filters) {
    bad <- setdiff(names(filters), .MANIFEST_KEY_FIELDS)
    if (length(bad) > 0L || (length(filters) > 0L && is.null(names(filters)))) {
        stop(sprintf(paste0("[objManifest] unknown argument(s): %s. Records ",
            "are filtered by their keys: %s"), paste(bad, collapse = ", "),
            paste(.MANIFEST_KEY_FIELDS, collapse = ", ")), call. = FALSE)
    }
    filters[!vapply(filters, is.null, logical(1L))]
}

# The records whose keys match every filter. A record without a filtered
# key is left out.
.manifest_keep <- function(recs, filters) {
    if (length(filters) == 0L) return(recs)
    Filter(function(r) {
        all(vapply(names(filters), function(k) {
            isTRUE(r$keys[[k]] %in% filters[[k]])
        }, logical(1L)))
    }, recs)
}

# The slots a call asks for, checked once.
.manifest_slots_arg <- function(slots) {
    if (is.null(slots)) return(setdiff(.MANIFEST_ALL_SLOTS, "spatial_grid"))
    checkmate::assert_character(slots, any.missing = FALSE, min.len = 1L)
    bad <- setdiff(slots, .MANIFEST_ALL_SLOTS)
    if (length(bad) > 0L) {
        stop(sprintf("[objManifest] unknown slot(s): %s. Slots: %s",
            paste(sprintf("'%s'", bad), collapse = ", "),
            paste(.MANIFEST_ALL_SLOTS, collapse = ", ")), call. = FALSE)
    }
    unique(slots)
}

setOldClass(c("gmanifest", "list"))

# A manifest already in hand, written or re-encoded without its object.
#' @rdname objManifest
#' @export
setMethod("objManifest", signature("gmanifest"), function(
        x, output = c("gmanifest", "json"), file = NULL, pretty = TRUE, ...) {
    output <- match.arg(output)
    .manifest_output(x, output = output, file = file, pretty = pretty)
})

#' @rdname objManifest
#' @export
setMethod("objManifest", signature("character"), function(
        x, output = c("gmanifest", "json"), file = NULL, pretty = TRUE, ...) {
    output <- match.arg(output)
    # a project directory is read through its source, which finds the snapshot
    src <- .resolve_source(x)
    if (!isFALSE(src)) {
        return(objManifest(src, output = output, file = file,
            pretty = pretty, ...))
    }
    .manifest_output(.manifest_read(x), output = output, file = file,
        pretty = pretty)
})

# The gsource a path is the project directory of, or FALSE (as
# GiottoDisk::resolveSource(), which owns the detection). FALSE without
# GiottoDisk, since only it writes project directories.
.resolve_source <- function(path) {
    if (!requireNamespace("GiottoDisk", quietly = TRUE)) return(FALSE)
    GiottoDisk::resolveSource(path)
}

# Builds the manifest. A container states its reading rules once, in its
# `.manifest_records()` method; a container with none fails at dispatch
# rather than reading slots it does not have.
setGeneric(".manifest_build",
    function(x, ...) standardGeneric(".manifest_build"))

# Every record the manifest reports, as a flat list, each carrying its
# `slot`. The walk behind objManifest() at every level, and behind the
# list_*() functions (adr/0011).
setGeneric(".manifest_records",
    function(x, ...) standardGeneric(".manifest_records"))

setMethod(".manifest_build", signature("gAny"), function(
        x, slots = .manifest_slots_arg(NULL), detail = "full", levels = FALSE,
        filters = list(), ...) {
    wenv <- .manifest_wenv()
    recs <- .manifest_keep(.manifest_records(x, slots = slots,
        detail = detail, wenv = wenv, levels = levels, filters = filters),
        filters)

    out <- list(
        schema_version = .MANIFEST_SCHEMA_VERSION,
        generated_by = paste0(
            "GiottoClass ", as.character(utils::packageVersion("GiottoClass"))
        ),
        generated_at = format(
            as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ"
        ),
        # a "full" manifest leaves this out, so it reads as it always has
        detail = if (detail != "full") detail,
        object = .manifest_object_info(x, wenv),
        summary = .manifest_summary(x, wenv),
        slots = .manifest_group(recs),
        warnings = unique(wenv$warnings)
    )
    out <- out[!vapply(out, is.null, logical(1L))]
    class(out) <- c("gmanifest", "list")
    out
})

## identity and summary ####

.manifest_object_info <- function(x, wenv) {
    versions <- .mfield(wenv, "object.versions", function() {
        v <- slot(x, "versions")
        # package_version objects do not survive JSON encoding
        lapply(v, function(i) if (is.null(i)) NULL else as.character(i))
    })
    # class of the backing source, NULL when in memory. Only the class: a
    # source's path is machine-specific and would read as a change on move
    source <- if (!methods::.hasSlot(x, "source")) {
        NULL
    } else {
        .mfield(wenv, "object.source", function() {
            s <- slot(x, "source")
            if (is.null(s)) NULL else class(s)[[1]]
        })
    }
    list(
        uid = .mfield(wenv, "object.uid", function() .gobject_uid(x)),
        class = class(x)[[1]],
        source = source,
        versions = versions[order(names(versions %||% list()))]
    )
}

.manifest_summary <- function(x, wenv) {
    if (inherits(x, "giottoMulti")) return(.gm_manifest_summary(x, wenv))
    # spatUnit() / featType() fold over every subobject the object holds, so a
    # unit that carries polygons and locations but no expression matrix - a
    # Xenium `nucleus`, say - is reported. Reading `names(@expression)` instead
    # dropped exactly those units while `n_cells` still counted them, leaving
    # the two halves of this block disagreeing.
    su <- .mfield(wenv, "summary.spat_units", function() spatUnit(x))
    ft <- .mfield(wenv, "summary.feat_types", function() featType(x))

    # a unit with no ids is an empty slot entry, not a unit
    nonempty <- function(ids) {
        n <- vapply(ids, length, integer(1L))
        as.list(n[n > 0L])
    }
    n_cells <- .mfield(wenv, "summary.n_cells", function() {
        nonempty(slot(x, "cell_ID"))
    })
    n_features <- .mfield(wenv, "summary.n_features", function() {
        nonempty(slot(x, "feat_ID"))
    })

    filled <- function(sn) {
        v <- tryCatch(slot(x, sn), error = function(e) NULL)
        length(v) > 0L
    }

    list(
        spat_units = su,
        feat_types = ft,
        n_cells = n_cells,
        n_features = n_features,
        has_images = filled("images"),
        has_spatial_info = filled("spatial_info"),
        has_feat_info = filled("feat_info"),
        has_spatial_network = filled("spatial_network"),
        has_dim_reduction = filled("dimension_reduction"),
        has_nn_network = filled("nn_network"),
        has_spatial_enrichment = filled("spatial_enrichment"),
        is_joined = !is.null(tryCatch(slot(x, "join_info"),
            error = function(e) NULL
        )),
        n_history_steps = length(
            tryCatch(slot(x, "parameters"), error = function(e) list())
        )
    )
}

# A multi's summary, in the handles its getters take: the mapping's spatial
# units and feature types, and the cells and features read through it.
.gm_manifest_summary <- function(x, wenv) {
    su <- names(x@mapping$spat_unit)
    ft <- names(x@mapping$feat_type)
    count <- function(handles, f) {
        n <- vapply(handles, function(h) {
            length(.mfield(wenv, paste("summary", h, sep = "."),
                function() f(h)))
        }, integer(1L))
        as.list(n[n > 0L])
    }
    filled <- function(sn) {
        (methods::.hasSlot(x, sn) && length(slot(x, sn)) > 0L) ||
            any(vapply(x@objects, function(g) length(slot(g, sn)) > 0L,
                logical(1L)))
    }
    list(
        spat_units = su,
        feat_types = ft,
        n_cells = count(su, function(h) spatIDs(x, spat_unit = h)),
        n_features = count(ft, function(h) featIDs(x, feat_type = h)),
        n_samples = length(x@objects),
        has_images = filled("images"),
        has_spatial_info = filled("spatial_info"),
        has_feat_info = filled("feat_info"),
        has_spatial_network = filled("spatial_network"),
        has_dim_reduction = length(x@dimension_reduction) > 0L,
        has_nn_network = length(x@nn_network) > 0L,
        has_spatial_enrichment = length(x@spatial_enrichment) > 0L,
        n_history_steps = length(x@parameters)
    )
}

# cell_ID / feat_ID hold plain character vectors keyed by spat_unit /
# feat_type. Fingerprint the ids rather than listing them: an id vector is
# millions of entries wide and defeats the point of a manifest. Their counts
# are in the summary block; "contents" reports them.
.manifest_ids <- function(x, wenv, slots, detail = "full") {
    key <- c(cell_ID = "spat_unit", feat_ID = "feat_type")
    out <- list()
    for (sn in intersect(names(key), slots)) {
        node <- .mfield(wenv, sn, function() slot(x, sn))
        if (is.null(node) || length(node) == 0L) next
        for (nm in names(node)) {
            rec <- list(slot = sn, keys = stats::setNames(list(nm), key[[sn]]))
            if (detail == "contents") {
                rec[[if (sn == "cell_ID") "cell_ids" else "feat_ids"]] <-
                    node[[nm]]
            } else if (detail == "full") {
                rec$fingerprint <- .manifest_fp(node[[nm]], wenv,
                    paste(sn, nm, sep = "."))
            }
            out <- c(out, list(rec))
        }
    }
    out
}

## the walk ####

# Each subobject in the asked-for slots, where it sits: `slot`, its position
# `keys` and the object, in nesting order. A malformed branch - not a list
# where the nesting continues, or not a subobject at the end - is skipped,
# as a getter could not fetch it either.
#
# `filters` (a named list of key values) prunes the descent to matching
# branches, so asking for one spat_unit's names reads one branch.
.manifest_walk <- function(x, slots, filters = NULL) {
    out <- list()
    for (sn in intersect(slots, names(.MANIFEST_NESTING))) {
        if (!methods::.hasSlot(x, sn)) next
        node <- slot(x, sn)
        if (length(node) == 0L) next
        out <- c(out, .manifest_walk_node(node, sn,
            .MANIFEST_NESTING[[sn]], character(), filters))
    }
    out
}

.manifest_walk_node <- function(node, sn, keys, at, filters = NULL) {
    if (length(at) == length(keys)) {
        if (!isS4(node)) return(list())
        return(list(list(slot = sn,
            keys = stats::setNames(as.list(at), keys), obj = node)))
    }
    if (!is.list(node) || isS4(node) || is.null(names(node))) return(list())
    nms <- names(node)
    want <- filters[[keys[[length(at) + 1L]]]]
    if (!is.null(want)) nms <- nms[nms %in% want]
    unlist(lapply(nms, function(nm) {
        .manifest_walk_node(node[[nm]], sn, keys, c(at, nm), filters)
    }), recursive = FALSE)
}

# The subobject's own value for one key, or NULL where it carries none.
.manifest_tag <- function(obj, key) {
    v <- tryCatch(switch(key,
        spat_unit = spatUnit(obj),
        feat_type = featType(obj),
        name = objName(obj),
        reduction = slot(obj, "reduction"),
        reduction_method = slot(obj, "reduction_method"),
        nn_type = slot(obj, "nn_type")
    ), error = function(e) NULL)
    if (.is_blank(v)) NULL else as.character(v)
}

# How a record whose tags disagree with its position is listed in `warnings`.
.manifest_tag_warning <- function(id, bad) {
    paste0(id, " (tags disagree: ", paste(bad, collapse = ", "), ")")
}

# Keys whose position and tag differ. Only a direct slot assignment under
# mismatched keys makes one; a getter fetches by position regardless.
.manifest_tags_disagree <- function(obj, keys) {
    bad <- vapply(names(keys), function(k) {
        tag <- .manifest_tag(obj, k)
        !is.null(tag) && !identical(tag, keys[[k]])
    }, logical(1L))
    names(keys)[bad]
}

# One walked subobject as a record at the requested level. `extra` fields
# (a multi's `source`, `sample`) follow the class.
.manifest_record <- function(entry, wenv, detail = "full", levels = FALSE,
    extra = NULL, contents = NULL, tags = TRUE) {
    obj <- entry$obj
    rec <- c(list(slot = entry$slot, keys = entry$keys,
        class = class(obj)[[1L]]), extra)
    id <- .manifest_item_id(entry$slot, rec)
    bad <- if (isTRUE(tags)) .manifest_tags_disagree(obj, entry$keys)
    if (length(bad) > 0L) {
        rec$tags_disagree <- bad
        .mwarn(wenv, .manifest_tag_warning(id, bad))
    }
    if (detail == "keys") return(rec)
    if (detail == "contents") {
        return(c(rec, contents %||% .manifest_contents(obj)))
    }
    iw <- .manifest_wenv()
    leaf <- .manifest_leaf(obj, wenv = iw, path = "", levels = levels)
    for (w in iw$warnings) .mwarn(wenv, paste0(id, w))
    c(rec, leaf[setdiff(names(leaf), c(.MANIFEST_KEY_FIELDS, "class"))])
}

setMethod(".manifest_records", signature("giotto"), function(
        x, slots, detail = "full", wenv = .manifest_wenv(), levels = FALSE,
        tags = TRUE, filters = NULL, ...) {
    recs <- lapply(.manifest_walk(x, slots, filters), .manifest_record,
        wenv = wenv, detail = detail, levels = levels, tags = tags)
    c(recs, .manifest_recipes(x, wenv, slots, detail),
        .manifest_ids(x, wenv, slots, detail))
})

## giottoMulti records ####

# A multi's records describe what its getters return (adr/0011): content in
# its joint slots ("stored"), joint expression and metadata its getters
# assemble through @mapping ("assemblable", adr/0010), and spatial content
# that belongs to one sample ("sample"). A sample's own content in a
# joint-type slot - its PCA, its NN network - is not a record: it is not a
# narrowing of the multi's and is not reachable through it (adr/0008). The
# walk never assembles; what can be assembled is decided from @mapping and
# the samples' keys alone.
setMethod(".manifest_records", signature("giottoMulti"), function(
        x, slots, detail = "full", wenv = .manifest_wenv(), levels = FALSE,
        tags = TRUE, ...) {
    joint <- intersect(slots, c("expression", "cell_metadata",
        "feat_metadata", "dimension_reduction", "nn_network",
        "spatial_network", "spatial_enrichment"))
    stored <- lapply(.manifest_walk(x, joint), function(e) {
        .manifest_record(e, wenv, detail, levels, tags = tags,
            extra = list(source = "stored"),
            contents = if (detail == "contents") {
                .manifest_contents(.gm_apply_view(e$obj, x))
            })
    })
    stored_ids <- vapply(stored, function(r) .manifest_item_id(r$slot, r),
        character(1L))
    assembled <- .gm_manifest_assemblable(x, slots, detail, wenv)
    assembled <- assembled[!vapply(assembled, function(r) {
        .manifest_item_id(r$slot, r) %in% stored_ids
    }, logical(1L))]
    c(stored, assembled,
        .gm_manifest_sample(x, slots, detail, wenv, levels, tags),
        .manifest_recipes(x, wenv, slots, detail),
        .gm_manifest_ids(x, slots, detail, wenv))
})

# Every (spat_unit, feat_type) pair of handles some sample contributes to,
# with the contributing samples and each one's child-level names.
.gm_manifest_pairs <- function(x) {
    su_map <- x@mapping$spat_unit
    ft_map <- x@mapping$feat_type
    out <- list()
    for (su in names(su_map)) for (ft in names(ft_map)) {
        s_su <- su_map[[su]][names(x@objects)]
        s_ft <- ft_map[[ft]][names(x@objects)]
        contrib <- names(x@objects)[!is.na(s_su) & !is.na(s_ft)]
        if (length(contrib) == 0L) next
        out <- c(out, list(list(su = su, ft = ft, contributors = contrib,
            child_su = s_su[contrib], child_ft = s_ft[contrib])))
    }
    out
}

# Joint expression and metadata the multi's getters assemble from samples.
.gm_manifest_assemblable <- function(x, slots, detail, wenv) {
    slots <- intersect(slots, c("expression", "cell_metadata",
        "feat_metadata"))
    if (length(slots) == 0L) return(list())
    out <- list()
    for (p in .gm_manifest_pairs(x)) {
        child_of <- function(s) x@objects[[s]]
        has <- function(s, sn, extra = NULL) {
            node <- slot(child_of(s), sn)[[p$child_su[[s]]]][[p$child_ft[[s]]]]
            if (!is.null(extra)) node <- node[[extra]]
            !is.null(node)
        }
        join <- x@mapping$join[[p$ft]] %||% "inner"
        mk <- function(sn, keys, class, contrib, names_of = NULL) {
            bad <- contrib[!vapply(contrib, function(s) {
                has(s, sn, names_of[[s]])
            }, logical(1L))]
            # The mapping's axes cross every spat_unit with every feat_type
            # and values name; an item no sample holds is not content of
            # the multi, only a combination the axes allow.
            if (length(bad) == length(contrib)) return(NULL)
            rec <- list(slot = sn, keys = keys, class = class,
                source = "assemblable", contributors = contrib)
            if (sn != "cell_metadata") rec$join <- join
            if (length(bad) > 0L) rec$unsatisfiable <- bad
            if (detail == "contents") {
                rec <- c(rec, .gm_manifest_assembled_contents(x, p, sn,
                    contrib, join))
            } else if (detail == "full") {
                rec$fingerprint <- .gm_manifest_assembled_fp(x, p, sn,
                    contrib, names_of, join, wenv)
            }
            rec
        }
        if ("expression" %in% slots) {
            for (v in names(x@mapping$values)) {
                vals <- x@mapping$values[[v]][p$contributors]
                contrib <- p$contributors[!is.na(vals)]
                if (length(contrib) == 0L) next
                out <- c(out, list(mk("expression",
                    list(spat_unit = p$su, feat_type = p$ft, name = v),
                    "exprObj", contrib, as.list(vals[contrib]))))
            }
        }
        for (sn in intersect(slots, c("cell_metadata", "feat_metadata"))) {
            out <- c(out, list(mk(sn,
                list(spat_unit = p$su, feat_type = p$ft),
                if (sn == "cell_metadata") "cellMetaObj" else "featMetaObj",
                p$contributors)))
        }
    }
    Filter(Negate(is.null), out)
}

# What an assembled item would hold, from the samples' ID sets and the
# multi's frozen subset: feature IDs joined as the mapping records, cell IDs
# in `sample::id` form.
.gm_manifest_assembled_contents <- function(x, p, sn, contrib, join) {
    feats <- lapply(contrib, function(s) {
        x@objects[[s]]@feat_ID[[p$child_ft[[s]]]]
    })
    feat_ids <- if (join == "outer") {
        unique(unlist(feats, use.names = FALSE))
    } else {
        Reduce(intersect, feats)
    }
    if (!is.null(x@feat_ID[[p$ft]])) {
        feat_ids <- intersect(feat_ids, x@feat_ID[[p$ft]])
    }
    cell_ids <- .gm_with_id_map(x, unlist(lapply(contrib, function(s) {
        remapIDs(x@objects[[s]]@cell_ID[[p$child_su[[s]]]], namespace = s)
    }), use.names = FALSE))
    if (!is.null(x@cell_ID[[p$su]])) {
        cell_ids <- intersect(cell_ids, x@cell_ID[[p$su]])
    }
    switch(sn,
        expression = list(dims = c(length(feat_ids), length(cell_ids)),
            feat_ids = feat_ids, cell_ids = cell_ids),
        cell_metadata = list(cell_ids = cell_ids,
            columns = unique(c(unlist(lapply(contrib, function(s) {
                dt <- x@objects[[s]]@cell_metadata[[p$child_su[[s]]]][[
                    p$child_ft[[s]]]]
                if (inherits(dt, "cellMetaObj")) colnames(dt@metaDT)
            }), use.names = FALSE), "list_ID"))),
        feat_metadata = list(feat_ids = feat_ids,
            columns = unique(c(unlist(lapply(contrib, function(s) {
                dt <- x@objects[[s]]@feat_metadata[[p$child_su[[s]]]][[
                    p$child_ft[[s]]]]
                if (inherits(dt, "featMetaObj")) colnames(dt@metaDT)
            }), use.names = FALSE),
            if (join == "outer") paste0("measured_", contrib))))
    )
}

# An assembled item has no payload to hash. Its fingerprint is that of what
# it is built from: the mapping entry and join, and each contributor's own
# subobject, so a change to either reads as a change to the joint item.
.gm_manifest_assembled_fp <- function(x, p, sn, contrib, names_of, join,
    wenv) {
    parts <- lapply(contrib, function(s) {
        node <- slot(x@objects[[s]], sn)[[p$child_su[[s]]]][[p$child_ft[[s]]]]
        if (!is.null(names_of)) node <- node[[names_of[[s]]]]
        if (is.null(node)) return(NULL)
        iw <- .manifest_wenv()
        .manifest_leaf(node, wenv = iw, path = "")$fingerprint
    })
    if (any(vapply(parts, is.null, logical(1L)))) return(NULL)
    .fp_hash(list(join = join, samples = contrib,
        names = unlist(names_of[contrib]), parts = parts))
}

# Handles under which a sample's child-level name is read through the multi.
.gm_manifest_handles <- function(x, axis, sample, child_name) {
    m <- x@mapping[[axis]]
    names(m)[vapply(m, function(e) {
        identical(unname(e[sample]), child_name)
    }, logical(1L))]
}

# Spatial content that belongs to one sample: each sample's own records for
# those slots, re-keyed by the mapping's handles. Content under a name the
# mapping does not map cannot be read through the multi and has no record.
.gm_manifest_sample <- function(x, slots, detail, wenv, levels,
    tags = TRUE) {
    sample_slots <- intersect(slots, c("spatial_locs", "spatial_info",
        "feat_info", "images", "spatial_network"))
    if (length(sample_slots) == 0L) return(list())
    combined <- Filter(function(sp) inherits(sp, "combinedSpace"), x@spaces)
    out <- list()
    for (s in names(x@objects)) {
        for (e in .manifest_walk(x@objects[[s]], sample_slots)) {
            axis_key <- switch(e$slot, feat_info = "feat_type",
                spatial_info = "name", images = NULL, "spat_unit")
            handles <- if (is.null(axis_key)) {
                list(NULL)
            } else {
                axis <- if (axis_key == "feat_type") "feat_type" else
                    "spat_unit"
                as.list(.gm_manifest_handles(x, axis, s, e$keys[[axis_key]]))
            }
            for (h in handles) {
                ee <- e
                if (!is.null(h)) ee$keys[[axis_key]] <- h
                extra <- list(source = "sample", sample = s)
                if (e$slot == "spatial_locs") {
                    extra$combined_in <- .gm_manifest_combined_in(x, combined,
                        s, ee$keys)
                }
                if (e$slot == "spatial_network") {
                    extra$space <- tryCatch(e$obj@parameters$space,
                        error = function(err) NULL)
                }
                extra <- extra[!vapply(extra, is.null, logical(1L))]
                contents <- if (detail == "contents") {
                    .gm_manifest_sample_contents(x, s, e$obj, ee$keys)
                }
                rec <- .manifest_record(e, wenv, detail, levels,
                    extra = extra, contents = contents, tags = tags)
                rec$keys <- ee$keys
                out <- c(out, list(rec))
            }
        }
    }
    out
}

# The combined spaces a sample's locations fold under: those it is a member
# of whose every member carries locations under the same keys.
.gm_manifest_combined_in <- function(x, combined, sample, keys) {
    hits <- names(Filter(function(sp) {
        members <- names(sp)
        sample %in% members && all(vapply(members, function(m) {
            csu <- unname(x@mapping$spat_unit[[keys$spat_unit]][m])
            !is.na(csu) &&
                !is.null(x@objects[[m]]@spatial_locs[[csu]][[keys$name]])
        }, logical(1L)))
    }, combined))
    if (length(hits) == 0L) NULL else hits
}

# A sample's subobject as the multi returns it: cell IDs in `sample::id`
# form, after the frozen subset of the record's spatial unit.
.gm_manifest_sample_contents <- function(x, sample, obj, keys) {
    out <- .manifest_contents(obj)
    if (!is.null(out$cell_ids)) {
        ids <- .gm_with_id_map(x, remapIDs(out$cell_ids, namespace = sample))
        allowed <- x@cell_ID[[keys$spat_unit %||% keys$name %||% ""]]
        if (!is.null(allowed)) ids <- intersect(ids, allowed)
        out$cell_ids <- ids
    }
    out
}

# The multi's ID sets: one per declared spat_unit / feat_type handle, as
# spatIDs() / featIDs() on the multi return them.
.gm_manifest_ids <- function(x, slots, detail, wenv) {
    out <- list()
    spec <- list(cell_ID = c("spat_unit", "spat_unit"),
        feat_ID = c("feat_type", "feat_type"))
    for (sn in intersect(names(spec), slots)) {
        axis <- spec[[sn]][[1L]]
        for (h in union(names(x@mapping[[axis]]), names(slot(x, sn)))) {
            rec <- list(slot = sn, keys = stats::setNames(list(h), axis),
                source = "assemblable")
            if (detail != "keys") {
                ids <- .mfield(wenv, paste(sn, h, sep = "."), function() {
                    if (sn == "cell_ID") spatIDs(x, spat_unit = h) else
                        featIDs(x, feat_type = h)
                })
                if (detail == "contents") {
                    rec[[if (sn == "cell_ID") "cell_ids" else "feat_ids"]] <-
                        ids
                } else {
                    rec$fingerprint <- .manifest_fp(ids, wenv,
                        paste(sn, h, sep = "."))
                }
            }
            out <- c(out, list(rec))
        }
    }
    out
}

# Identity of a record within the manifest: its slot, then its keys, then
# its sample on a multi. Used to sort records, to prefix the warnings they
# raise, and by manifestDiff() to pair records across manifests.
.manifest_item_id <- function(slot, rec) {
    keys <- vapply(rec$keys, function(k) paste(k, collapse = ","),
        character(1L))
    paste(c(slot, keys, rec$sample), collapse = ".")
}

# Records grouped by slot, without their `slot` field, and sorted by
# identity so output is canonical and diffs are stable.
.manifest_group <- function(recs) {
    out <- list()
    ids <- list()
    for (rec in recs) {
        sn <- rec$slot
        ids[[sn]] <- c(ids[[sn]], .manifest_item_id(sn, rec))
        rec$slot <- NULL
        out[[sn]] <- c(out[[sn]], list(rec))
    }
    for (sn in names(out)) out[[sn]] <- out[[sn]][order(ids[[sn]])]
    out[order(names(out))]
}

# The key columns of the table output, in identity order.
.MANIFEST_TABLE_COLS <- c("slot", .MANIFEST_KEY_FIELDS, "class")

# One row per record, in walk order: the slot, every key column (`NA` where
# a key does not apply) and the class, plus `source` / `sample` when the
# records carry them.
.manifest_table <- function(recs) {
    extra <- intersect(c("source", "sample"),
        unique(unlist(lapply(recs, names), use.names = FALSE)))
    cols <- c(.MANIFEST_TABLE_COLS, extra)
    if (length(recs) == 0L) {
        out <- data.table::as.data.table(stats::setNames(
            rep(list(character()), length(cols)), cols))
        return(out)
    }
    out <- lapply(cols, function(cn) {
        key <- cn %in% .MANIFEST_KEY_FIELDS
        vapply(recs, function(rec) {
            v <- if (key) rec$keys[[cn]] else rec[[cn]]
            if (is.null(v)) NA_character_ else as.character(v[[1L]])
        }, character(1L))
    })
    data.table::setDT(stats::setNames(out, cols))
}

# Views and spaces are recipes, not data: plain-list steps kept by name in
# `@view` / `@spaces`. Their name is the list key rather than a tag on the
# object, so they are read here by key.
.manifest_recipes <- function(x, wenv, slots, detail = "full") {
    out <- list()
    for (sn in intersect(c("view", "spaces"), slots)) {
        if (!methods::.hasSlot(x, sn)) next
        lst <- .mfield(wenv, sn, function() slot(x, sn))
        if (length(lst) == 0L) next
        for (nm in names(lst)) {
            rec <- list(slot = sn, keys = list(name = nm),
                class = class(lst[[nm]])[[1L]])
            if (detail != "keys") {
                iw <- .manifest_wenv()
                leaf <- .manifest_leaf(lst[[nm]], wenv = iw, path = "")
                if (detail == "contents") leaf$fingerprint <- NULL
                rec <- c(rec, leaf[setdiff(names(leaf), "class")])
                id <- .manifest_item_id(sn, rec)
                for (w in iw$warnings) .mwarn(wenv, paste0(id, w))
            }
            out <- c(out, list(rec))
        }
    }
    out
}

## contents ####

# What a subobject holds, from what is cached and never by a store query: a
# field that would need one is named in `unread` instead (adr/0011). One
# method per payload family, like the leaf describers.
setGeneric(".manifest_contents", function(x, ...) {
    standardGeneric(".manifest_contents")
})

# The dimnames of an in-memory matrix; a store's are not read here.
.manifest_matrix_ids <- function(m, rows, cols) {
    if (inherits(m, c("matrix", "Matrix"))) {
        out <- list(dims = dim(m))
        out[[rows]] <- rownames(m)
        out[[cols]] <- colnames(m)
        return(out)
    }
    list(unread = c("dims", rows, cols))
}

.manifest_dt_contents <- function(dt, id_col, ids_as) {
    if (!inherits(dt, "data.frame")) {
        return(list(unread = c("dims", ids_as, "columns")))
    }
    out <- list(dims = dim(dt), columns = colnames(dt))
    if (id_col %in% colnames(dt)) out[[ids_as]] <- as.character(dt[[id_col]])
    out
}

setMethod(".manifest_contents", signature("ANY"), function(x, ...) list())

setMethod(".manifest_contents", signature("exprData"), function(x, ...) {
    .manifest_matrix_ids(x@exprMat, "feat_ids", "cell_ids")
})

setMethod(".manifest_contents", signature("cellMetaObj"), function(x, ...) {
    .manifest_dt_contents(x@metaDT, "cell_ID", "cell_ids")
})

setMethod(".manifest_contents", signature("featMetaObj"), function(x, ...) {
    .manifest_dt_contents(x@metaDT, "feat_ID", "feat_ids")
})

setMethod(".manifest_contents", signature("coordData"), function(x, ...) {
    .manifest_dt_contents(x@coordinates, "cell_ID", "cell_ids")
})

setMethod(".manifest_contents", signature("enrData"), function(x, ...) {
    .manifest_dt_contents(x@enrichDT, "cell_ID", "cell_ids")
})

setMethod(".manifest_contents", signature("dimObj"), function(x, ...) {
    ids <- if (identical(x@reduction, "feats")) "feat_ids" else "cell_ids"
    out <- .manifest_matrix_ids(x@coordinates, ids, "columns")
    out
})

setMethod(".manifest_contents", signature("nnData"), function(x, ...) {
    .manifest_graph_contents(x@network)
})

setMethod(".manifest_contents", signature("spatNetData"), function(x, ...) {
    .manifest_graph_contents(x@network)
})

.manifest_graph_contents <- function(net) {
    if (!inherits(net, "igraph")) return(list(unread = c("dims", "cell_ids")))
    list(dims = c(igraph::vcount(net), igraph::ecount(net)),
        cell_ids = names(igraph::V(net)))
}

setMethod(".manifest_contents", signature("wkbPolygon"), function(x, ...) {
    g <- x@geometry
    if (!data.table::is.data.table(g)) {
        return(list(unread = c("dims", "columns", "cell_ids")))
    }
    list(dims = dim(g), columns = names(g),
        cell_ids = as.character(spatIDs(x)))
})

setMethod(".manifest_contents", signature("terraVectData"), function(x, ...) {
    sv <- x@spatVector
    if (!inherits(sv, "SpatVector")) {
        return(list(unread = c("dims", "columns",
            if (inherits(x, "giottoPolygon")) "cell_ids" else "feat_ids")))
    }
    out <- list(dims = dim(sv), columns = names(sv))
    if (inherits(x, "giottoPolygon")) {
        out$cell_ids <- as.character(spatIDs(x))
    } else if ("feat_ID" %in% names(sv)) {
        out$feat_ids <- unique(as.character(sv$feat_ID))
    }
    out
})

## leaf describers ####

# Internal generic. One method per subobject family; every field guarded.
setGeneric(".manifest_leaf", function(x, wenv, path, ...) {
    standardGeneric(".manifest_leaf")
})

# NULL, or the single NA that the nesting accessors return when a class does
# not carry that piece of information
.is_blank <- function(v) {
    is.null(v) || (length(v) == 1L && is.atomic(v) && is.na(v))
}

# fields shared by all giotto subobjects
.manifest_leaf_base <- function(x, wenv, path) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- list(
        class = class(x)[[1]],
        name = g("name", function() objName(x)),
        spat_unit = g("spat_unit", function() spatUnit(x)),
        feat_type = g("feat_type", function() featType(x)),
        # prov() has no ANY fallback, so asking a class that carries no
        # provenance would error and be reported as unreadable
        provenance = if (!methods::is(x, "provData")) {
            NULL
        } else {
            g("provenance", function() {
                p <- prov(x)
                if (is.null(p)) NULL else as.character(p)
            })
        }
    )
    # a subobject that legitimately has no name / unit / type is not a warning,
    # and the NA the accessors return for it is not worth emitting
    out[!vapply(out, .is_blank, logical(1L))]
}

# Metadata id columns: one distinct value per row, so a level count says
# nothing and is the costliest to take.
.MANIFEST_ID_COLS <- c("cell_ID", "feat_ID")

# describe the columns of a data.table: name, type and fingerprint. Each column
# carries its own fingerprint, so a diff can name the column an edit touched
# instead of only the table. With `levels`, also its distinct count, so an
# added cluster column is visible with its number of groups; that is a full
# pass over every column, so it is opt-in.
.manifest_columns <- function(dt, wenv = NULL, path = "", levels = FALSE) {
    if (!inherits(dt, "data.frame")) return(NULL)
    # entries are keyed by column name; data.table allows a name twice, which
    # would collide, so a repeat is renamed and reported rather than dropped
    cns <- colnames(dt)
    if (anyDuplicated(cns)) {
        .mwarn(wenv, paste(path, "columns (duplicate column names)", sep = "."))
    }
    out <- lapply(seq_along(cns), function(i) {
        cn <- cns[[i]]
        col <- dt[[i]]
        entry <- list(
            dtype = class(col)[[1]],
            n_levels = if (!isTRUE(levels) || cn %in% .MANIFEST_ID_COLS) {
                NULL
            } else {
                tryCatch(
                    as.integer(data.table::uniqueN(col)),
                    error = function(e) NULL
                )
            }
        )
        if (is.factor(col)) entry$levels <- as.integer(nlevels(col))
        entry$fingerprint <- .manifest_fp(col, wenv,
            paste(path, "columns", cn, sep = "."))
        entry[!vapply(entry, is.null, logical(1L))]
    })
    stats::setNames(out, make.unique(cns))
}

setMethod(".manifest_leaf", signature("ANY"), function(x, wenv, path, ...) {
    list(class = class(x)[[1]])
})

setMethod(".manifest_leaf", signature("exprData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    m <- g("exprMat", function() slot(x, "exprMat"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$dtype <- if (is.null(m)) NULL else class(m)[[1]]
    out$fingerprint <- .manifest_fp(m, wenv, path)
    out
})

setMethod(".manifest_leaf", signature("metaData"), function(
        x, wenv, path, levels = FALSE, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    dt <- g("metaDT", function() slot(x, "metaDT"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$columns <- g("columns", function() {
        .manifest_columns(dt, wenv = wenv, path = path, levels = levels)
    })
    out$col_desc <- g("col_desc", function() {
        cd <- slot(x, "col_desc")
        if (length(cd) == 1L && is.na(cd)) NULL else as.list(cd)
    })
    # The table's fingerprint is built from its columns' rather than hashing
    # the table again. A table that is not in memory is identified whole.
    out$fingerprint <- if (inherits(dt, "data.frame")) {
        fps <- lapply(out$columns, `[[`, "fingerprint")
        if (any(vapply(fps, is.null, logical(1L)))) {
            NULL
        } else {
            .fp_hash(unname(fps))
        }
    } else {
        .manifest_fp(dt, wenv, path)
    }
    out
})

setMethod(".manifest_leaf", signature("coordData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    dt <- g("coordinates", function() slot(x, "coordinates"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$columns <- if (is.null(dt)) NULL else colnames(dt)
    out$fingerprint <- .manifest_fp(dt, wenv, path)
    out
})

setMethod(".manifest_leaf", signature("dimObj"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- .manifest_leaf_base(x, wenv, path)
    out$reduction <- g("reduction", function() slot(x, "reduction"))
    out$reduction_method <- g("reduction_method",
        function() slot(x, "reduction_method"))
    # the component names, which is how a reader learns how many there are
    out$columns <- g("columns", function() colnames(slot(x, "coordinates")))
    out$fingerprint <- .manifest_fp(slot(x, "coordinates"), wenv, path)
    out
})

setMethod(".manifest_leaf", signature("nnData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    net <- g("network", function() slot(x, "network"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$nn_type <- g("nn_type", function() slot(x, "nn_type"))
    out$directed <- g("directed", function() {
        if (inherits(net, "igraph")) igraph::is_directed(net) else NULL
    })
    out$fingerprint <- .manifest_fp(net, wenv, path)
    out
})

setMethod(".manifest_leaf", signature("spatNetData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    net <- g("network", function() slot(x, "network"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$method <- g("method", function() slot(x, "method"))
    out$has_unfiltered <- !is.null(
        tryCatch(slot(x, "unfiltered"), error = function(e) NULL)
    )
    out$fingerprint <- .manifest_fp(net, wenv, path)
    out
})

setMethod(".manifest_leaf", signature("enrData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    dt <- g("enrichDT", function() slot(x, "enrichDT"))

    out <- .manifest_leaf_base(x, wenv, path)
    out$method <- g("method", function() slot(x, "method"))
    out$columns <- if (is.null(dt)) NULL else colnames(dt)
    out$fingerprint <- .manifest_fp(dt, wenv, path)
    out
})

setMethod(".manifest_leaf", signature("wkbPolygon"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- .manifest_leaf_base(x, wenv, path)
    out$overlaps_computed <- g("overlaps_computed", function() {
        o <- slot(x, "overlaps")
        if (is.null(o)) NULL else names(o)
    })
    out$fingerprint <- .manifest_fp(slot(x, "geometry"), wenv, path)
    out
})

setMethod(".manifest_leaf", signature("terraVectData"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- .manifest_leaf_base(x, wenv, path)

    out$fingerprint <- .manifest_fp(slot(x, "spatVector"), wenv, path)
    out
})

# giottoBinPoints carries `featData` and `giottoSubobject` but not
# `terraVectData`, so without its own method it matched only the ANY fallback
# and reported nothing but its class: a binpoints object could be added,
# rewritten or dropped and no diff would say so. Its geometry lives in
# `@spatial` and its detections in `@counts`, which is why the generic
# terra describer does not fit it.
setMethod(".manifest_leaf", signature("giottoBinPoints"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- .manifest_leaf_base(x, wenv, path)
    out$compact <- g("compact", function() isTRUE(slot(x, "compact")))
    # detections in @counts, geometry in @spatial, and the bin / feature ids
    out$fingerprint <- .manifest_fp(list(
        counts = slot(x, "counts"), spatial = slot(x, "spatial"),
        bid = slot(x, "bid"), fid = slot(x, "fid")
    ), wenv, path)
    out
})

setMethod(".manifest_leaf", signature("giottoLargeImage"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    r <- g("raster_object", function() slot(x, "raster_object"))

    out <- list(
        class = class(x)[[1]],
        name = g("name", function() objName(x)),
        file_path = g("file_path", function() {
            p <- slot(x, "file_path")
            if (is.null(p) || all(is.na(p))) NULL else as.character(p)
        }),
        on_disk = g("on_disk", function() {
            any(nzchar(terra::sources(r)))
        })
    )
    # an affine image's placement lives in @affine, not in the raster
    payload <- if (inherits(x, "giottoAffineImage")) {
        list(raster = r, affine = slot(x, "affine"))
    } else {
        r
    }
    out$fingerprint <- .manifest_fp(payload, wenv, path)
    out[!vapply(out, is.null, logical(1L))]
})

# a recipe: its kind is the class, its content the step list
.manifest_leaf_recipe <- function(x, wenv, path) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    steps <- g("steps", function() slot(x, "steps"))
    out <- list(
        class = class(x)[[1]],
        n_steps = length(steps),
        step_types = g("step_types", function() {
            unique(vapply(steps, function(s) s$type %||% NA_character_,
                character(1L)))
        })
    )
    out$fingerprint <- .manifest_fp(steps, wenv, path)
    out[!vapply(out, is.null, logical(1L))]
}

setMethod(".manifest_leaf", signature("giottoView"), function(
        x, wenv, path, ...) {
    .manifest_leaf_recipe(x, wenv, path)
})

setMethod(".manifest_leaf", signature("giottoSpace"), function(
        x, wenv, path, ...) {
    .manifest_leaf_recipe(x, wenv, path)
})

setMethod(".manifest_leaf", signature("giottoImage"), function(
        x, wenv, path, ...) {
    g <- function(nm, f) .mfield(wenv, paste(path, nm, sep = "."), f)
    out <- list(
        class = class(x)[[1]],
        name = g("name", function() objName(x)),
        resolution = g("resolution", function() slot(x, "resolution")),
        file_path = g("file_path", function() {
            p <- slot(x, "file_path")
            if (is.null(p) || all(is.na(p))) NULL else as.character(p)
        })
    )
    out[!vapply(out, is.null, logical(1L))]
})

## fingerprints ####

# Geometries sampled per SpatVector, the one in-memory payload that is
# stride-sampled rather than hashed in full.
.MANIFEST_FP_N <- 1000L

# Significant digits a fingerprint compares numbers to.
#
# A fingerprint answers "are these the same values", not "are these the same
# bit patterns". Serialization formats lose the last bits of a double -
# shapefile DBF stores numerics as fixed-width text, so a coordinate attribute
# comes back differing by ~5e-16 relative - and hashing that difference reports
# a reloaded object as modified in exactly the same words as a real edit. Two
# decimal digits of slack removes that without approaching anything
# analytically meaningful: a change of 1e-9 relative still registers.
.MANIFEST_FP_DIGITS <- 12L

.fp_num <- function(x) {
    if (is.double(x)) signif(x, .MANIFEST_FP_DIGITS) else x
}

# Every fingerprint is hashed here, so the algorithm is chosen in one place:
# fingerprints compare only when they come from the same hash.
# A hash of NULL is a constant, so hashing "nothing" would make every
# object whose content could not be read look identical to every other - and
# permanently unchanged. Absent is reported as absent.
.fp_hash <- function(parts) {
    if (is.null(parts)) return(NULL)
    rlang::hash(parts)
}

# Used by the leaf describers, each handing over its payload. Never errors:
# an unrecognised payload (fingerprint_data()'s ANY method errors) or an
# accessor failure degrades to NULL with the path recorded in `warnings`.
# `payload` is a promise, so a slot read that fails is caught here too.
.manifest_fp <- function(payload, wenv, path) {
    .mfield(wenv, paste(path, "fingerprint", sep = "."), function() {
        fingerprint_data(payload)
    })
}

#' @name fingerprint_data
#' @title Fingerprint a subobject payload
#' @description
#' Extension point for [objManifest()]. Returns a short hash identifying the
#' content of a payload - the matrix, table, graph or store a subobject holds -
#' so that a manifest diff can tell when it changed.
#'
#' GiottoClass hashes the in-memory payloads it knows itself. A package that
#' provides another payload representation, such as a disk-backed store,
#' registers a method here. The method must answer from handle state (ids,
#' recorded operations, schema, file metadata) and must never read the data:
#' an identical handle has to mean identical content, and a changed one
#' different content. Never hash the payload object directly. Objects holding
#' external pointers or environments hash by instance, not by content.
#'
#' A method returns a hash or errors; it never returns `NULL` for a payload it
#' was given. The default method errors, and the manifest reports that as an
#' unreadable fingerprint in its `warnings` rather than treating the payload
#' as unchanged. Only an absent payload (`NULL`) has no fingerprint.
#'
#' BPCells and HDF5Array matrices are fingerprinted from their handle: the
#' delayed operations, and the names and sizes of their backing files.
#'
#' A function is fingerprinted by its code. Values a closure captures are not
#' seen, so two closures that differ only in a captured value share a
#' fingerprint.
#' @param x a payload
#' @param ... additional params (none implemented)
#' @returns character scalar, or `NULL` for a `NULL` payload
#' @keywords internal
#' @export
NULL

# A payload nothing recognises is an error, which .manifest_fp() turns into a
# warning: a missing fingerprint must be visible, never read as "unchanged".
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("ANY"), function(x, ...) {
    # BPCells and HDF5Array matrices are matched by class name: they are held
    # as expression without either package being imported here.
    if (inherits(x, c("IterableMatrix", "DelayedArray"))) {
        return(.fp_hash(.fp_file_tree(x)))
    }
    stop("[fingerprint_data] no method for payload class ", class(x)[[1L]],
        call. = FALSE)
})

# Slots holding a backing file or directory: BPCells MatrixDir `dir`, its h5
# matrices' `path`, and HDF5Array seeds' `filepath`.
.FP_PATH_SLOTS <- c("dir", "path", "filepath")

# An on-disk matrix by its handle: the op tree with each backing path replaced
# by the names and sizes of the files under it. The data is never read. Sizes
# rather than paths or mtimes, so a copy into a save folder or project keeps
# the fingerprint. An edit that leaves every file the same size is missed;
# both packages write a new file rather than edit one in place.
.fp_file_tree <- function(x) {
    if (is.null(x) || is.atomic(x)) return(x)
    if (is.function(x)) return(fingerprint_data(x))
    if (isS4(x)) {
        sn <- methods::slotNames(x)
        parts <- lapply(sn, function(s) {
            v <- methods::slot(x, s)
            if (s %in% .FP_PATH_SLOTS && is.character(v)) {
                .fp_file_sizes(v)
            } else {
                .fp_file_tree(v)
            }
        })
        return(c(list(class = class(x)[[1L]]), stats::setNames(parts, sn)))
    }
    if (is.list(x)) return(lapply(x, .fp_file_tree))
    stop("[fingerprint_data] no canonical form for ", class(x)[[1L]],
        call. = FALSE)
}

.fp_file_sizes <- function(paths) {
    lapply(paths, function(p) {
        f <- if (dir.exists(p)) {
            sort(list.files(p, recursive = TRUE, full.names = TRUE))
        } else {
            p
        }
        if (!all(file.exists(f))) {
            stop("[fingerprint_data] backing file not found: ", p,
                call. = FALSE)
        }
        list(files = substring(f, nchar(p) + 2L), size = file.size(f))
    })
}

# an absent payload is not an error
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("NULL"), function(x, ...) NULL)

# Coordinates as a canonical multiset: same vertices in the same order
# regardless of how the geometry happens to be laid out.
#
# Writing a SpatVector to a shapefile and reading it back returns the same
# shapes with their ring winding and start vertex normalised, so a positional
# hash of the coordinates reports every saved-and-reloaded object as modified.
# Ordering the vertices removes that false positive. Vertex multiplicity is
# preserved, so a moved, added or dropped vertex still changes the hash; what
# is given up is sensitivity to a rearrangement that leaves the whole
# coordinate multiset intact, which `n`, the extent and the attributes are
# there to catch.
.fp_canonical_crds <- function(sv) {
    cr <- .fp_num(terra::crds(sv))
    if (nrow(cr) == 0L) return(cr)
    cr[order(cr[, 1L], cr[, 2L]), , drop = FALSE]
}

## serialization ####

# Fields the schema types as arrays. R has no scalar type, and the JSON writer
# uses auto_unbox, so a length-1 vector would otherwise come out as a
# bare value: `"provenance": "cell"` on one object and `["z0", "z1"]` on
# another. These are kept arrays at any length, and read back as vectors even
# when empty. The last three are manifestDiff() detail, which history records
# carry in `diff`.
.MANIFEST_ARRAY_FIELDS <- c(
    "spat_units", "feat_types", "warnings", "provenance", "columns",
    "overlaps_computed", "resolution", "file_path", "step_types",
    "removed", "unfingerprinted", "fields"
)

# Explicit schema rule: NA / NaN / Inf are encoded as strings, not as JSON
# null (jsonlite's default), so a missing value and a not-a-number stay
# distinguishable on the far side of the contract.
.manifest_json_prep <- function(x, field = NULL) {
    if (is.list(x)) {
        nms <- names(x)
        out <- lapply(seq_along(x), function(i) {
            .manifest_json_prep(x[[i]], field = nms[i])
        })
        names(out) <- nms
        return(out)
    }
    x <- .manifest_json_value(x)
    if (!is.null(field) && !is.na(field) && field %in% .MANIFEST_ARRAY_FIELDS &&
        is.atomic(x)) {
        x <- I(x)
    }
    x
}

.manifest_json_value <- function(x) {
    if (is.factor(x)) x <- as.character(x)
    if (is.numeric(x)) {
        bad <- !is.finite(x)
        if (any(bad)) {
            special <- rep("NA", length(x))
            special[is.nan(x)] <- "NaN"
            special[!is.na(x) & is.infinite(x) & x > 0] <- "Inf"
            special[!is.na(x) & is.infinite(x) & x < 0] <- "-Inf"
            if (length(x) == 1L) return(special)
            # the finite values stay numbers, so a reader can tell 1.5 from
            # "1.5": [1.5, "NA", "NaN"]
            out <- as.list(x)
            out[bad] <- as.list(special[bad])
            return(out)
        }
        return(x)
    }
    if (is.character(x) && anyNA(x)) {
        x[is.na(x)] <- "NA"
        return(x)
    }
    x
}

# The one place a manifest becomes output, for every objManifest() method.
.manifest_output <- function(m, output = "gmanifest", file = NULL,
        pretty = TRUE) {
    if (!is.null(file)) {
        writeLines(.manifest_to_json(m, pretty = pretty), con = file)
        return(invisible(file))
    }
    if (identical(output, "json")) return(.manifest_to_json(m, pretty = pretty))
    m
}

# 17 significant digits and a decimal point on every double, so a manifest
# read back has the same numbers, and the same integer / double types, as the
# one written.
.manifest_to_json <- function(m, pretty = TRUE) {
    GiottoUtils::package_check("jsonlite", repository = "CRAN:jsonlite")
    as.character(jsonlite::toJSON(
        .manifest_json_prep(unclass(m)),
        auto_unbox = TRUE, null = "null", na = "null", pretty = pretty,
        digits = I(17L), always_decimal = TRUE
    ))
}

## reading back ####

# A saveGiotto() folder, or a manifest.json directly
.manifest_read <- function(path) {
    GiottoUtils::package_check("jsonlite", repository = "CRAN:jsonlite")
    checkmate::assert_string(path)
    f <- if (dir.exists(path)) file.path(path, "manifest.json") else path
    if (!file.exists(f)) {
        stop("[objManifest] no manifest.json in ", path, ". Objects saved ",
            "before manifests were written have to be saved again.",
            call. = FALSE)
    }
    raw <- jsonlite::fromJSON(f, simplifyVector = FALSE)
    if (!identical(raw$schema_version, .MANIFEST_SCHEMA_VERSION)) {
        stop("[objManifest] ", f, " is manifest schema ",
            raw$schema_version %||% "<none>", "; this GiottoClass reads ",
            .MANIFEST_SCHEMA_VERSION, call. = FALSE)
    }
    out <- .manifest_from_json(raw)
    class(out) <- c("gmanifest", "list")
    out
}

# JSON has one array type, so jsonlite gives back lists where the manifest
# held vectors. An array of scalars becomes a vector again, and the strings
# the writer used for missing values become values. An array mixing numbers
# with "NaN" / "Inf" is numeric; in an all-string array only "NA" is
# converted, so a real string "NA" reads back as missing.
.manifest_from_json <- function(x, field = NULL) {
    if (!is.list(x)) return(.manifest_json_unvalue(list(x)))
    if (!is.null(names(x))) {
        out <- lapply(seq_along(x), function(i) {
            .manifest_from_json(x[[i]], field = names(x)[[i]])
        })
        names(out) <- names(x)
        return(out)
    }
    if (length(x) == 0L) {
        return(if (isTRUE(field %in% .MANIFEST_ARRAY_FIELDS)) {
            character(0)
        } else {
            list()
        })
    }
    scalar <- vapply(x, function(v) {
        !is.list(v) && !is.null(v) && length(v) == 1L
    }, logical(1L))
    if (all(scalar)) return(.manifest_json_unvalue(x))
    lapply(x, .manifest_from_json)
}

.MANIFEST_JSON_SPECIAL <- c(
    `NA` = NA_real_, `NaN` = NaN, `Inf` = Inf, `-Inf` = -Inf
)

.manifest_json_unvalue <- function(vals) {
    special <- vapply(vals, function(v) {
        is.character(v) && v %in% names(.MANIFEST_JSON_SPECIAL)
    }, logical(1L))
    is_num <- vapply(vals, is.numeric, logical(1L))
    if (any(is_num) && all(is_num | special)) {
        # integer unless a double or a NaN / Inf says otherwise
        as_int <- all(vapply(vals[is_num], is.integer, logical(1L))) &&
            all(unlist(vals[special]) == "NA")
        out <- rep(if (as_int) NA_integer_ else NA_real_, length(vals))
        out[is_num] <- unlist(vals[is_num])
        if (!as_int) {
            out[special] <- .MANIFEST_JSON_SPECIAL[unlist(vals[special])]
        }
        return(out)
    }
    out <- unlist(vals)
    if (is.character(out)) out[out == "NA"] <- NA_character_
    out
}

#' @export
#' @keywords internal
print.gmanifest <- function(x, ...) {
    # what the object holds, by the keys that retrieve it. Content is left to
    # manifestDiff(); a hash per record says nothing on its own.
    s <- x$summary
    counts <- function(n) {
        if (!length(n)) return("none")
        paste(names(n), unlist(n), collapse = ", ")
    }
    cat(sprintf("<gmanifest> schema %s
", x$schema_version))
    cat(sprintf("  uid: %s | source: %s
", x$object$uid %||% "<none>",
        x$object$source %||% "in memory"))
    cat(sprintf("  cells: %s | features: %s
",
        counts(s$n_cells), counts(s$n_features)))
    # the id slots are the counts above
    for (sn in setdiff(names(x$slots), c("cell_ID", "feat_ID"))) {
        cat(sprintf("  %s\n", sn))
        for (rec in x$slots[[sn]]) {
            cat(sprintf("    %s\n", paste(unlist(rec$keys), collapse = " / ")))
        }
    }
    # a record whose tags disagree read cleanly, so it is not unreadable
    tagged <- unlist(lapply(names(x$slots), function(sn) {
        lapply(x$slots[[sn]], function(rec) {
            if (length(rec$tags_disagree)) {
                id <- .manifest_item_id(sn, rec)
                list(id = id, label = sprintf("%s (%s)", id,
                    paste(rec$tags_disagree, collapse = ", ")),
                    warning = .manifest_tag_warning(id, rec$tags_disagree))
            }
        })
    }), recursive = FALSE)
    tagged <- Filter(Negate(is.null), tagged)
    if (length(tagged)) {
        cat(sprintf("  tags disagree (%d): %s\n", length(tagged),
            paste(vapply(tagged, `[[`, "", "label"), collapse = ", ")))
    }
    unread <- setdiff(x$warnings, vapply(tagged, `[[`, "", "warning"))
    if (length(unread)) {
        cat(sprintf("  unreadable (%d): %s\n", length(unread),
            paste(unread, collapse = ", ")))
    }
    invisible(x)
}


# fingerprint_data() methods ####

# Payloads GiottoClass itself understands. Content is hashed from extracted
# atomic data, never from the payload object: an object holding external
# pointers or environments hashes by instance (a SpatRaster read twice from one
# file gives two hashes), and incidental attributes - a data.table key, a
# Matrix factor cache - would read as content. .fp_hash() uses rlang::hash(),
# which streams into the hasher without building a serialized copy.

# atomic content hashes in full, names and dimnames included. A list is the
# hash of its elements' fingerprints, so an element nothing recognises makes
# the whole list unidentifiable.
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("vector"), function(x, ...) {
    if (is.atomic(x)) return(.fp_hash(x))
    if (!is.list(x)) callNextMethod()
    .fp_hash(list(names = names(x), parts = lapply(x, fingerprint_data)))
})

# by column, so a data.table key or index does not read as a change
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("data.frame"), function(x, ...) {
    .fp_hash(list(names = names(x), cols = lapply(x, fingerprint_data)))
})

# Matrix classes are plain S4 over atomic slots (@x, @i, @p, @Dim, ...), so
# every slot is hashed except the cached factorizations
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("Matrix"), function(x, ...) {
    sn <- setdiff(methods::slotNames(x), "factors")
    .fp_hash(c(
        list(class = class(x)[[1L]]),
        stats::setNames(lapply(sn, function(s) slot(x, s)), sn)
    ))
})

setOldClass("igraph")

# integer edge list plus attributes; vertex names travel in the attributes
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("igraph"), function(x, ...) {
    .fp_hash(list(
        n = igraph::vcount(x),
        directed = igraph::is_directed(x),
        edges = igraph::as_edgelist(x, names = FALSE),
        vattr = igraph::vertex_attr(x),
        eattr = igraph::edge_attr(x)
    ))
})

# Stride-sampled: geometry lives behind a pointer and extracting all of it is
# the cost this avoids. `k` values are read regardless of size (Inf reads
# all). Coordinates are compared as a canonical multiset and to 12
# significant digits, so a shapefile round trip does not read as a change.
#' @rdname fingerprint_data
#' @param k numeric. SpatVector only: number of geometries sampled
#' @export
setMethod("fingerprint_data", signature("SpatVector"), function(
        x, k = .MANIFEST_FP_N, ...) {
    n <- terra::nrow(x)
    idx <- if (is.infinite(k) || n <= k) {
        seq_len(n)
    } else {
        unique(as.integer(seq.int(1L, n, length.out = k)))
    }
    sub <- x[idx]
    .fp_hash(list(
        n = n,
        ext = .fp_num(as.vector(terra::ext(x))),
        crds = .fp_canonical_crds(sub),
        att = lapply(terra::values(sub), function(cc) as.character(.fp_num(cc)))
    ))
})

# a deferred affine transform: every slot is plain numeric / character, so all
# of them are hashed (the matrix, its decomposition, and the anchor extent)
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("affine2d"), function(x, ...) {
    sn <- methods::slotNames(x)
    .fp_hash(stats::setNames(
        lapply(sn, function(s) fingerprint_data(slot(x, s))), sn
    ))
})

# A function by its code: the whole deparse, so primitives (NULL formals and
# body) stay distinct. Not the closure itself, whose hash moves once the JIT
# swaps in bytecode and which carries its whole environment. Without
# "useSource", comments and layout do not count. Captured values are not seen:
# two closures with the same code and different captures hash the same.
#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("function"), function(x, ...) {
    .fp_hash(deparse(x,
        control = c("keepNA", "keepInteger", "niceNames", "showAttributes")))
})

# Pixels at display resolution, plus the placement. Identifying the source file
# instead gave the same pixels a new fingerprint whenever they moved to a new
# file - a saveGiotto() export, or the temp file terra spills an arithmetic
# result to - and none at all to a raster held in memory.
#
# method = "display" is what plot() reads: it uses the overviews where a file
# has them, so a pyramid or COG never reads full-resolution tiles. Its values
# depend on the format (overview pixels are resampled), so two fingerprints
# compare only for the same image in the same format; that is the only
# comparison a diff makes. It can miss a local edit finer than the grid.
.MANIFEST_FP_RASTER_N <- 10000L

#' @rdname fingerprint_data
#' @export
setMethod("fingerprint_data", signature("SpatRaster"), function(x, ...) {
    d <- terra::spatSample(x, size = .MANIFEST_FP_RASTER_N,
        method = "display")
    .fp_hash(list(
        dim = dim(x),
        ext = .fp_num(as.vector(terra::ext(x))),
        # layer names are dropped: a re-export renames layers without
        # touching a pixel
        vals = unname(terra::values(d, mat = TRUE))
    ))
})
