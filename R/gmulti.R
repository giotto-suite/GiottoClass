# =============================================================================
# giottoMulti — federated container for multiple giotto objects
# =============================================================================
#
# A data coordination harness: N child `giotto` objects presented as one
# analysable unit. Non-spatial content (expression, metadata, dim reductions)
# is joint across samples; spatial content stays per-child, because each child
# has its own coordinate space.
#
# `giottoMulti` contains the `gAny` virtual base rather than `giotto` — see
# `classes-virtuals.R` for why. The practical consequence is that a spatial
# method with no `giottoMulti` signature fails loudly instead of reading an
# empty slot.
#
# Design record: `vignettes/articles/design_gmulti.Rmd`. This file carries
# the class, its construction path, the identity registry, the `@cell_ID` /
# `@feat_ID` narrowing contract, and the `@mapping` federation layer:
#
#   * `gmultiMapping()` / `gmultiMapping<-` — the three-axis federation
#     declaration (`spat_unit`, `feat_type`, `values`), validated, with
#     universe-scoped invalidation and block-on-expansion (plan Q1/Q5)
#   * shared-domain overrides (`getExpression`, `getCellMetadata`,
#     `getFeatureMetadata`) — joint slot when populated, mapping-driven
#     assembly from children when not, `samples =` addressing
#   * spatial-domain per-child dispatch (get/set SpatialLocations,
#     SpatialNetwork, PolygonInfo, FeatureInfo, GiottoImage)
#   * container surface: `as(g, "giottoMulti")`, `[`, `[[<-`, `names<-`, show
#
# Deferred, with the stage that brings it:
#
#   * `@view` / `@spaces` recipe subsystem — stage 4 (plan vs 1-8). Those
#     slots hold plain tagged lists, not S4 step objects (plan Q7)
#   * `@groups` + combined defaults (the `[[1L]]` default-handle pick in
#     `.gm_resolve_axis`) — stage 7 (plan fed 11, 12)
#
# =============================================================================


# The separator in a global `sample::id`.
#
# One definition so that every site that writes or parses a global ID is
# tied to the same searchable name rather than to a bare literal. That is
# the whole benefit -- `.gm_id_sep` says what it is and finds its own
# callers; `"::"` says nothing and collides with the `::` operator and with
# comments when you grep for it.
#
# Cheap enough to be worth it: every use is a VECTORISED call (`paste`,
# `paste0`, `regexpr(fixed = TRUE)`), so this is looked up once per call and
# never per element. Nothing in an inner loop reads it.
#
# The value is not expected to change -- it is part of the public ID format,
# which users read off their own results and downstream packages parse, so
# changing it breaks that format. What went away is the pretence that a
# CALLER could change it: two `sep =` formals defaulted to this, no caller
# ever passed anything else, and the parse and prefix paths carried the
# literal independently anyway. A different separator would have been
# written but not read.
.gm_id_sep <- "::"


# CLASS ####

#' @title S4 giottoMulti
#' @name giottoMulti-class
#' @description
#' Container for multiple `giotto` objects whose spatial information is kept
#' separate (one space per child) but whose expression-space analysis is
#' shared across all cells.
#'
#' @slot objects named `list` of `giotto` objects (children)
#' @slot id_map `list` with elements `cells` and `feats`. `cells` holds one
#'   entry per spat_unit handle in `@mapping`: each sample's local IDs, the
#'   `sample::id` globals built once from them, and each sample's offset into
#'   the globals. `feats` is a `data.table` mapping
#'   `(object, local_id) -> global_id`. Covers every child ID and is never
#'   narrowed; derived from the children and `@mapping`, never edited.
#' @slot id_sig `list` of per-child ID length-signatures. With the cached
#'   local IDs, drives id_map cache invalidation in `initialize()`.
#' @slot mapping `list` declaring how child-level content federates up to
#'   gmulti-level handles. Three axes — `spat_unit`, `feat_type`, and
#'   `values` (expression matrix names; flat, not per-universe) — each a
#'   list of named character vectors mapping `sample -> child-level name`.
#'   Every entry keys every sample; `NA_character_` is the deliberate-skip
#'   sentinel ("this sample does not contribute to this handle"). A fourth
#'   entry, `join`, names each feature-type handle's join of differing
#'   panels: `"inner"` or `"outer"`.
#'   Auto-discovered at construction; edited via [gmultiMapping()].
#' @slot groups named `list` of character vectors declaring that a name
#'   refers to several samples at once. Usable anywhere a sample name is,
#'   so no `samples =` formal changes. Entries may name other groups
#'   (resolved recursively); membership is expanded at **resolution**, not
#'   at registration, so a group tracks the current child population.
#'   Edited via [gmultiGroup()]. Unlike every other registry here,
#'   `@groups` is **not** reset when the child population changes — see
#'   the note in `initialize()`.
#'
#' @slot expression shared expression matrices (rows = union of features,
#'   cols = global cell IDs)
#' @slot expression_feat available feature types
#' @slot cell_metadata shared cell metadata (one row per global cell ID)
#' @slot feat_metadata shared feature metadata (one row per global feature)
#' @slot cell_ID shared cell ID lists (global IDs). Records active narrowing
#'   from stage 2; `NULL` means unfiltered.
#' @slot feat_ID shared feature ID lists (global IDs), same contract.
#' @slot dimension_reduction shared joint dim-reductions (PCA, UMAP, harmony)
#' @slot nn_network shared joint NN graphs
#' @slot spatial_network **cross-sample** spatial networks, nested
#'   `spat_unit -> name` — the same shape as `giotto@spatial_network`.
#'   Both endpoints of every edge are `sample::id` globals, so an edge may
#'   span samples, which is why these cannot live on a child whose slot
#'   knows only its own cell IDs. Per-sample networks are *not* here; they
#'   stay on the children.
#'
#'   A network built in a coordinate frame takes that frame's name by
#'   default, so two frames do not collide, and carries the frame in its
#'   `@parameters$space`. See `adr/0006`.
#'
#'   **This is the only multi-level spatial slot, and the test is whether the
#'   artifact can be decomposed into per-sample pieces.** An edge cannot: its
#'   endpoints are in two samples and no per-sample representation of it
#'   exists. Locations, polygons, points and images all can — each one belongs
#'   to exactly one sample — so they stay on the children, where the owning
#'   sample is *where the thing lives* rather than a prefix on a string. See
#'   the spatial setters below.
#' @slot spatial_enrichment shared spatial enrichment results
#' @slot multiomics shared multi-omics info
#'
#' @slot instructions giotto-style instructions
#' @slot parameters analysis parameters (mirrors `giotto@parameters`)
#' @slot versions package versions
#' @slot misc miscellaneous
#' @slot source on-disk source / project manager (e.g.
#'   [GiottoDisk::gDirSource]) where multi-level shared-domain artifacts
#'   live. `NULL` for in-memory multis. Children may carry their own
#'   per-sample sources; multi-level slots (shared `@expression`,
#'   `@dimension_reduction`, `@nn_network`) write to this one.
#' @slot view named `list` of view recipes. Reserved for stage 4.
#' @slot spaces named `list` of coordinate-frame recipes. Reserved for stage 4.
#'
#' @returns giottoMulti object
#' @exportClass giottoMulti
giottoMulti <- setClass(
    "giottoMulti",
    contains = "gAny",
    slots = c(
        # multi-specific
        objects             = "list",
        id_map              = "list",
        id_sig              = "list",
        mapping             = "list",
        groups              = "list",

        # shared-domain (names aligned with giotto)
        expression          = "nullOrList",
        expression_feat     = "nullOrChar",
        cell_metadata       = "nullOrList",
        feat_metadata       = "nullOrList",
        cell_ID             = "nullOrList",
        feat_ID             = "nullOrList",
        spatial_enrichment  = "nullOrList",
        dimension_reduction = "nullOrList",
        nn_network          = "nullOrList",
        spatial_network     = "nullOrList",
        multiomics          = "ANY",

        # infrastructure
        instructions        = "nullOrInstructions",
        parameters          = "ANY",
        versions            = "list",
        misc                = "list",
        source              = "ANY",
        view                = "nullOrList",
        spaces              = "nullOrList"
    ),
    prototype = list(
        objects             = list(),
        id_map              = list(cells = NULL, feats = NULL),
        id_sig              = list(),
        mapping             = list(spat_unit = list(), feat_type = list(),
            values = list(), join = character()),
        groups              = list(),

        expression          = NULL,
        expression_feat     = NULL,
        cell_metadata       = NULL,
        feat_metadata       = NULL,
        cell_ID             = NULL,
        feat_ID             = NULL,
        spatial_enrichment  = NULL,
        dimension_reduction = NULL,
        nn_network          = NULL,
        spatial_network     = NULL,
        multiomics          = NULL,

        instructions        = NULL,
        parameters          = list(),
        versions            = .versions_info(),
        misc                = list(),
        source              = NULL,
        view                = NULL,
        spaces              = NULL
    )
)


# INITIALIZE ####

#' @noRd
setMethod("initialize", signature("giottoMulti"), function(.Object, objects = NULL, ...) {
    .Object <- callNextMethod(.Object, ...)

    # GiottoClass 0.8.0 stores affine matrices pre-multiplied; see
    # updateGiottoObject(), which the children get below
    if (.gversion(.Object) < "0.8.0") {
        .Object@spaces <- .update_spaces_affine_layout(.Object@spaces)
        .gversion(.Object) <- packageVersion("GiottoClass")
    }

    # Construction path: ingest the children. Skipped on bare re-init calls
    # (no `objects` arg) so an already-constructed giottoMulti can be
    # re-initialized without re-supplying its children.
    if (!is.null(objects) && length(objects) > 0L) {
        checkmate::assert_list(objects, types = "giotto", names = "unique",
            .var.name = "objects")
        for (nm in names(objects)) {
            .gm_refuse_namespaced_child(objects[[nm]], nm)
        }

        .Object@objects <- objects
    }

    # children saved before 0.8.0 are updated as their own initialize() would
    old <- vapply(.Object@objects, function(g) .gversion(g) < "0.8.0",
        logical(1L))
    .Object@objects[old] <- lapply(.Object@objects[old], updateGiottoObject)

    # Default instructions, same lifecycle as on a single giotto: created
    # on first initialize if not user-supplied. The multi is the object the
    # user views and operates on, so a populated @instructions is needed
    # for downstream tools (python path, plotting prefs, etc.).
    if (is.null(.Object@instructions)) {
        .Object@instructions <- createGiottoInstructions()
    }

    # its own uid, as a giotto gets one: the multi is a new object, not any
    # one of its children
    .Object <- .gobject_uid_init(.Object)

    if (length(.Object@objects) == 0L) return(.Object)

    # Source resolution: federated multi keeps per-child sources intact but
    # also carries one multi-level source for cross-sample shared-domain
    # artifacts (joint PCA, joint NN networks). Enforce backend-type
    # homogeneity across any sourced children: mixing parquet- and
    # bpcells-backed children breaks union/cbind dispatch downstream.
    .Object@source <- .gm_resolve_source(.Object@source, .Object@objects)

    # id_map: cache rebuilt when child length-signatures differ from the
    # cached signature, or a child's IDs differ from those the cell map was
    # built from. Children rename IDs in place (`remapIDs()`), so length
    # alone misses changes. The content check is an identical() per cached
    # vector, which compares the pooled strings by pointer: ~20 ms for 10M
    # IDs. The cell map also follows @mapping, so it is built after it.
    #
    # When the population changes (child added / removed / replaced),
    # @cell_ID / @feat_ID narrowing is reset to NULL: those slots record the
    # *surviving set from a prior filter on a specific population*, which is
    # no longer well-defined after a structural change. User-facing contract:
    # re-run the filter on the expanded multi to recompute. The alternative —
    # letting a new child silently inherit whatever narrowing the parent
    # carries — would report a filter that child never went through, so
    # narrowing is treated as eager state tied to a specific population.
    #
    # `@groups` is deliberately NOT reset here, and is the only registry on
    # this class that opts out. The others cache *derived* state, so a
    # population change makes them wrong and recomputing is free. A group is
    # a user's declaration of intent — silently dropping a member because a
    # child went away discards something no recompute can recover. A group
    # naming a departed child is caught at resolution instead, where the
    # error can name the missing member.
    cur_sig <- .gm_compute_sig(.Object@objects)
    children_changed <- !identical(cur_sig, .Object@id_sig) ||
        !.gm_cell_idmap_matches(.Object@id_map$cells, .Object@objects)
    if (children_changed) {
        .Object@id_map$feats <- .gm_build_feat_idmap(.Object@objects)
        .Object@id_sig <- cur_sig
        .Object@cell_ID <- NULL
        .Object@feat_ID <- NULL
    }

    # mapping: auto-discover only when empty (first construction). This is
    # what makes @mapping the authoritative universe of spat_unit / feat_type
    # handles, which `.gm_narrowing_keys()` depends on — deriving those keys
    # from the lazily-populated joint slots alone means a default-scoped
    # subset() records no narrowing at all and silently no-ops.
    #
    # When the mapping is already populated, seed entries for any sample the
    # entries do not key yet — the supported add paths (`[[<-`, direct
    # `@objects` edits caught by the signature check) run through here, so a
    # newly added child is auto-declared rather than left dangling (plan Q1).
    mapping_empty <- length(.Object@mapping$spat_unit) == 0L &&
        length(.Object@mapping$feat_type) == 0L &&
        length(.Object@mapping$values) == 0L
    old_mapping <- .Object@mapping
    if (mapping_empty) {
        .Object@mapping <- .gm_discover_mapping(.Object@objects)
    } else {
        .Object@mapping <- .gm_seed_new_samples(.Object)
    }
    .gm_profile_panels(.Object, old_mapping)

    .Object <- .gm_sync_cell_idmap(.Object, force = children_changed)

    if (children_changed) .Object <- .gm_seed_active_defaults(.Object)

    .Object
})


# CONSTRUCTOR ####

#' @title Create a giottoMulti object
#' @name createGiottoMulti
#' @description Container for multiple `giotto` objects analyzed in a shared
#' expression space. Each child keeps its own spatial information; shared
#' analyses (joint dim reduction, NN graphs, clustering) live on the parent.
#'
#' @param objects named `list` of `giotto` objects
#' @param instructions a `giottoInstructions` object (optional)
#' @param source on-disk source / project manager (e.g.
#'   [GiottoDisk::gDirSource]) for cross-sample shared-domain artifacts.
#'   If `NULL` (default), auto-acquired from the first sourced child; if
#'   no child carries a source, the multi is in-memory. When supplied,
#'   must be the same backend class as any source the children carry.
#'
#' @details
#' The multi's default spat_unit and feat_type are set here and stored in its
#' instructions (see [activeSpatUnit()]): the one every sample carries; when
#' several are, the one every sample already uses, else `cell` / `rna`. When
#' none applies, building warns and calls that need a default fail until one
#' is set.
#' @returns `giottoMulti`
#' @examples
#' \dontrun{
#' g1 <- GiottoData::loadGiottoMini("visium")
#' g2 <- GiottoData::loadGiottoMini("viz")
#' mg <- createGiottoMulti(list(visium = g1, viz = g2))
#' }
#' @export
createGiottoMulti <- function(objects, instructions = NULL, source = NULL) {
    checkmate::assert_list(objects, types = "giotto", names = "unique")
    args <- list(objects = objects)
    if (!is.null(instructions)) args$instructions <- instructions
    if (!is.null(source)) args$source <- source
    x <- do.call(new, c("giottoMulti", args))
    # built from its samples' saved states, which its first save records as
    # parents
    .gobject_snapshot_from(x, objects)
}


# COERCION ####

#' Wrap a single `giotto` as a one-child `giottoMulti`.
#'
#' Useful as a quick path for code that wants to operate uniformly on a multi
#' (no class branches), and to gain the lazy view layer (`subset()` /
#' view-filter on read) on top of a single giotto without committing to a
#' destructive in-place subset.
#'
#' The child is named `"sample1"` by default. To pick a different name use
#' `createGiottoMulti(list(my_name = g))` directly.
#' @name as-giottoMulti
#' @aliases as,giotto,giottoMulti-method
setAs("giotto", "giottoMulti", function(from) {
    createGiottoMulti(list(sample1 = from))
})


# INTROSPECTION ####

#' @noRd
setMethod("names", "giottoMulti", function(x) names(x@objects))

#' @noRd
setMethod("length", "giottoMulti", function(x) length(x@objects))

# `[[` on a giottoMulti selects a CHILD, not a slot — unlike `[[` on a
# `giotto`, which returns slot contents. The two are not interchangeable, and
# code that walks joint slots must read them off the object directly.
#
# The child comes back as stored: no narrowing, no `sample::` prefix, no
# joint reshaping. `[[` / `[[<-` are for construction and internal
# per-sample work (reader fan-out, per-sample network builds, assembly), and
# are not documented as a way to read a multi's content: a multi is read
# through its own getters, where `samples =` narrows the multi's output
# (adr/0008).
#' @noRd
setMethod("[[", signature(x = "giottoMulti", i = "ANY", j = "missing"),
    function(x, i, j, ...) {
        x@objects[[i]]
    }
)

#' @noRd
setReplaceMethod("[[",
    signature(x = "giottoMulti", i = "ANY", j = "missing", value = "giotto"),
    function(x, i, j, ..., initialize = TRUE, value) {
        # Collision, arriving from the child side. See `gmultiGroup<-` for
        # the group side and for why neither side defers to resolution.
        if (is.character(i) && length(i) == 1L && i %in% names(x@groups)) {
            stop("[giottoMulti] '", i, "' is already a registered group ",
                "(see gmultiGroups()). A child and a group cannot share a ",
                "name; drop the group first with gmultiGroup(x, '", i,
                "') <- NULL.", call. = FALSE)
        }

        # Children are edited only while nothing at the multi level was
        # built over them. Views and spaces are re-resolved on every read and
        # the registry is rebuilt below, so they stay valid; joint results
        # and the frozen subset would silently go stale.
        built <- .gm_multi_level_results(x)
        if (length(built) > 0L) {
            stop(sprintf(paste0(
                "[giottoMulti] cannot add or replace child '%s': the multi ",
                "holds results built over its current children (%s). Edit ",
                "children before subsetting or computing at the multi level, ",
                "or start again from them: createGiottoMulti(mg@objects)."),
                i, paste(built, collapse = ", ")), call. = FALSE)
        }

        .gm_refuse_namespaced_child(value, i)
        x@objects[[i]] <- value
        # Default: re-initialize so id_map rebuilds and @mapping auto-seeds
        # the new sample (plan Q1). Cost is a length-vector signature check on
        # N children (microseconds). Bulk-add callers can pass
        # `initialize = FALSE` and run `initialize(mg)` once at the end to
        # amortize.
        if (isTRUE(initialize)) x <- initialize(x)
        x
    }
)

#' @noRd
setMethod("[", signature(x = "giottoMulti", i = "ANY"),
    function(x, i, j, ..., drop = TRUE) {
        # Select children by name or integer index; return a new giottoMulti
        # with the chosen subset. Joint shared slots are auto-pruned to the
        # surviving sample::id globals so the result is self-consistent.
        sel <- if (is.character(i)) {
            bad <- setdiff(i, names(x))
            if (length(bad) > 0L) {
                stop("[giottoMulti] unknown child(ren): ",
                    paste(bad, collapse = ", "), call. = FALSE)
            }
            i
        } else {
            names(x)[i]
        }
        out <- x
        out@objects <- x@objects[sel]

        # Compute the surviving global cell-id set from kept samples'
        # globals in every spat_unit, then prune every joint shared slot to
        # it. Features are not sample-namespaced so feat_metadata stays as-is.
        if (length(x@id_map$cells) > 0L) {
            keep_globals <- unique(unlist(lapply(x@id_map$cells,
                .gm_entry_globals, samples = sel), use.names = FALSE)) %||%
                character()
            out@expression          <- .gm_prune_expression(out@expression, keep_globals)
            out@cell_metadata       <- .gm_prune_cell_metadata(out@cell_metadata, keep_globals)
            out@dimension_reduction <- .gm_prune_dim_reduction(out@dimension_reduction, keep_globals)
            out@nn_network          <- .gm_prune_nn_network(out@nn_network, keep_globals)
            out@spatial_enrichment  <- .gm_prune_spatial_enrichment(out@spatial_enrichment, keep_globals)
            out@spatial_network     <- .gm_prune_spatial_network(out@spatial_network, keep_globals)
        }

        # @mapping entries key every sample — prune dropped samples so the
        # every-entry-keys-every-sample invariant holds for the survivors.
        out@mapping <- .gm_prune_mapping_samples(out@mapping, sel)

        # @groups is NOT pruned, on purpose. Its members are a declaration,
        # not a cache keyed by the population, so dropping the ones that no
        # longer resolve would quietly rewrite what the user asked for --
        # and `mg["a"]["a"]` would then differ from `mg["a"]` in what it
        # still remembers. A group naming a departed child errors at
        # resolution, naming the member.

        # rebuild id_map for the new child set
        out@id_sig <- list()
        out <- initialize(out)

        # initialize() clears the narrowing on any population change, but
        # dropping children is not a new population for the ones kept: their
        # frozen narrowing still holds, so it is carried over, restricted to
        # them. Features are not sample-namespaced and carry as they are.
        if (!is.null(x@cell_ID)) {
            out@cell_ID <- lapply(x@cell_ID, function(ids) {
                ids[.gm_sample_of(ids) %in% sel]
            })
        }
        out@feat_ID <- x@feat_ID
        out
    }
)

# A child's cell IDs carry no namespace: the multi gives each sample its own
# when it reads, so one already there would nest.
.gm_refuse_namespaced_child <- function(g, name) {
    for (su in names(g@cell_ID)) {
        ids <- g@cell_ID[[su]]
        if (length(ids) && any(grepl(.gm_id_sep, ids, fixed = TRUE))) {
            stop(sprintf(paste0("[giottoMulti] child '%s' has cell IDs ",
                "in a namespace ('%s', spat_unit '%s'). A multi gives each ",
                "sample its namespace; rename the child's cells first, e.g. ",
                "with remapIDs(rename =)."), name,
                ids[grepl(.gm_id_sep, ids, fixed = TRUE)][[1L]], su),
                call. = FALSE)
        }
    }
    invisible(g)
}

#' The sample part of each global cell ID (before the first separator).
#' @noRd
.gm_sample_of <- function(ids) {
    pos <- regexpr(.gm_id_sep, ids, fixed = TRUE)
    out <- substr(ids, 1L, pos - 1L)
    out[pos < 0L] <- NA_character_
    out
}

#' @noRd
setReplaceMethod("names", signature(x = "giottoMulti", value = "character"),
    function(x, value) {
        old_names <- names(x@objects)
        if (length(value) != length(old_names)) {
            stop(sprintf(
                "[giottoMulti] names() <- requires length %d (got %d)",
                length(old_names), length(value)
            ), call. = FALSE)
        }
        if (anyDuplicated(value)) {
            stop("[giottoMulti] child names must be unique", call. = FALSE)
        }
        clash <- intersect(value, names(x@groups))
        if (length(clash) > 0L) {
            stop("[giottoMulti] ",
                paste(sprintf("'%s'", clash), collapse = ", "),
                " already registered as group(s) (see gmultiGroups()). A ",
                "child and a group cannot share a name.", call. = FALSE)
        }

        # Rewrite sample::id prefix across every joint shared slot that
        # carries cell-axis keys. Features are never sample-namespaced
        # (id_map$feats$global_id == local_id) so feat_metadata stays as-is.
        # Disk-backed networks (parquetEdgeStore) get a separate alias-layer
        # treatment — this in-memory walk doesn't touch them.
        old_to_new <- stats::setNames(value, old_names)
        x@expression          <- .gm_rewrite_expression(x@expression, old_to_new)
        x@cell_metadata       <- .gm_rewrite_cell_metadata(x@cell_metadata, old_to_new)
        x@dimension_reduction <- .gm_rewrite_dim_reduction(x@dimension_reduction, old_to_new)
        x@nn_network          <- .gm_rewrite_nn_network(x@nn_network, old_to_new)
        x@spatial_enrichment  <- .gm_rewrite_spatial_enrichment(x@spatial_enrichment, old_to_new)
        x@spatial_network     <- .gm_rewrite_spatial_network(x@spatial_network, old_to_new)
        x@cell_ID             <- .gm_rewrite_narrowing(x@cell_ID, old_to_new)

        # @mapping entries are keyed by sample name — rename the keys too,
        # or every entry stops matching and every read errors.
        x@mapping <- .gm_rename_mapping_samples(x@mapping, old_to_new)

        # @groups members name samples, so they follow a rename. This is the
        # opposite of what `[` does, and the difference is whether a correct
        # rewrite exists: a rename has exactly one, a removal has none. Group
        # *names* are a separate namespace and are left alone.
        x@groups <- lapply(x@groups, .gm_rename_group_members,
            old_to_new = old_to_new)

        names(x@objects) <- value
        # id_map embeds the old names in object column AND in global_id;
        # full rebuild is the simplest correct path.
        x@id_sig <- list()
        initialize(x)
    }
)


# SHOW ####

#' @noRd
setMethod("show", "giottoMulti", function(object) {
    cat(sprintf("An object of class %s\n", class(object)))

    # children: cell + feature counts from each child's active default
    # (spatIDs / featIDs). Mirrors what id_map and the view counters use,
    # so the per-child totals sum to the global "total" below — avoiding
    # the double-counting that summing lengths(child@cell_ID) would do
    # when a child has cells in multiple spat_units.
    nms <- names(object)
    cat(sprintf("  %d child object(s):\n", length(object)))
    # kept / total per child under the default spat_unit's narrowing, so a
    # sample a subset emptied reads as 0 rather than as its full count
    kept <- if (length(object@cell_ID) > 0L) {
        su <- tryCatch(.gm_default_handle(object, "spat_unit"),
            error = function(e) NULL)
        if (!is.null(su)) .gm_cells_by_sample(object, su)
    }
    for (nm in nms) {
        g <- object@objects[[nm]]
        n_c <- length(tryCatch(spatIDs(g), error = function(e) character()))
        n_f <- length(tryCatch(featIDs(g), error = function(e) character()))
        c_txt <- if (is.null(kept)) sprintf("%d cells", n_c) else
            sprintf("%d / %d cells", length(kept[[nm]]), n_c)
        cat(sprintf("    %s: %s, %d features\n", nm, c_txt, n_f))
    }

    # view: subset filter state — visible / total reflects whether the user
    # has narrowed the view. `n_c_vis` / `n_f_vis` go through the gmulti's
    # spatIDs / featIDs methods, which intersect @id_map with the active
    # @cell_ID / @feat_ID narrowing. Totals come straight from children
    # (the unfiltered baseline) and are independent of any narrowing.
    if (!is.null(object@id_map$cells) || !is.null(object@id_map$feats)) {
        n_c_vis <- length(tryCatch(spatIDs(object),
            error = function(e) character()))
        n_c_total <- sum(vapply(object@objects, function(g) {
            length(tryCatch(spatIDs(g),
                error = function(e) character()))
        }, integer(1L)))

        per_child_feats <- lapply(object@objects, function(g) {
            tryCatch(featIDs(g), error = function(e) character())
        })
        n_f_vis <- length(tryCatch(featIDs(object),
            error = function(e) character()))
        n_f_total <- length(unique(unlist(per_child_feats, use.names = FALSE)))

        c_flag <- if (n_c_vis < n_c_total) " (filtered)" else ""
        f_flag <- if (n_f_vis < n_f_total) " (filtered)" else ""
        cat(sprintf("  view: %d / %d cells%s, %d / %d features%s\n",
            n_c_vis, n_c_total, c_flag, n_f_vis, n_f_total, f_flag))

        # shared: how many features are simultaneously present in all active
        # children. This is what getExpression(mg) would return as features
        # when assembling from children. When all children share a panel the
        # count matches the view total; with mismatched panels it's smaller.
        f_intersect <- Reduce(intersect, per_child_feats)
        if (!is.null(object@id_map$feats)) {
            f_intersect <- intersect(f_intersect,
                unique(object@id_map$feats$global_id))
        }
        if (length(f_intersect) != n_f_total) {
            cat(sprintf("  shared: %d feature(s) common to all children\n",
                length(f_intersect)))
        }
    }

    # populated joint shared slots
    populated <- .gm_populated_joint_slots(object)
    if (length(populated) > 0L) {
        cat(sprintf("  joint slots: %s\n",
            paste(populated, collapse = ", ")))
    }

    # mapping: which handles federate across children, per axis. One line
    # per axis listing the gmulti-level handles and the number of
    # participating (non-NA) samples.
    # The active handle is marked; its count says how many samples a read
    # through it reaches. With none, say so rather than erroring.
    # A feature type also shows its recorded join.
    fmt_axis <- function(axis_list, active, join = NULL) {
        if (length(axis_list) == 0L) return(NULL)
        entries <- vapply(names(axis_list), function(h) {
            tags <- c(sum(!is.na(axis_list[[h]])),
                if (identical(h, active)) "active",
                if (!is.null(join)) join[[h]] %||% "inner")
            sprintf("%s (%s)", h, paste(tags, collapse = ", "))
        }, character(1L))
        paste(entries, collapse = ", ")
    }
    for (axis in c("spat_unit", "feat_type", "values")) {
        active <- if (axis != "values") {
            tryCatch(.gm_default_handle(object, axis),
                error = function(e) NA_character_)
        }
        line <- fmt_axis(object@mapping[[axis]], active,
            join = if (axis == "feat_type") object@mapping$join)
        if (is.null(line)) next
        if (isTRUE(is.na(active))) {
            line <- sprintf("%s; no default, see %s()", line,
                if (axis == "spat_unit") "activeSpatUnit" else "activeFeatType")
        }
        cat(sprintf("  %s: %s\n", axis, line))
    }

    invisible(NULL)
})


# SUBSET ####

#' @title Subset a giottoMulti
#' @name subset-giottoMulti
#' @description
#' Narrow the multi to a subset of its observations (global cell IDs) and/or
#' features. Eager: the surviving set is frozen on `@cell_ID` / `@feat_ID`,
#' and every populated joint shared slot is trimmed in place. A predicate is
#' evaluated once, at the call; nothing re-evaluates it later. For a
#' selection that follows the data, record it on a view with `view = `.
#'
#' The narrowing applies to one spat_unit (`spat_unit`, default the active
#' one); other spat_units are left as they are. Children (`@objects`) are
#' never modified: reads through the multi apply the narrowing on the way
#' out. Points and images
#' are raw content and are not removed by a cell subset. A sample left with no
#' cells stays in the multi and is reported; drop it explicitly with
#' `mg[...]`.
#'
#' Subset returns a new `giottoMulti`; R copy-on-modify means the original is
#' untouched and acts as the "widen back" handle.
#' @param x a `giottoMulti`
#' @param subset predicate expression, captured unevaluated and evaluated
#'   against the joint values (see [spatValues()]). Eagerly, its result is
#'   intersected with `cells`; with `view = `, it becomes the recorded
#'   filter step.
#' @param cells `character` vector of global cell IDs to retain. `NULL` =
#'   no cell-level filter.
#' @param features `character` vector of global feature IDs to retain.
#'   `NULL` = no feature-level filter.
#' @param negate logical. Invert the predicate. Folded into the recorded
#'   predicate, matching `subset(<giotto>)`.
#' @param samples `NULL` or `character`. Children (or group names) to keep.
#'   Eagerly, this is `x[samples]`. With `view = `, it records a sample step
#'   on the view instead, resolved before the view's other steps.
#' @param view `NULL` or `character(1)`. When supplied, records the
#'   predicate as a filter step and/or `samples` as a sample step on the
#'   named view (created if new) instead of narrowing eagerly.
#' @param spat_unit,feat_type the spat_unit the cell narrowing applies to,
#'   and the feat_type the feature narrowing applies to (and the predicate
#'   reads). `NULL` uses the active ones.
#' @param ... additional scope args forwarded to `spatValues()` when a
#'   recorded filter step resolves
#' @returns a `giottoMulti` with `@cell_ID` / `@feat_ID` narrowed and
#'   populated joint slots trimmed accordingly. `@id_map` (the identity
#'   registry) is left untouched — it records identity, not selection.
#' @examples
#' \dontrun{
#' subset(mg, cells = c("a::c1", "a::c2"))
#' subset(mg, leiden_clus == 1)
#' subset(mg, samples = "a")
#' subset(mg, leiden_clus == 1, view = "cluster1")
#' subset(mg, samples = c("a", "b"), view = "pair")
#' }
#' @export
setMethod("subset", "giottoMulti",
    function(x, subset, cells = NULL, features = NULL, negate = FALSE,
             samples = NULL, view = NULL, spat_unit = NULL,
             feat_type = NULL, ...) {
        # Recording path, mirroring subset(<giotto>). Q8 removed the recipe
        # builders, so this is now the only way to put a filter step on a
        # gmulti view. `subset` sits ahead of `cells` / `features` because
        # the generic's second positional is the predicate everywhere else;
        # every existing caller passes those two by name.
        if (!is.null(view)) {
            # Capture BEFORE testing for absence. `missing(subset)` forces
            # the promise when the argument arrived through the generic's
            # `...` into S4's `.local` wrapper, which evaluates the
            # predicate in the caller's frame and fails on the first column
            # name. An absent `subset` deparses to the bare symbol.
            has_pred <- .subset_has_predicate(substitute(subset))
            if (!has_pred && is.null(samples)) {
                stop("`view = ` records a predicate or a sample selection, ",
                    "so `subset` or `samples` is required. To narrow by ID ",
                    "instead, drop `view` and pass `cells = ` / ",
                    "`features = `.", call. = FALSE)
            }
            pred <- NULL
            if (has_pred) {
                pred <- substitute(subset)
                pred <- .eager_substitute_env(pred,
                    .find_predicate_env(pred, parent.frame()))
            }
            scope_args <- c(Filter(Negate(is.null), list(
                spat_unit = spat_unit, feat_type = feat_type)), list(...))
            return(.record_view_on_gobject(x, view, function(v) {
                .view_record_subset(v, pred = pred,
                    samples = samples, negate = negate,
                    scope_args = scope_args)
            }))
        }
        has_pred <- .subset_has_predicate(substitute(subset))
        if (!is.null(samples)) {
            x <- x[.gm_resolve_samples(x, samples, site = "subset")]
            if (is.null(cells) && is.null(features) && !has_pred) return(x)
        }
        su <- spat_unit %||% .gm_default_handle(x, "spat_unit")
        ft <- feat_type %||% .gm_default_handle(x, "feat_type")
        # Eagerly, a predicate is evaluated once -- the same way a view's
        # filter step is -- and only its result is kept. The narrowing is a
        # frozen ID set: nothing re-evaluates it when the data under it
        # changes. A movable selection is what `view =` is for.
        if (has_pred) {
            pred <- substitute(subset)
            pred <- .eager_substitute_env(pred,
                .find_predicate_env(pred, parent.frame()))
            v <- .view_record_subset(.new_view(), pred = pred,
                negate = negate, scope_args = c(
                    list(spat_unit = su, feat_type = ft), list(...)))
            keep <- .surviving_cell_ids(x, v, spat_unit = su,
                feat_type = ft)
            cells <- if (is.null(cells)) keep else intersect(cells, keep)
        }
        out <- subsetGiotto(
            gobject = x,
            spat_unit = su,
            feat_type = ft,
            cell_ids = cells,
            feat_ids = features
        )
        emptied <- .gm_emptied_samples(x, out, su)
        if (length(emptied) > 0L) {
            vmsg(sprintf(paste0("[subset] no '%s' cells left in sample(s) ",
                "%s. They stay in the multi, with their raw content; drop ",
                "them with `mg[setdiff(names(mg), ...)]`."), su,
                toString(emptied)))
        }
        out
    }
)

#' Every cell of one multi-level spat_unit, as `sample::id`
#' @noRd
.gm_unit_cell_ids <- function(gobject, spat_unit) {
    e <- .gm_cell_idmap_entry(gobject, spat_unit)
    if (is.null(e)) character() else e$global
}

#' Samples that had cells of `spat_unit` before a subset and have none
#' after. A sample with no cells in that unit to begin with is not reported.
#' @noRd
.gm_emptied_samples <- function(before, after, spat_unit) {
    after_by <- .gm_cells_by_sample(after, spat_unit)
    if (is.null(after_by)) return(character())
    before_ids <- before@cell_ID[[spat_unit]] %||%
        .gm_unit_cell_ids(before, spat_unit)
    had <- unique(.gm_sample_of(before_ids))
    intersect(names(after_by)[lengths(after_by) == 0L], had)
}


# ID ACCESSORS ####

# `@id_map` is read through the existing `spatIDs` / `featIDs` generics rather
# than a dedicated accessor: the ID vectors serve every caller. Internal code
# reads cell entries through `.gm_cell_idmap_entry()`.

#' @rdname spatIDs-generic
#' @export
setMethod(
    "spatIDs", signature(x = "giottoMulti"),
    function(x, object = NULL, local = FALSE, spat_unit = NULL, ...) {
        # one cell map entry per spat_unit handle; no unit names the
        # multi's default handle
        e <- .gm_cell_idmap_entry(x, spat_unit)
        if (is.null(e) || length(e$global) == 0L) return(character())
        samples <- names(e$local)
        if (!is.null(object)) {
            samples <- intersect(samples, .gm_resolve_objects(x, object))
        }
        ids <- .gm_entry_globals(e, samples)
        # @cell_ID narrowing: when set, intersect with global ids. The slot
        # is nested by spat_unit; restrict to one spat_unit if requested,
        # else union across spat_units. Empty @cell_ID is "no narrowing".
        # The registry itself is never narrowed, so this applies on read.
        keep <- NULL
        if (length(x@cell_ID) > 0L) {
            surv <- if (is.null(spat_unit)) {
                unique(unlist(x@cell_ID, use.names = FALSE))
            } else {
                x@cell_ID[[spat_unit]]
            }
            if (!is.null(surv)) keep <- ids %in% surv
        }
        if (isTRUE(local)) {
            ids <- unlist(e$local[samples], use.names = FALSE) %||% character()
        }
        if (is.null(keep)) ids else ids[keep]
    }
)

#' @rdname spatIDs-generic
#' @export
setMethod(
    "featIDs", signature(x = "giottoMulti"),
    function(x, object = NULL, local = FALSE, uniques = TRUE,
             feat_type = NULL, ...) {
        m <- x@id_map$feats
        if (is.null(m) || nrow(m) == 0L) return(character())
        if (!is.null(object)) {
            target <- .gm_resolve_objects(x, object)
            keep <- m$object %in% target
            m <- m[keep, ]
        }
        # @feat_ID narrowing: same pattern as @cell_ID in spatIDs above,
        # nested by feat_type instead of spat_unit.
        if (length(x@feat_ID) > 0L) {
            surv <- if (is.null(feat_type)) {
                unique(unlist(x@feat_ID, use.names = FALSE))
            } else {
                x@feat_ID[[feat_type]]
            }
            if (!is.null(surv)) {
                m <- m[m$global_id %in% surv, ]
            }
        }
        ids <- if (isTRUE(local)) m$local_id else m$global_id
        if (isTRUE(uniques)) unique(ids) else ids
    }
)


# INTERNAL HELPERS ####

#' Resolve which children a per-object method should operate on.
#'
#' @param x giottoMulti
#' @param object NULL (all children), or character vector of object names
#' @returns character vector of object names
#' @noRd
.gm_resolve_objects <- function(x, object = NULL) {
    if (is.null(object)) return(names(x))
    # `object =` and `samples =` are the same namespace, so a group name
    # works in both. The only difference is the NULL case: here it means
    # "all children" rather than "no selection".
    .gm_resolve_samples(x, object, "giottoMulti", what = "object")
}

# Decide the multi's @source slot from a (possibly-NULL) explicit value and
# the children's per-child sources.
# - All sourced children must share the same source class. Error otherwise.
# - If `explicit` is provided, it must also match that class. If it doesn't
#   match because no children have sources, accept it as-is.
# - If `explicit` is NULL, adopt the first sourced child's source.
# - If no children have sources and no explicit source provided, leave NULL.
#' @noRd
.gm_resolve_source <- function(explicit, objects) {
    child_sources <- lapply(objects, function(g) g@source)
    have_source <- !vapply(child_sources, is.null, logical(1L))
    if (any(have_source)) {
        classes <- vapply(child_sources[have_source],
            function(s) class(s)[[1L]], character(1L))
        if (length(unique(classes)) > 1L) {
            stop("[giottoMulti] children carry sources of different classes (",
                paste(unique(classes), collapse = ", "),
                "). All sourced children must use the same backend.",
                call. = FALSE)
        }
        if (!is.null(explicit) && class(explicit)[[1L]] != classes[[1L]]) {
            stop("[giottoMulti] explicit source class '",
                class(explicit)[[1L]],
                "' does not match children's source class '",
                classes[[1L]], "'.", call. = FALSE)
        }
    }
    if (!is.null(explicit)) return(explicit)
    first_idx <- which(have_source)[1L]
    if (!is.na(first_idx)) return(child_sources[[first_idx]])
    NULL
}

#' Keys over which a `":all:"` narrowing is recorded on @cell_ID / @feat_ID.
#'
#' `@mapping` is the authoritative universe for both axes: it is populated at
#' construction by `.gm_discover_mapping()` and covers every spat_unit /
#' feat_type any child declares. The joint slots are only a lazily-populated
#' cache — they are empty on a freshly constructed multi and stay empty until
#' something explicitly writes one, so deriving keys from them alone means a
#' `":all:"` narrowing records nothing at all and `subset()` silently no-ops.
#'
#' The joint-slot and `@cell_ID` / `@feat_ID` names are still unioned in, to
#' cover multis whose `@mapping` was cleared.
#' @noRd
.gm_narrowing_keys <- function(gobject, axis = c("spat_unit", "feat_type")) {
    axis <- match.arg(axis)
    declared <- names(gobject@mapping[[axis]])
    cached <- switch(axis,
        "spat_unit" = c(
            names(gobject@expression),
            names(gobject@cell_metadata),
            names(gobject@cell_ID)
        ),
        "feat_type" = c(
            unlist(lapply(gobject@expression, names), use.names = FALSE),
            unlist(lapply(gobject@feat_metadata, names), use.names = FALSE),
            names(gobject@feat_ID)
        )
    )
    unique(c(declared, cached))
}

#' Names a child carries on one mapping axis.
#'
#' For `spat_unit` / `feat_type` these are the child's `@cell_ID` /
#' `@feat_ID` keys (the authoritative source of which spat_units /
#' feat_types exist in that child); for `values` it is the union of
#' expression names across the child's nestings — the values axis is flat,
#' one map applied within whichever universe resolves (plan Q5).
#' @noRd
.gm_child_axis_names <- function(g, axis) {
    out <- switch(axis,
        spat_unit = tryCatch(names(slot(g, "cell_ID")),
            error = function(e) character()),
        feat_type = tryCatch(names(slot(g, "feat_ID")),
            error = function(e) character()),
        values = tryCatch(
            unique(unlist(lapply(g@expression, function(by_su) {
                lapply(by_su, names)
            }), use.names = FALSE)),
            error = function(e) character()),
        stop("[.gm_child_axis_names] unknown axis: ", axis, call. = FALSE)
    )
    out %||% character()
}

#' Auto-discover the federation mapping from a list of child gobjects.
#'
#' Assembles the symmetric trivial mapping for `spat_unit` / `feat_type`:
#' for every (handle, sample) pair, the entry keys **every** sample — the
#' handle name where the child carries a slot of that name,
#' `NA_character_` (the deliberate-skip sentinel) where it doesn't. So
#' participation is always the declared key set, never inferred from what
#' happens to exist (plan Q1/Q5b).
#'
#' Children with non-matching names (e.g. "rna" in one sample vs
#' "transcripts" in another for the same modality) get separate entries by
#' name — discovery never silently equates differently-named slots.
#' Reconciling them is a declaration edit via `gmultiMapping<-`.
#'
#' The `values` axis is seeded to the ingest convention `"raw"`: every
#' sample that has *any* expression is keyed `"raw"` — even when its
#' matrices are named differently, so the first joint read fails loudly
#' naming the sample (plan Q5b rule 2) instead of silently dropping it.
#' The remedies are the user's call: rename the child's matrix, point the
#' entry at what it *is* called, or set it `NA_character_` to skip.
#' Samples with no expression at all are seeded `NA` (nothing to federate).
#' Child-level normalized or scaled matrices are not seeded: each was
#' normalized in its own sample's expression space (adr/0010).
#'
#' Every feature-type handle's join is seeded `"inner"`, so the setting is
#' in the mapping before anything is read (adr/0010).
#' @noRd
.gm_discover_mapping <- function(objects) {
    if (length(objects) == 0L) {
        return(list(spat_unit = list(), feat_type = list(), values = list(),
            join = character()))
    }
    samples <- names(objects)
    discover_axis <- function(axis) {
        per_child <- lapply(objects, .gm_child_axis_names, axis = axis)
        all_names <- unique(unlist(per_child, use.names = FALSE))
        if (length(all_names) == 0L) return(list())
        out <- lapply(all_names, function(nm) {
            vals <- vapply(samples, function(s) {
                if (nm %in% per_child[[s]]) nm else NA_character_
            }, character(1L))
            stats::setNames(vals, samples)
        })
        names(out) <- all_names
        out
    }

    per_child_v <- lapply(objects, .gm_child_axis_names, axis = "values")
    has_expr <- vapply(samples, function(s) {
        length(per_child_v[[s]]) > 0L
    }, logical(1L))
    values_axis <- if (any(has_expr)) {
        list(raw = stats::setNames(
            ifelse(has_expr, "raw", NA_character_), samples))
    } else {
        list()
    }

    .gm_seed_joins(list(
        spat_unit = discover_axis("spat_unit"),
        feat_type = discover_axis("feat_type"),
        values = values_axis
    ))
}

# The three axes of `@mapping` whose entries key samples. `join` is keyed by
# feature-type handle instead, so sample-wise edits skip it.
.gm_mapping_axes <- c("spat_unit", "feat_type", "values")

#' Give every feature-type handle a join, `"inner"` unless one is recorded,
#' and drop joins for handles no longer declared.
#' @noRd
.gm_seed_joins <- function(mapping) {
    fts <- names(mapping$feat_type)
    join <- mapping$join %||% character()
    join <- join[names(join) %in% fts]
    new <- setdiff(fts, names(join))
    mapping$join <- c(join, stats::setNames(rep("inner", length(new)), new))
    mapping
}

#' Profile the mapped children's feature panels per feature-type handle.
#'
#' Runs where the mapping is set (construction, a new child, every
#' `gmultiMapping<-`), for the handles whose entry or join changed since
#' `old`. Reads stay silent: an assembled result is never stored back on
#' the multi, so a read has no "first" to report on (adr/0010).
#'
#' Differing panels give a message with the shared and union counts and
#' what the recorded join keeps. Under half shared also warns, since a naming
#' mismatch (symbols against stable IDs) looks like this.
#' @noRd
.gm_profile_panels <- function(x, old = NULL) {
    new <- x@mapping
    fts <- names(new$feat_type)
    if (!is.null(old)) {
        fts <- fts[vapply(fts, function(h) {
            !identical(old$feat_type[[h]], new$feat_type[[h]]) ||
                !identical(old$join[[h]], new$join[[h]])
        }, logical(1L))]
    }
    for (h in fts) {
        entry <- new$feat_type[[h]]
        entry <- entry[!is.na(entry) & names(entry) %in% names(x@objects)]
        if (length(entry) < 2L) next
        panels <- lapply(names(entry), function(s) {
            x@objects[[s]]@feat_ID[[entry[[s]]]]
        })
        shared <- length(Reduce(intersect, panels))
        union <- length(unique(unlist(panels, use.names = FALSE)))
        if (shared == union) next
        join <- new$join[[h]] %||% "inner"
        keeps <- if (join == "inner") {
            sprintf(paste0("the inner join keeps the %d shared; ",
                "gmultiMapping(mg, \"join\", \"%s\") <- \"outer\" keeps all ",
                "%d"), shared, h, union)
        } else {
            sprintf(paste0("the outer join keeps all %d, with ",
                "measured_<sample> columns in feature metadata"), union)
        }
        message(sprintf(paste0("[giottoMulti] feature type '%s': panels ",
            "differ across samples (%d shared of %d); %s."),
            h, shared, union, keeps))
        if (shared < union / 2) {
            warning(sprintf(paste0("[giottoMulti] feature type '%s': under ",
                "half the features are shared (%d of %d). Check that the ",
                "samples name features the same way, such as symbols ",
                "against stable IDs."), h, shared, union), call. = FALSE)
        }
    }
    invisible(NULL)
}

#' Seed `@mapping` entries for samples added after construction (plan Q1).
#'
#' Idempotent: only samples missing from an entry are appended; existing
#' entries (including `NA` skips) are never overwritten. Seeding rule per
#' handle: universe already materialized -> `NA_character_` (expansion is
#' blocked — opting in means dropping the joint content, then
#' re-declaring); otherwise the handle name when the child carries it,
#' `NA` when it doesn't. Handles the new children introduce that no
#' existing entry covers are added fresh from discovery.
#' @noRd
.gm_seed_new_samples <- function(x) {
    mapping <- x@mapping
    # multis built before the values axis existed: give them the slot
    if (is.null(mapping$values)) mapping$values <- list()
    samples <- names(x@objects)

    # which samples are genuinely new (keyed by no entry on any axis)?
    # computed before seeding so the handle-addition pass below can tell
    # a new child from a handle the user deliberately removed
    already_keyed <- unique(unlist(lapply(mapping[.gm_mapping_axes],
        function(ax) lapply(ax, names)), use.names = FALSE))
    new_samples <- setdiff(samples, already_keyed)

    for (axis in c("spat_unit", "feat_type", "values")) {
        for (handle in names(mapping[[axis]])) {
            entry <- mapping[[axis]][[handle]]
            missing_s <- setdiff(samples, names(entry))
            if (length(missing_s) == 0L) next
            materialized <- .gm_universe_materialized(x, axis, handle)
            seeded <- vapply(missing_s, function(s) {
                if (materialized) return(NA_character_)
                child_names <- .gm_child_axis_names(x@objects[[s]], axis)
                target <- if (axis == "values") "raw" else handle
                if (target %in% child_names) target else NA_character_
            }, character(1L))
            mapping[[axis]][[handle]] <-
                c(entry, stats::setNames(seeded, missing_s))
        }
    }

    # Brand-new handles introduced by the added children get added with
    # plain discovery semantics — but ONLY when carried by a genuinely new
    # sample. A handle the user deliberately removed from the mapping must
    # not be re-added by a bare re-init (a user-set mapping survives).
    if (length(new_samples) > 0L) {
        discovered <- .gm_discover_mapping(x@objects)
        for (axis in c("spat_unit", "feat_type", "values")) {
            new_handles <- setdiff(names(discovered[[axis]]),
                names(mapping[[axis]]))
            for (handle in new_handles) {
                entry <- discovered[[axis]][[handle]]
                if (any(!is.na(entry[new_samples]))) {
                    mapping[[axis]][[handle]] <- entry
                }
            }
        }
    }
    # a feature type the new children bring is seeded "inner", as at
    # construction
    .gm_seed_joins(mapping)
}

#' Does joint content exist for this handle's universe?
#'
#' Used by the block-on-expansion rule (plan Q1) and child-add seeding:
#' joint content was built from a specific participation set, so widening
#' the declaration afterwards would leave content that omits a sample the
#' declaration now claims. Narrowing state (`@cell_ID` / `@feat_ID`) is
#' selection, not content — it doesn't count.
#' @noRd
.gm_universe_materialized <- function(x, axis, handle) {
    lvl1 <- function(sl) handle %in% names(sl)
    lvl2 <- function(sl) {
        handle %in% unlist(lapply(sl, names), use.names = FALSE)
    }
    lvl3 <- function(sl) {
        handle %in% unlist(lapply(sl, function(by_su) {
            lapply(by_su, names)
        }), use.names = FALSE)
    }
    switch(axis,
        spat_unit = lvl1(x@expression) || lvl1(x@cell_metadata) ||
            lvl1(x@feat_metadata) || lvl1(x@spatial_enrichment) ||
            lvl1(x@nn_network) ||
            lvl1(x@spatial_network) ||
            # dimension_reduction: approach -> spat_unit -> ...
            lvl2(x@dimension_reduction),
        feat_type = lvl2(x@expression) || lvl2(x@cell_metadata) ||
            lvl2(x@feat_metadata) || lvl2(x@spatial_enrichment) ||
            lvl2(x@nn_network) ||
            # spatial_network has no feat_type level, matching giotto's
            lvl3(x@dimension_reduction),
        values = lvl3(x@expression),
        stop("[.gm_universe_materialized] unknown axis: ", axis,
            call. = FALSE)
    )
}

#' @noRd
.gm_prune_mapping_samples <- function(mapping, keep) {
    mapping[.gm_mapping_axes] <- lapply(mapping[.gm_mapping_axes],
        function(axis_list) {
            lapply(axis_list, function(entry) entry[names(entry) %in% keep])
        })
    mapping
}

#' @noRd
.gm_rename_mapping_samples <- function(mapping, old_to_new) {
    mapping[.gm_mapping_axes] <- lapply(mapping[.gm_mapping_axes],
        function(axis_list) {
            lapply(axis_list, function(entry) {
                hit <- names(entry) %in% names(old_to_new)
                names(entry)[hit] <- unname(old_to_new[names(entry)[hit]])
                entry
            })
        })
    mapping
}

#' Apply the active giottoMulti narrowing to a joint-slot subobject.
#'
#' Shared-domain getter methods read the joint slot and pass the result here.
#' Resolves which globals are currently in scope for the subobject's own
#' spat_unit / feat_type, then defers the filtering itself to
#' `.narrow_subobject()` — the per-class axis knowledge is shared with the
#' recipe layer's `resolveRecipe()` rather than duplicated here.
#'
#' A no-op on a single giotto: there is nothing to narrow against, and the
#' subobject is already aligned with the gobject's cells.
#' @noRd
.gm_apply_view <- function(x, gobject, cells = NULL) {
    if (!inherits(gobject, "giottoMulti")) return(x)
    # Active narrowing lives in @cell_ID / @feat_ID, indexed by spat_unit /
    # feat_type. @id_map is the full identity registry, not an active filter.
    # Subobjects expose their own spat_unit / feat_type via accessors.
    su <- tryCatch(spatUnit(x), error = function(e) NULL)
    ft <- tryCatch(featType(x), error = function(e) NULL)
    allowed <- if (!is.null(su) && length(su) == 1L) {
        gobject@cell_ID[[su]]
    } else NULL
    # a view resolved at the parent is already in globals, same vocabulary
    if (!is.null(cells)) {
        allowed <- if (is.null(allowed)) cells else intersect(allowed, cells)
    }
    feats <- if (!is.null(ft) && length(ft) == 1L) {
        gobject@feat_ID[[ft]]
    } else NULL

    .narrow_subobject(x, cells = allowed, feats = feats)
}

#' Compute a cheap length-signature of each child's ID slots.
#'
#' Used by `initialize(giottoMulti)` as a fast-path: if signatures match the
#' cached `@id_sig`, the id_map is up-to-date and we skip the rebuild. Catches
#' cells/features added or removed and a child added or replaced. A
#' same-length rename of cell IDs is caught by `.gm_cell_idmap_matches()`.
#' @noRd
.gm_compute_sig <- function(objects) {
    lapply(objects, function(g) {
        list(
            cell = lengths(slot(g, "cell_ID")),
            feat = lengths(slot(g, "feat_ID"))
        )
    })
}

#' The cell map: for each spat_unit handle in `@mapping`, every
#' participating sample's local IDs, the `sample::id` globals in sample
#' order, and where each sample's run starts in them. A sample's globals are
#' `global[offsets[[s]] + seq_along(local[[s]])]`. The local vectors are the
#' children's own, shared rather than copied. `mapping` records the entry the
#' map was built from, so editing it rebuilds the map.
#' @noRd
.gm_build_cell_idmap <- function(x) {
    handles <- x@mapping$spat_unit %||% list()
    if (length(handles) == 0L) return(NULL)
    lapply(handles, function(entry) {
        units <- entry[!is.na(entry) & names(entry) %in% names(x@objects)]
        local <- lapply(names(units), function(s) {
            x@objects[[s]]@cell_ID[[units[[s]]]] %||% character()
        })
        names(local) <- names(units)
        n <- as.numeric(lengths(local))
        global <- unlist(lapply(names(local), function(s) {
            remapIDs(local[[s]], namespace = s)
        }), use.names = FALSE) %||% character()
        list(mapping = entry, units = units, local = local, global = global,
            offsets = stats::setNames(cumsum(n) - n, names(local)))
    })
}

#' The multi with its cell map rebuilt when `@mapping$spat_unit` differs
#' from what the map was built from, or when `force`d
#' @noRd
.gm_sync_cell_idmap <- function(x, force = FALSE) {
    built_from <- lapply(x@id_map$cells %||% list(), `[[`, "mapping")
    if (force || !identical(built_from, x@mapping$spat_unit %||% list())) {
        x@id_map$cells <- .gm_build_cell_idmap(x)
    }
    x
}

#' Whether every child still has the IDs the cell map was built from
#' @noRd
.gm_cell_idmap_matches <- function(cells, objects) {
    for (e in cells) {
        for (s in names(e$units)) {
            g <- objects[[s]]
            if (is.null(g)) return(FALSE)
            ids <- g@cell_ID[[e$units[[s]]]] %||% character()
            if (!identical(ids, e$local[[s]])) return(FALSE)
        }
    }
    TRUE
}

#' One spat_unit handle's cell map entry. `NULL` names the multi's default;
#' `NULL` is returned when the multi has no default to fall back on.
#' @noRd
.gm_cell_idmap_entry <- function(gobject, spat_unit = NULL) {
    if (is.null(spat_unit)) {
        spat_unit <- tryCatch(.gm_default_handle(gobject, "spat_unit"),
            error = function(e) NULL)
        if (is.null(spat_unit)) return(NULL)
    } else {
        .gm_resolve_axis(gobject, "spat_unit", spat_unit)  # undeclared: error
    }
    gobject@id_map$cells[[spat_unit]]
}

#' The globals of `samples` in one cell map entry, in sample order
#' @noRd
.gm_entry_globals <- function(e, samples = names(e$local)) {
    samples <- intersect(names(e$local), samples)
    if (length(samples) == length(e$local)) {
        return(e$global)
    }
    idx <- unlist(lapply(samples, function(s) {
        e$offsets[[s]] + seq_along(e$local[[s]])
    }), use.names = FALSE)
    e$global[idx %||% integer()]
}

# The cell map a multi read is translating through, and the scope that sets
# it. A read hands each child's output to `remapIDs(namespace =)`, which
# would paste the namespace onto every ID again; inside this scope, IDs
# identical to a sample's cached ones come back as that sample's slice of the
# cached globals instead. Only the identical case is taken: IDs in child
# order paste at ~0.08 s per million, and a match() against the cache hashes
# the whole sample on every call, so it only wins on near-full reads that
# are out of order.
.gm_id_scope <- new.env(parent = emptyenv())

#' @noRd
.gm_with_id_map <- function(gobject, code) {
    old <- .gm_id_scope$cells
    .gm_id_scope$cells <- gobject@id_map$cells
    on.exit(.gm_id_scope$cells <- old, add = TRUE)
    code
}

#' The cached globals of `ids` in `sample`, or `NULL` when no cell map in
#' scope holds them in that order
#' @noRd
.gm_cached_globals <- function(ids, sample) {
    for (e in .gm_id_scope$cells) {
        loc <- e$local[[sample]]
        if (!is.null(loc) && identical(ids, loc)) {
            return(e$global[e$offsets[[sample]] + seq_along(loc)])
        }
    }
    NULL
}

#' @noRd
.gm_build_feat_idmap <- function(objects) {
    parts <- lapply(names(objects), function(nm) {
        ids <- tryCatch(featIDs(objects[[nm]]), error = function(e) character())
        if (length(ids) == 0L) return(NULL)
        # default passthrough: feature names are the same global vocabulary
        data.table::data.table(
            object = nm,
            local_id = ids,
            global_id = ids
        )
    })
    parts <- Filter(Negate(is.null), parts)
    if (length(parts) == 0L) return(NULL)
    data.table::rbindlist(parts)
}


# ---- multi-level results ---------------------------------------------------
#
# Joint slots hold results computed over the multi's children; `show()`
# prints them as "joint slots".

#' @noRd
.gm_populated_joint_slots <- function(x) {
    candidates <- c("expression", "cell_metadata", "feat_metadata",
        "dimension_reduction", "nn_network", "spatial_enrichment",
        "spatial_network")
    has <- vapply(candidates, function(s) {
        v <- slot(x, s)
        !is.null(v) && length(v) > 0L
    }, logical(1L))
    candidates[has]
}

# Everything outside @objects that was built over the current children: the
# joint slots, plus the frozen subset, which is a fixed ID list rather than a
# recipe. Bookkeeping (@id_map, @mapping, @groups) and the lazily resolved
# @view / @spaces are not results.
#' @noRd
.gm_multi_level_results <- function(x) {
    out <- .gm_populated_joint_slots(x)
    if (length(x@cell_ID) > 0L || length(x@feat_ID) > 0L) {
        out <- c(out, "subset")
    }
    out
}


# ---- helpers for sample-prefix rewriting on rename ------------------------
#
# Joint shared slots key cell-axis content by `sample::local_id`. Renaming a
# child (sample) requires rewriting that prefix everywhere it appears so
# downstream getters / view filters keep matching. Each helper walks one
# slot's specific nesting and returns the rewritten value. Features are
# never sample-namespaced (id_map$feats$global_id == local_id) so the
# feat_metadata / @feat_ID slots stay untouched.

#' @noRd
.rewrite_sample_id <- function(ids, old_to_new) {
    # Split "sample::rest" -> ("sample", "::rest"); remap sample part.
    pos <- regexpr(.gm_id_sep, ids, fixed = TRUE)
    has_sep <- pos > 0L
    if (!any(has_sep)) return(ids)
    samp <- substr(ids[has_sep], 1L, pos[has_sep] - 1L)
    rest <- substr(ids[has_sep], pos[has_sep],
        nchar(ids[has_sep]))   # keeps the "::"
    new_samp <- unname(old_to_new[samp])
    # Samples not in the rename map keep their original prefix (safety).
    new_samp[is.na(new_samp)] <- samp[is.na(new_samp)]
    ids[has_sep] <- paste0(new_samp, rest)
    ids
}

#' @noRd
.gm_rewrite_expression <- function(expr_slot, old_to_new) {
    if (is.null(expr_slot) || length(expr_slot) == 0L) return(expr_slot)
    for (su in names(expr_slot)) {
        for (ft in names(expr_slot[[su]])) {
            for (v in names(expr_slot[[su]][[ft]])) {
                e <- expr_slot[[su]][[ft]][[v]]
                m <- e[]
                cn <- colnames(m)
                if (!is.null(cn)) {
                    colnames(m) <- .rewrite_sample_id(cn, old_to_new)
                    e[] <- m
                }
                expr_slot[[su]][[ft]][[v]] <- e
            }
        }
    }
    expr_slot
}

#' @noRd
.gm_rewrite_cell_metadata <- function(cm_slot, old_to_new) {
    if (is.null(cm_slot) || length(cm_slot) == 0L) return(cm_slot)
    cell_ID <- NULL    # NSE
    for (su in names(cm_slot)) {
        for (ft in names(cm_slot[[su]])) {
            cm <- cm_slot[[su]][[ft]]
            dt <- data.table::copy(cm[])
            if ("cell_ID" %in% names(dt)) {
                dt[, cell_ID := .rewrite_sample_id(cell_ID, old_to_new)]
                cm[] <- dt
            }
            cm_slot[[su]][[ft]] <- cm
        }
    }
    cm_slot
}

#' @noRd
.gm_rewrite_dim_reduction <- function(dr_slot, old_to_new) {
    if (is.null(dr_slot) || length(dr_slot) == 0L) return(dr_slot)
    for (red in names(dr_slot)) {
        for (su in names(dr_slot[[red]])) {
            for (ft in names(dr_slot[[red]][[su]])) {
                for (method in names(dr_slot[[red]][[su]][[ft]])) {
                    for (nm in names(dr_slot[[red]][[su]][[ft]][[method]])) {
                        d <- dr_slot[[red]][[su]][[ft]][[method]][[nm]]
                        rn <- rownames(d@coordinates)
                        if (!is.null(rn)) {
                            rownames(d@coordinates) <-
                                .rewrite_sample_id(rn, old_to_new)
                        }
                        dr_slot[[red]][[su]][[ft]][[method]][[nm]] <- d
                    }
                }
            }
        }
    }
    dr_slot
}

#' @noRd
.gm_rewrite_nn_network <- function(nn_slot, old_to_new) {
    if (is.null(nn_slot) || length(nn_slot) == 0L) return(nn_slot)
    for (su in names(nn_slot)) {
        for (ft in names(nn_slot[[su]])) {
            for (nn_type in names(nn_slot[[su]][[ft]])) {
                for (nm in names(nn_slot[[su]][[ft]][[nn_type]])) {
                    nn <- nn_slot[[su]][[ft]][[nn_type]][[nm]]
                    g <- nn@network
                    if (inherits(g, "igraph")) {
                        vn <- names(igraph::V(g))
                        if (!is.null(vn)) {
                            new_vn <- .rewrite_sample_id(vn, old_to_new)
                            g <- igraph::set_vertex_attr(g,
                                "name", value = new_vn)
                            nn@network <- g
                        }
                    }
                    nn_slot[[su]][[ft]][[nn_type]][[nm]] <- nn
                }
            }
        }
    }
    nn_slot
}

#' @noRd
.gm_rewrite_spatial_enrichment <- function(se_slot, old_to_new) {
    if (is.null(se_slot) || length(se_slot) == 0L) return(se_slot)
    cell_ID <- NULL    # NSE
    for (su in names(se_slot)) {
        for (ft in names(se_slot[[su]])) {
            for (nm in names(se_slot[[su]][[ft]])) {
                se <- se_slot[[su]][[ft]][[nm]]
                dt <- data.table::copy(se[])
                if ("cell_ID" %in% names(dt)) {
                    dt[, cell_ID := .rewrite_sample_id(cell_ID, old_to_new)]
                    se[] <- dt
                }
                se_slot[[su]][[ft]][[nm]] <- se
            }
        }
    }
    se_slot
}

#' @noRd
.gm_rewrite_narrowing <- function(ids_slot, old_to_new) {
    if (is.null(ids_slot) || length(ids_slot) == 0L) return(ids_slot)
    lapply(ids_slot, .rewrite_sample_id, old_to_new = old_to_new)
}


# ---- helpers for joint slot pruning on child subset ------------------------
#
# After `g[keep_samples]` drops some samples from @objects, joint shared
# slots that key on `sample::local_id` still reference orphan globals
# (cells from dropped samples). These helpers prune each slot to the
# surviving global cell-id set so the result is self-consistent.

#' @noRd
.gm_prune_expression <- function(expr_slot, keep_globals) {
    if (is.null(expr_slot) || length(expr_slot) == 0L) return(expr_slot)
    for (su in names(expr_slot)) {
        for (ft in names(expr_slot[[su]])) {
            for (v in names(expr_slot[[su]][[ft]])) {
                e <- expr_slot[[su]][[ft]][[v]]
                m <- e[]
                cn <- colnames(m)
                if (!is.null(cn)) {
                    keep_idx <- cn %in% keep_globals
                    e[] <- m[, keep_idx, drop = FALSE]
                }
                expr_slot[[su]][[ft]][[v]] <- e
            }
        }
    }
    expr_slot
}

#' @noRd
.gm_prune_cell_metadata <- function(cm_slot, keep_globals) {
    if (is.null(cm_slot) || length(cm_slot) == 0L) return(cm_slot)
    cell_ID <- NULL    # NSE
    for (su in names(cm_slot)) {
        for (ft in names(cm_slot[[su]])) {
            cm <- cm_slot[[su]][[ft]]
            dt <- data.table::copy(cm[])
            if ("cell_ID" %in% names(dt)) {
                cm[] <- dt[cell_ID %in% keep_globals]
            }
            cm_slot[[su]][[ft]] <- cm
        }
    }
    cm_slot
}

#' @noRd
.gm_prune_dim_reduction <- function(dr_slot, keep_globals) {
    if (is.null(dr_slot) || length(dr_slot) == 0L) return(dr_slot)
    for (red in names(dr_slot)) {
        for (su in names(dr_slot[[red]])) {
            for (ft in names(dr_slot[[red]][[su]])) {
                for (method in names(dr_slot[[red]][[su]][[ft]])) {
                    for (nm in names(dr_slot[[red]][[su]][[ft]][[method]])) {
                        d <- dr_slot[[red]][[su]][[ft]][[method]][[nm]]
                        rn <- rownames(d@coordinates)
                        if (!is.null(rn)) {
                            keep_idx <- rn %in% keep_globals
                            d@coordinates <- d@coordinates[keep_idx, ,
                                drop = FALSE]
                        }
                        dr_slot[[red]][[su]][[ft]][[method]][[nm]] <- d
                    }
                }
            }
        }
    }
    dr_slot
}

#' @noRd
# The joint @spatial_network is `spat_unit -> name`, matching
# `giotto@spatial_network`, and holds the same kind of graph in the same
# slot name as an nnNetObj -- so these mirror `.gm_rewrite_nn_network` /
# `.gm_prune_nn_network` with two loops fewer.
#' @noRd
.gm_rewrite_spatial_network <- function(sn_slot, old_to_new) {
    if (is.null(sn_slot) || length(sn_slot) == 0L) return(sn_slot)
    for (su in names(sn_slot)) {
        for (nm in names(sn_slot[[su]])) {
            sn <- sn_slot[[su]][[nm]]
            for (s in c("network", "unfiltered")) {
                g <- slot(sn, s)
                if (!inherits(g, "igraph")) next
                vn <- names(igraph::V(g))
                if (is.null(vn)) next
                slot(sn, s) <- igraph::set_vertex_attr(g, "name",
                    value = .rewrite_sample_id(vn, old_to_new))
            }
            sn_slot[[su]][[nm]] <- sn
        }
    }
    sn_slot
}

#' @noRd
.gm_prune_spatial_network <- function(sn_slot, keep_globals) {
    if (is.null(sn_slot) || length(sn_slot) == 0L) return(sn_slot)
    for (su in names(sn_slot)) {
        for (nm in names(sn_slot[[su]])) {
            sn <- sn_slot[[su]][[nm]]
            g <- sn@network
            if (inherits(g, "igraph")) {
                vn <- names(igraph::V(g))
                if (!is.null(vn)) {
                    keep_v <- which(vn %in% keep_globals)
                    sn@network <- igraph::induced_subgraph(
                        g, igraph::V(g)[keep_v])
                }
            }
            sn_slot[[su]][[nm]] <- sn
        }
    }
    sn_slot
}

.gm_prune_nn_network <- function(nn_slot, keep_globals) {
    if (is.null(nn_slot) || length(nn_slot) == 0L) return(nn_slot)
    for (su in names(nn_slot)) {
        for (ft in names(nn_slot[[su]])) {
            for (nn_type in names(nn_slot[[su]][[ft]])) {
                for (nm in names(nn_slot[[su]][[ft]][[nn_type]])) {
                    nn <- nn_slot[[su]][[ft]][[nn_type]][[nm]]
                    g <- nn@network
                    if (inherits(g, "igraph")) {
                        vn <- names(igraph::V(g))
                        if (!is.null(vn)) {
                            keep_v <- which(vn %in% keep_globals)
                            nn@network <- igraph::induced_subgraph(
                                g, igraph::V(g)[keep_v])
                        }
                    }
                    nn_slot[[su]][[ft]][[nn_type]][[nm]] <- nn
                }
            }
        }
    }
    nn_slot
}

#' @noRd
.gm_prune_spatial_enrichment <- function(se_slot, keep_globals) {
    if (is.null(se_slot) || length(se_slot) == 0L) return(se_slot)
    cell_ID <- NULL    # NSE
    for (su in names(se_slot)) {
        for (ft in names(se_slot[[su]])) {
            for (nm in names(se_slot[[su]][[ft]])) {
                se <- se_slot[[su]][[ft]][[nm]]
                dt <- data.table::copy(se[])
                if ("cell_ID" %in% names(dt)) {
                    se[] <- dt[cell_ID %in% keep_globals]
                }
                se_slot[[su]][[ft]][[nm]] <- se
            }
        }
    }
    se_slot
}


# ---- federation resolution --------------------------------------------------

#' @noRd
# The gmulti-level default for `spat_unit` / `feat_type`.
#
# A federation may be heterogeneous -- different modalities, or different
# spat_unit conventions across samples -- and `@mapping` unions every child's
# handles, so the axis map is not a set of synonyms. Taking the first
# declared handle therefore lets the FIRST CHILD's convention stand for the
# whole multi, and every call for the others is silently routed to a handle
# they may not carry. That works only because typical use is homogeneous.
#
# Combined instead, in this order:
#   1. the one handle every current child participates in;
#   2. several such handles: the one every child already defaults to on its
#      own, since that is what each sample would use alone;
#   3. children that disagree: the suite's convention (`cell` / `rna`), when
#      every child carries it -- a name never outranks a choice someone made;
#   4. no shared handle: a single declared handle is still unambiguous (its
#      NAs are declared skips).
# Anything else is a genuine disagreement, and any pick misroutes someone or
# chooses a meaning for them -- so it is an error naming who carries what.
# The multi's own instruction outranks all of this (`.gm_active_default()`).
#' @noRd
.gm_combined_default <- function(gobject, axis, axis_map) {
    present <- names(gobject@objects)
    participates <- function(entry) {
        entry <- entry[names(entry) %in% present]
        length(entry) == length(present) && !anyNA(entry)
    }

    universal <- names(Filter(participates, axis_map))
    if (length(universal) == 1L) return(universal)
    if (length(universal) > 1L) {
        agreed <- unique(vapply(present, function(s) {
            own <- .gm_child_default(gobject@objects[[s]], axis)
            hit <- universal[vapply(universal, function(h) {
                identical(unname(axis_map[[h]][s]), own)
            }, logical(1L))]
            if (length(hit) == 1L) hit else NA_character_
        }, character(1L)))
        if (length(agreed) == 1L && !is.na(agreed)) return(agreed)
        convention <- switch(axis, spat_unit = "cell", feat_type = "rna")
        if (isTRUE(convention %in% universal)) return(convention)
        stop(.gm_no_default_msg(gobject, axis, axis_map[universal],
            "every child carries several, and they default to different ones"),
            call. = FALSE)
    }
    if (length(axis_map) == 1L) return(names(axis_map)[[1L]])
    stop(.gm_no_default_msg(gobject, axis, axis_map,
        "the children do not share one"), call. = FALSE)
}

# A child's own default for one axis, as its own name.
#' @noRd
.gm_child_default <- function(g, axis) {
    out <- tryCatch(suppressWarnings(switch(axis,
        spat_unit = set_default_spat_unit(g),
        feat_type = set_default_feat_type(g))), error = function(e) NULL)
    if (length(out) == 0L) NA_character_ else as.character(out[[1L]])
}

#' @noRd
.gm_no_default_msg <- function(gobject, axis, axis_map, why) {
    present <- names(gobject@objects)
    carriers <- vapply(names(axis_map), function(h) {
        entry <- axis_map[[h]]
        entry <- entry[names(entry) %in% present]
        paste(names(entry)[!is.na(entry)], collapse = "/")
    }, character(1L))
    setter <- switch(axis, spat_unit = "activeSpatUnit",
        feat_type = "activeFeatType")
    sprintf(paste0(
        "[gmulti] no default %s: %s. Declared handles and who carries them ",
        "-- %s. Set one with %s(mg) <- \"<name>\", or pass `%s =` ",
        "explicitly."),
        axis, why,
        paste(sprintf("'%s' (%s)", names(carriers), carriers),
            collapse = ", "),
        setter, axis)
}

# The multi's own active spat_unit / feat_type instruction, or NULL. It wins
# over every derived default, as on a giotto object.
#' @noRd
.gm_active_default <- function(gobject, axis) {
    key <- paste0("active_", axis)
    instrs <- gobject@instructions
    if (is.null(instrs)) return(NULL)
    val <- tryCatch(instrs[[key]], error = function(e) NULL)
    if (length(val) == 0L || is.na(val[[1L]])) return(NULL)
    as.character(val[[1L]])
}

# Seed the multi's active spat_unit / feat_type from the rule above, as a
# giotto object has them from creation, so the default is stored and stops
# moving with whatever the children hold at each call. Runs when the set of
# children or the mapping changes. A stored value is kept while it is still a
# declared handle some child carries, whoever set it; otherwise it is
# replaced. When no default can be derived nothing is seeded and it warns, so
# a multi can still be built and extended -- calls that need the default fail
# until one is set.
#' @noRd
.gm_seed_active_defaults <- function(x) {
    if (is.null(x@instructions) || length(x@objects) == 0L) return(x)
    for (axis in c("spat_unit", "feat_type")) {
        key <- paste0("active_", axis)
        axis_map <- x@mapping[[axis]] %||% list()
        cur <- .gm_active_default(x, axis)
        # still declared, and carried by some current child
        carried <- !is.null(cur) && cur %in% names(axis_map) &&
            any(!is.na(axis_map[[cur]][names(x@objects)]))
        if (carried) next
        if (!is.null(cur)) x@instructions[[key]] <- NULL
        if (length(axis_map) == 0L) next
        val <- tryCatch(.gm_combined_default(x, axis, axis_map),
            error = function(e) e)
        if (inherits(val, "error")) {
            warning(conditionMessage(val), call. = FALSE)
            next
        }
        x@instructions[[key]] <- val
    }
    x
}

# As above, but `NULL` when the axis is undeclared rather than an error.
# Used by `set_default_*()`, which warns that no default could be set. A
# declared axis the children disagree on stays an error.
#' @noRd
.gm_combined_default_or_null <- function(gobject, axis) {
    axis_map <- gobject@mapping[[axis]] %||% list()
    if (length(axis_map) == 0L) return(NULL)
    .gm_combined_default(gobject, axis, axis_map)
}

# The handle a read uses when none is named. For `spat_unit` / `feat_type`,
# the multi's own instruction, then the combined default above; for
# `values`, "raw" when declared, else a single declared handle. The handle
# is not checked against the mapping here, so a default naming stored joint
# content still reads it.
#' @noRd
.gm_default_handle <- function(gobject, axis) {
    axis_map <- gobject@mapping[[axis]] %||% list()
    if (axis == "values") {
        if ("raw" %in% names(axis_map)) return("raw")
        if (length(axis_map) == 1L) return(names(axis_map)[[1L]])
        if (length(axis_map) == 0L) {
            stop("[gmulti] no `name`/`values` requested and @mapping ",
                "declares no values handle. Declare one with ",
                "gmultiMapping(mg, \"values\", \"raw\") <- c(<sample> = ",
                "\"<matrix name>\", ...), or pass `name =`.", call. = FALSE)
        }
        stop("[gmulti] no `name`/`values` requested, no 'raw' handle ",
            "declared, and several values handles exist (",
            paste(names(axis_map), collapse = ", "),
            "). Specify one explicitly.", call. = FALSE)
    }
    active <- .gm_active_default(gobject, axis)
    if (!is.null(active)) return(active)
    if (length(axis_map) == 0L) {
        stop(sprintf(paste0("[gmulti] @mapping declares no %s handle. ",
            "Declare one with gmultiMapping(mg, \"%s\", \"<handle>\") <- ",
            "c(<sample> = \"<child %s>\", ...)."), axis, axis, axis),
            call. = FALSE)
    }
    .gm_combined_default(gobject, axis, axis_map)
}

# Participation and per-sample child-level names for one gmulti-level
# handle. `@mapping` is the only path by which child content becomes joint
# content: a handle it does not declare is an error, never a scan of the
# children for whatever happens to carry that name (adr/0010).
#
# @param handle gmulti-level name; NULL takes `.gm_default_handle()`
# @returns list(handle =, map = named character). Names of `map` are the
#   participating samples; NA-keyed samples are declared skips and left
#   out.
#' @noRd
.gm_resolve_axis <- function(gobject, axis, handle = NULL) {
    axis_map <- gobject@mapping[[axis]] %||% list()
    handle <- handle %||% .gm_default_handle(gobject, axis)

    if (!handle %in% names(axis_map)) {
        declared <- if (length(axis_map) == 0L) "none" else
            paste(sprintf("'%s'", names(axis_map)), collapse = ", ")
        stop(sprintf(paste0(
            "[gmulti] %s '%s' is not declared in @mapping (declared: %s). ",
            "Content federates only through the mapping; declare it with ",
            "gmultiMapping(mg, \"%s\", \"%s\") <- c(<sample> = \"<child ",
            "name>\", ...), using NA_character_ for a sample that does not ",
            "contribute."), axis, handle, declared, axis, handle),
            call. = FALSE)
    }

    entry <- axis_map[[handle]]
    # every entry keys every sample (validated on set; discovery seeds NA).
    # A sample missing entirely is hand-edit territory: loud.
    missing_s <- setdiff(names(gobject@objects), names(entry))
    if (length(missing_s) > 0L) {
        stop(sprintf(paste0(
            "[gmulti] mapping %s[['%s']] does not key sample(s): %s.\n",
            "Every entry keys every sample; use NA_character_ for a ",
            "deliberate skip."),
            axis, handle, paste(missing_s, collapse = ", ")),
            call. = FALSE)
    }
    entry <- entry[names(entry) %in% names(gobject@objects)]
    entry <- entry[!is.na(entry)]   # NA = declared non-participation
    list(handle = handle, map = entry)
}

# Resolve the federation: per-sample (spat_unit, feat_type) child-level
# names for a pair of gmulti-level handles. Combines two
# [.gm_resolve_axis] calls and intersects the participating samples.
#
# @returns list(su_handle =, ft_handle =, samples =) where `samples` is a
#   named list of `list(su = "<child_su>", ft = "<child_ft>")` keyed by
#   sample name (empty when no sample participates).
#' @noRd
.gm_resolve_participation <- function(gobject, spat_unit = NULL,
    feat_type = NULL) {
    su_res <- .gm_resolve_axis(gobject, "spat_unit", spat_unit)
    ft_res <- .gm_resolve_axis(gobject, "feat_type", feat_type)
    su_map <- su_res$map
    ft_map <- ft_res$map

    participants <- intersect(names(su_map), names(ft_map))
    samples <- lapply(participants, function(nm) {
        list(su = unname(su_map[nm]), ft = unname(ft_map[nm]))
    })
    names(samples) <- participants

    list(
        su_handle = su_res$handle,
        ft_handle = ft_res$handle,
        samples = samples
    )
}

# Split one name string at its first "sample::name" separator. Returns a
# list with `sample` (NULL when no prefix) and `name` (the remainder).
# `.gm_parse_name_samples()` is what getters call; this is its splitter.
#' @noRd
.parse_sample_qualified_name <- function(name) {
    if (is.null(name) || !nzchar(name)) return(list(sample = NULL, name = name))
    if (!grepl(.gm_id_sep, name, fixed = TRUE)) {
        return(list(sample = NULL, name = name))
    }
    idx <- regexpr(.gm_id_sep, name, fixed = TRUE)
    sample <- substr(name, 1L, idx - 1L)
    rest <- substr(name, idx + 2L, nchar(name))
    list(sample = sample, name = rest)
}


# THE `sample::name` shorthand, for every multi getter with a `name` or
# `values` argument (adr/0008). `"a::raw"` is `samples = "a", name = "raw"`:
# it narrows the multi's own output, and never addresses a child's own
# content. Every getter routes `name` through here; a getter that parses on
# its own is how the shorthand drifted to one getter before.
#
# - The prefix is a sample or a `@groups` name. Anything else errors rather
#   than being looked up as a literal name, since `::` is reserved in names
#   on a multi.
# - Several prefixed entries must share one name, so a read never returns a
#   mixed shape. Different names per sample are declared once on the
#   mapping's values axis.
# - A prefix that disagrees with `samples =` errors.
#
# @returns list(name =, samples =), `name` with the prefixes removed and
#   `samples` the selection the prefixes made (or `samples` as given).
#' @noRd
.gm_parse_name_samples <- function(gobject, name, samples = NULL,
    site = "giottoMulti") {
    if (is.null(name) || !is.character(name)) {
        return(list(name = name, samples = samples))
    }
    qualified <- grepl(.gm_id_sep, name, fixed = TRUE)
    if (!any(qualified)) return(list(name = name, samples = samples))
    if (!all(qualified)) {
        stop(sprintf(paste0("[%s] `name` mixes sample-qualified and plain ",
            "entries (%s). Qualify every entry, or none and pass ",
            "`samples =`."), site,
            paste(sprintf("'%s'", name), collapse = ", ")), call. = FALSE)
    }
    parsed <- lapply(name, .parse_sample_qualified_name)
    prefixes <- unique(vapply(parsed, `[[`, character(1L), "sample"))
    rest <- unique(vapply(parsed, `[[`, character(1L), "name"))

    known <- c(names(gobject@objects), names(gobject@groups))
    unknown <- setdiff(prefixes, known)
    if (length(unknown) > 0L) {
        stop(sprintf(paste0("[%s] no sample or group named %s. `::` in a ",
            "name on a giottoMulti separates a sample from a name (",
            "\"<sample>::<name>\"), so it cannot be part of a name. ",
            "Samples: %s"), site,
            paste(sprintf("'%s'", unknown), collapse = ", "),
            paste(names(gobject@objects), collapse = ", ")), call. = FALSE)
    }
    if (length(rest) > 1L) {
        stop(sprintf(paste0("[%s] sample-qualified names must share one ",
            "name (got %s): a read returns one item per call. Expression ",
            "matrices named differently per sample are declared once on ",
            "the mapping's values axis, e.g. gmultiMapping(mg, \"values\", ",
            "\"raw\") <- c(a = \"raw\", b = \"counts\")."), site,
            paste(sprintf("'%s'", name), collapse = ", ")), call. = FALSE)
    }

    if (!is.null(samples)) {
        asked <- .gm_resolve_samples(gobject, samples, site)
        by_prefix <- .gm_resolve_samples(gobject, prefixes, site)
        if (!setequal(asked, by_prefix)) {
            stop(sprintf(paste0("[%s] conflicting sample selection: ",
                "`samples = %s` vs name prefix %s"), site,
                paste(sprintf("'%s'", samples), collapse = ","),
                paste(sprintf("'%s::'", prefixes), collapse = ", ")),
                call. = FALSE)
        }
    }
    list(name = rest, samples = samples %||% prefixes)
}

# `::` is reserved in names on a multi (adr/0008): a name containing it would
# read as `sample::name`. The multi's setters refuse one.
#' @noRd
.gm_refuse_sep_name <- function(name, site) {
    if (is.null(name) || !is.character(name)) return(invisible(NULL))
    bad <- name[grepl(.gm_id_sep, name, fixed = TRUE)]
    if (length(bad) == 0L) return(invisible(NULL))
    stop(sprintf(paste0("[%s] name %s contains '%s', which is reserved on ",
        "a giottoMulti: it separates a sample from a name in a read ",
        "(\"<sample>::<name>\"). Choose a name without it."), site,
        paste(sprintf("'%s'", bad), collapse = ", "), .gm_id_sep),
        call. = FALSE)
}

# Slice a federated joint subobject to one or more samples. The joint
# subobject's cell-axis IDs follow the `sample::cell_id` convention
# (assembled in .gm_assemble_*); slicing matches any of the sample
# prefixes (OR semantics across the vector). Cell ID prefixes are
# preserved on output for global addressability.
#
# When `samples` is NULL, returns the input unchanged.
#' @noRd
.gm_slice_to_samples <- function(x, samples, gobject) {
    if (is.null(samples)) return(x)
    samples <- .gm_resolve_samples(gobject, samples, "gmulti getter")
    prefixes <- paste0(samples, .gm_id_sep)
    starts_any <- function(ids) {
        # OR across prefixes: TRUE for ids that start with any of them.
        out <- rep(FALSE, length(ids))
        for (p in prefixes) out <- out | startsWith(ids, p)
        out
    }

    if (inherits(x, "exprObj")) {
        keep <- starts_any(colnames(x[]))
        x[] <- x[][, keep, drop = FALSE]
        return(x)
    }
    if (inherits(x, "cellMetaObj") || inherits(x, "spatEnrObj")) {
        cell_ID <- NULL  # data.table NSE
        dt <- x[]
        x[] <- dt[starts_any(cell_ID)]
        return(x)
    }
    if (inherits(x, "featMetaObj")) {
        # Feature IDs aren't sample-namespaced (passthrough convention),
        # so featmeta is sample-uniform — slicing is a no-op here.
        return(x)
    }
    if (inherits(x, "dimObj")) {
        coords <- x@coordinates
        keep <- starts_any(rownames(coords))
        x@coordinates <- coords[keep, , drop = FALSE]
        return(x)
    }
    # Both hold their graph in @network keyed by global IDs, so one branch
    # serves them. A backed @network is a dataStore, not an igraph; pass it
    # through rather than erroring inside igraph.
    if (inherits(x, "nnNetObj") || inherits(x, "spatialNetworkObj")) {
        g <- x@network
        if (!inherits(g, "igraph")) return(x)
        vnames <- names(igraph::V(g))
        keep <- starts_any(vnames)
        x@network <- igraph::induced_subgraph(g, igraph::V(g)[keep])
        return(x)
    }
    x
}


# ---- joint assembly ---------------------------------------------------------

# Pad a matrix to a row (feature) universe, 0-filling missing rows.
# Supports base matrices and Matrix-package sparse/dense classes. An outer
# join's absent features read as a sparse 0; the measured_<sample> columns
# in feature metadata are what tell them from measured zeros.
#' @noRd
.gm_pad_matrix_rows <- function(mat, all_rows) {
    missing_rows <- setdiff(all_rows, rownames(mat))
    if (length(missing_rows) == 0L) {
        return(mat[all_rows, , drop = FALSE])
    }
    pad <- if (inherits(mat, "Matrix")) {
        Matrix::Matrix(0, nrow = length(missing_rows), ncol = ncol(mat),
            sparse = TRUE,
            dimnames = list(missing_rows, colnames(mat)))
    } else {
        matrix(0, nrow = length(missing_rows), ncol = ncol(mat),
            dimnames = list(missing_rows, colnames(mat)))
    }
    rbind(mat, pad)[all_rows, , drop = FALSE]
}

# A sample the mapping keys that cannot produce the requested content
# ("keyed but unsatisfiable"). Always an error: it is a mapping problem and
# is fixed in the mapping (adr/0010). `failures` is a character vector of
# per-sample descriptions.
#' @noRd
.gm_stop_unsatisfiable <- function(failures, site) {
    if (length(failures) == 0L) return(invisible(NULL))
    stop("[", site, "] sample(s) keyed in @mapping but unsatisfiable: ",
        paste(failures, collapse = "; "), ".\n",
        "Remedies: rename the child's content, point that sample's mapping ",
        "entry at the actual name (see ?gmultiMapping), or set it ",
        "NA_character_ to skip the sample deliberately.", call. = FALSE)
}

# The join recorded for a feature-type handle. Discovery seeds every handle,
# so a missing entry is a hand edit and reads as the seeded default.
#' @noRd
.gm_join_of <- function(gobject, ft_handle) {
    gobject@mapping$join[[ft_handle]] %||% "inner"
}

# The joined feature set from per-sample panels, under one join.
#' @noRd
.gm_join_features <- function(panels, join, ft_handle, site) {
    if (join == "outer") return(unique(unlist(panels, use.names = FALSE)))
    feats <- Reduce(intersect, panels)
    if (length(feats) == 0L) {
        stop(sprintf(paste0("[%s] feature type '%s': the samples' panels ",
            "share no features, so the inner join keeps none. Check that ",
            "they name features the same way, or record an outer join: ",
            "gmultiMapping(mg, \"join\", \"%s\") <- \"outer\"."),
            site, ft_handle, ft_handle), call. = FALSE)
    }
    feats
}

#' Assemble a joint expression matrix from children.
#'
#' Federation is driven by `@mapping`: the (spat_unit, feat_type) handles
#' resolve to per-sample child-level slot names via
#' `.gm_resolve_participation()`, and the expression name resolves through
#' the mapping's `values` axis — never by intersecting whatever names the
#' children happen to share (plan A2). Samples with an `NA` entry on any
#' involved axis are declared skips and do not contribute. A keyed sample
#' that cannot produce the matrix is an error.
#'
#' Differing feature panels follow the join `@mapping` records for the
#' feature type: `"inner"` keeps the shared features, `"outer"` all of them
#' with a sparse 0 where a sample has none (adr/0010).
#'
#' The assembled `exprObj`'s identity tags describe the federation, not
#' whichever child sorted first (plan Q5c): parent handles on `@spat_unit`
#' / `@feat_type`, the values handle on `@name`, and the parent spat_unit
#' handle on `@provenance` (the `prov(res) <- spatUnit(x)` convention, see
#' aggregate.R). The participation set and per-sample resolved names are
#' stamped on `@misc$gmulti` so a later read cannot silently mean a
#' different sample set.
#'
#' Called by `getExpression(giottoMulti, ...)` when `@expression` is empty.
#' This is the baseline view; integration tools (Harmony, scVI, etc.)
#' overwrite it via `setExpression(mg, joint)` once they've produced a
#' corrected matrix.
#' @noRd
.gm_assemble_expression <- function(gobject, spat_unit, feat_type, values) {
    site <- "gmulti getExpression"
    if (length(gobject@objects) == 0L) {
        stop("[", site, "] giottoMulti has no children to ",
            "assemble expression from", call. = FALSE)
    }

    part <- .gm_resolve_participation(gobject, spat_unit, feat_type)
    resolved <- part$samples
    if (length(resolved) == 0L) {
        stop(wrap_txt("No children participate in the requested
            (spat_unit, feat_type) federation. Check `gmultiMapping(mg)`
            or pass `spat_unit` / `feat_type` arguments that map to
            declared handles."), call. = FALSE)
    }

    # values: mapping lookup (plan A2 — replaces the `common[[1L]]` pick)
    v_res <- .gm_resolve_axis(gobject, "values", values)
    v_handle <- v_res$handle
    v_map <- v_res$map

    # participation on the values axis composes with the (su, ft) set;
    # NA-keyed samples are declared skips on either
    contributors <- intersect(names(resolved), names(v_map))
    if (length(contributors) == 0L) {
        stop(sprintf(paste0(
            "[%s] no sample participates in both the ",
            "(spat_unit, feat_type) federation (%s) and values handle ",
            "'%s' (%s)."), site,
            paste(names(resolved), collapse = ", "), v_handle,
            paste(names(v_map), collapse = ", ")), call. = FALSE)
    }

    per_child <- lapply(contributors, function(nm) {
        r <- resolved[[nm]]
        e <- tryCatch(getExpression(gobject@objects[[nm]],
            spat_unit = r$su, feat_type = r$ft,
            values = v_map[[nm]],
            output = "exprObj", set_defaults = FALSE),
            error = function(err) NULL)
        if (is.null(e)) {
            return(sprintf("%s (values = '%s', spat_unit = '%s', feat_type = '%s')",
                nm, v_map[[nm]], r$su, r$ft))
        }
        mat <- .gm_with_id_map(gobject, remapIDs(e, e[], namespace = nm))
        list(mat = mat, exprObj = e, name = nm)
    })
    names(per_child) <- contributors
    is_failure <- vapply(per_child, is.character, logical(1L))
    .gm_stop_unsatisfiable(unlist(per_child[is_failure]), site)

    join <- .gm_join_of(gobject, part$ft_handle)
    feats <- .gm_join_features(lapply(per_child, function(x) {
        rownames(x$mat)
    }), join, part$ft_handle, site)
    mats <- if (join == "outer") {
        lapply(per_child, function(x) .gm_pad_matrix_rows(x$mat, feats))
    } else {
        lapply(per_child, function(x) x$mat[feats, , drop = FALSE])
    }
    joint_mat <- do.call(cbind, mats)

    # First child's exprObj is the structural template only — the identity
    # tags are re-stamped with the federation handles below (plan Q5c).
    template <- per_child[[1L]]$exprObj
    template[] <- joint_mat
    spatUnit(template) <- part$su_handle
    # per-child origins are recorded in @mapping; provenance carries the
    # parent handle so the artifact stays self-consistent
    prov(template) <- part$su_handle
    featType(template) <- part$ft_handle
    objName(template) <- v_handle

    # participation stamp — bake which children built this artifact and
    # what each contributed (ADR 0006 shape: content that depends on the
    # participant set records that set at build time)
    misc <- template@misc %||% list()
    misc$gmulti <- list(
        participation = names(per_child),
        join = join,
        resolved = stats::setNames(lapply(names(per_child), function(nm) {
            list(su = resolved[[nm]]$su, ft = resolved[[nm]]$ft,
                values = unname(v_map[[nm]]))
        }), names(per_child))
    )
    template@misc <- misc
    template
}

#' Assemble joint cell metadata from children's per-child cell metadata.
#'
#' Pulls each child's cellMetaObj for the federated nesting, prefixes
#' cell_ID to globals (sample::id), and rbinds the union of columns, `NA`
#' where a sample lacks one (adr/0010).
#'
#' Identity tags carry the federation handles (plan Q5c), same as
#' expression assembly. `cellMetaObj` has no `@misc` slot, so the
#' participation stamp lives on the `list_ID` column — every row carries
#' its sample of origin.
#' @noRd
.gm_assemble_cell_metadata <- function(gobject, spat_unit, feat_type) {
    site <- "gmulti getCellMetadata"
    cell_ID <- list_ID <- NULL    # NSE

    part <- .gm_resolve_participation(gobject, spat_unit, feat_type)
    resolved <- part$samples

    per_child <- lapply(names(resolved), function(nm) {
        r <- resolved[[nm]]
        cm <- tryCatch(getCellMetadata(gobject@objects[[nm]],
            spat_unit = r$su, feat_type = r$ft,
            output = "cellMetaObj", set_defaults = FALSE),
            error = function(e) NULL)
        if (is.null(cm)) {
            return(sprintf("%s (spat_unit = '%s', feat_type = '%s')",
                nm, r$su, r$ft))
        }
        dt <- .gm_with_id_map(gobject, remapIDs(cm, cm[], namespace = nm))
        # Sample-origin tag — matches joinGiottoObjects' convention so
        # downstream tools (e.g. runGiottoHarmony's vars_use = "list_ID"
        # default) work out of the box on the assembled multi metadata.
        dt[, list_ID := nm]
        list(cm = cm, dt = dt)
    })
    names(per_child) <- names(resolved)
    is_failure <- vapply(per_child, is.character, logical(1L))
    .gm_stop_unsatisfiable(unlist(per_child[is_failure]), site)
    if (length(per_child) == 0L) {
        stop("[", site, "] no sample participates in the requested ",
            "nesting", call. = FALSE)
    }

    joint_dt <- data.table::rbindlist(lapply(per_child, function(x) x$dt),
        use.names = TRUE, fill = TRUE)

    template <- per_child[[1L]]$cm
    template[] <- joint_dt
    spatUnit(template) <- part$su_handle
    prov(template) <- part$su_handle
    featType(template) <- part$ft_handle
    template
}

#' Assemble joint feature metadata from children's per-child feat metadata.
#'
#' Parallel to .gm_assemble_cell_metadata. Feature IDs are passthrough
#' (no global namespacing). The features follow the expression join
#' recorded for the feature type, and columns are unioned with `NA`. Rows
#' for the same feature across samples keep the first sample's values.
#'
#' Under an outer join, one logical `measured_<sample>` column per
#' contributing sample records which features it measured, so "not
#' measured" stays distinguishable from zero expression without densifying
#' the matrix (adr/0010). An inner join adds none: every feature it keeps
#' was measured everywhere.
#' @noRd
.gm_assemble_feat_metadata <- function(gobject, spat_unit, feat_type) {
    site <- "gmulti getFeatureMetadata"
    feat_ID <- NULL # NSE

    part <- .gm_resolve_participation(gobject, spat_unit, feat_type)
    resolved <- part$samples

    per_child <- lapply(names(resolved), function(nm) {
        r <- resolved[[nm]]
        fm <- tryCatch(getFeatureMetadata(gobject@objects[[nm]],
            spat_unit = r$su, feat_type = r$ft,
            output = "featMetaObj", set_defaults = FALSE),
            error = function(e) NULL)
        if (is.null(fm)) {
            return(sprintf("%s (spat_unit = '%s', feat_type = '%s')",
                nm, r$su, r$ft))
        }
        list(fm = fm, dt = data.table::copy(fm[]))
    })
    names(per_child) <- names(resolved)
    is_failure <- vapply(per_child, is.character, logical(1L))
    .gm_stop_unsatisfiable(unlist(per_child[is_failure]), site)
    if (length(per_child) == 0L) {
        stop("[", site, "] no sample participates in the requested ",
            "nesting", call. = FALSE)
    }

    join <- .gm_join_of(gobject, part$ft_handle)
    panels <- lapply(per_child, function(x) x$dt$feat_ID)
    feats <- .gm_join_features(panels, join, part$ft_handle, site)
    joint_dt <- unique(data.table::rbindlist(lapply(per_child, function(x) {
        x$dt
    }), use.names = TRUE, fill = TRUE), by = "feat_ID")
    joint_dt <- joint_dt[match(feats, feat_ID)]
    if (join == "outer") {
        for (nm in names(panels)) {
            data.table::set(joint_dt, j = paste0("measured_", nm),
                value = joint_dt$feat_ID %in% panels[[nm]])
        }
    }

    template <- per_child[[1L]]$fm
    template[] <- joint_dt
    spatUnit(template) <- part$su_handle
    prov(template) <- part$su_handle
    featType(template) <- part$ft_handle
    template
}


# MULTI-SPECIFIC ACCESSORS ####

# mapping accessor — declares child-level federation per axis ####

#' @title gmulti federation mapping accessor
#' @name gmultiMapping
#' @description
#' Get or set the `@mapping` slot: declares which child-level spat_units,
#' feat_types and expression names (`values`) federate up to gmulti-level
#' handles, with per-child name reconciliation, and how each feature type
#' joins differing feature panels (`join`).
#'
#' The mapping is the only way sample content becomes joint content. A
#' handle it does not declare is an error on read, unless the multi already
#' stores joint content under it.
#'
#' Auto-discovered at construction: `spat_unit` / `feat_type` get the
#' symmetric trivial mapping (handle == child-level name), `values` is
#' seeded to the ingest convention `"raw"`, and every feature type's join
#' to `"inner"`. Every `spat_unit`, `feat_type` and `values` entry keys
#' **every** sample; `NA_character_` is the deliberate-skip sentinel ("this
#' sample does not contribute to this handle"). A keyed sample whose child
#' cannot satisfy the entry is an error at read time, naming the sample.
#'
#' Several values handles may be mapped. Child-level normalized or scaled
#' matrices are not seeded and are not meant to be federated: each was
#' normalized in its own sample's expression space. Normalize on the multi
#' from the joint `raw` instead; the result is stored on the multi.
#'
#' @section Joins:
#' `join` is a named character vector, one entry per feature-type handle:
#' `"inner"` keeps the features every contributing sample measured, and
#' `"outer"` keeps all of them, with a sparse 0 where a sample did not
#' measure a feature and a logical `measured_<sample>` column per sample in
#' joint feature metadata so that absence can be told from zero expression.
#' Identical panels give the same result under either join. Construction
#' and every mapping edit report differing panels with a message, and warn
#' when under half the features are shared. Joint cell metadata always
#' takes the union of the samples' columns, filled with `NA`.
#'
#' The setter has three forms:
#'
#' * Full replacement: `gmultiMapping(mg) <- list(spat_unit = ..., feat_type = ..., values = ...)`
#' * Whole-axis replacement: `gmultiMapping(mg, "spat_unit") <- list(cell = ..., nucleus = ...)`
#' * Single-entry replacement: `gmultiMapping(mg, "values", "raw") <- c(B191 = "raw", B215 = "counts")`,
#'   or for a join, `gmultiMapping(mg, "join", "rna") <- "outer"`
#'
#' Setting a single-entry vector to `NULL` removes that entry. Assigning
#' the top-level mapping to `NULL` triggers fresh auto-discovery from the
#' current child population. A feature-type handle without a join is given
#' `"inner"`.
#'
#' All setter forms validate the resulting mapping and invalidate joint
#' slot state per affected universe — joint state for unrelated universes
#' survives untouched. Changing a feature type's join drops that feature
#' type's joint content. **Expansion is blocked once a universe is
#' materialized**: joint content was built from a specific participation
#' set, so widening the declaration afterwards would leave content that
#' omits a sample the declaration now claims. Opting a sample in is
#' explicit — drop the joint content for that universe, then re-declare.
#'
#' @param x a `giottoMulti`
#' @param which one of `"spat_unit"`, `"feat_type"`, `"values"` or `"join"`
#'   to narrow the return / target; default `NULL` returns or replaces the
#'   full mapping list
#' @param handle a single gmulti-level handle name (e.g. `"cell"`) under
#'   the chosen axis; used only by the single-entry setter
#' @param value depends on the setter form: full mapping list,
#'   axis-shaped list (a named character vector for `"join"`), single
#'   per-sample-named char vector (one string for `"join"`), or `NULL`
#' @param ... see `which` and `handle`
#' @returns the requested mapping (full list or one axis)
#' @export
setGeneric("gmultiMapping",
    function(x, ...) standardGeneric("gmultiMapping"))

#' @rdname gmultiMapping
#' @export
setMethod("gmultiMapping", "giottoMulti",
    function(x, which = NULL, ...) {
        if (is.null(which)) return(x@mapping)
        which <- match.arg(which, c(.gm_mapping_axes, "join"))
        x@mapping[[which]]
    }
)

#' @rdname gmultiMapping
#' @export
setGeneric("gmultiMapping<-",
    function(x, ..., value) standardGeneric("gmultiMapping<-"))

#' @rdname gmultiMapping
#' @export
setMethod("gmultiMapping<-", "giottoMulti",
    function(x, ..., value) {
        dots <- list(...)
        # Accept positional or named (which, handle). R's setter dispatch
        # reserves the trailing position for `value` — extra positional
        # args bind in order.
        which <- dots[["which"]] %||%
            (if (length(dots) >= 1L) dots[[1L]] else NULL)
        handle <- dots[["handle"]] %||%
            (if (length(dots) >= 2L) dots[[2L]] else NULL)

        old_mapping <- x@mapping

        if (is.null(which) && is.null(handle)) {
            # Full replacement.
            if (is.null(value)) {
                x@mapping <- .gm_discover_mapping(x@objects)
                .gm_profile_panels(x)
                return(.gm_sync_cell_idmap(.gm_seed_active_defaults(
                    .gm_invalidate_joint_for_mapping_change(x, old = NULL))))
            }
            checkmate::assert_list(value, names = "unique",
                .var.name = "mapping")
            new_mapping <- .gm_validate_mapping(value, x@objects)
            .gm_assert_no_participation_expansion(x, old_mapping, new_mapping)
            x@mapping <- new_mapping
            .gm_profile_panels(x, old_mapping)
            return(.gm_sync_cell_idmap(.gm_seed_active_defaults(
                .gm_invalidate_joint_for_mapping_change(x, old = old_mapping))))
        }

        # Axis-scoped or entry-scoped replacement: build the candidate
        # full mapping then route through the same validate + block +
        # invalidate path so the universe-scoped logic is identical.
        which <- match.arg(which, c(.gm_mapping_axes, "join"))
        candidate <- old_mapping
        if (is.null(candidate$values)) candidate$values <- list()
        if (is.null(candidate$join)) candidate$join <- character()

        if (which == "join") {
            if (is.null(handle)) {
                candidate$join <- value %||% character()
            } else {
                checkmate::assert_string(handle)
                # NULL drops the recorded join, which reseeds as "inner"
                candidate$join <- candidate$join[names(candidate$join) !=
                    handle]
                if (!is.null(value)) {
                    checkmate::assert_string(value, .var.name = "value")
                    candidate$join <- c(candidate$join,
                        stats::setNames(value, handle))
                }
            }
        } else if (is.null(handle)) {
            # Whole-axis replacement. NULL drops the axis entirely.
            if (is.null(value)) {
                candidate[[which]] <- list()
            } else {
                checkmate::assert_list(value,
                    .var.name = sprintf("mapping$%s", which))
                candidate[[which]] <- value
            }
        } else {
            # Single-entry replacement. NULL drops that entry.
            checkmate::assert_string(handle)
            candidate[[which]][[handle]] <- value
        }
        # a feature type added here is seeded "inner"; one removed takes
        # its join with it
        if (which == "feat_type") candidate <- .gm_seed_joins(candidate)

        new_mapping <- .gm_validate_mapping(candidate, x@objects)
        .gm_assert_no_participation_expansion(x, old_mapping, new_mapping)
        x@mapping <- new_mapping
        .gm_profile_panels(x, old_mapping)
        # the default is derived from the mapping, so re-check it here too
        .gm_sync_cell_idmap(.gm_seed_active_defaults(
            .gm_invalidate_joint_for_mapping_change(x, old = old_mapping)))
    }
)

# Validate a candidate @mapping against the current child population.
# - Must be a list with `spat_unit`, `feat_type` and `values` named
#   entries (each a list of named char vectors), and `join`.
# - Every entry is character; NA_character_ is the only skip.
# - Every entry must key every sample in @objects.
# - Non-NA per-sample child names must exist on the named child for the
#   relevant axis (cell_ID keys / feat_ID keys / expression names).
# - `join` names exactly the feature-type handles, each "inner" or "outer".
# - Declaring a per-gene-standardized matrix (e.g. "scaled") for
#   federation warns: each child was standardized to its own gene
#   statistics, so the joint concat is not comparable across samples.
#   The user is explicitly asking for it, which is the right place for
#   the friction (plan Q5).
# Errors clearly on invalid input rather than silently passing through.
#' @noRd
.gm_validate_mapping <- function(value, objects) {
    checkmate::assert_list(value, names = "unique", .var.name = "mapping")
    if (!all(.gm_mapping_axes %in% names(value))) {
        stop("[gmultiMapping<-] value must have `spat_unit`, `feat_type` ",
            "and `values` named entries (each a list of per-sample char ",
            "vectors)", call. = FALSE)
    }
    extra <- setdiff(names(value), c(.gm_mapping_axes, "join"))
    if (length(extra) > 0L) {
        stop("[gmultiMapping<-] unknown mapping entries: ",
            paste(extra, collapse = ", "), call. = FALSE)
    }
    sample_names <- names(objects)
    validate_axis <- function(axis_list, axis) {
        if (!is.list(axis_list) || (length(axis_list) > 0L &&
            is.null(names(axis_list)))) {
            stop(sprintf(paste0("[gmultiMapping<-] mapping$%s must be a ",
                "list of entries named by handle"), axis), call. = FALSE)
        }
        .gm_refuse_sep_name(names(axis_list), "gmultiMapping<-")
        for (handle in names(axis_list)) {
            entry <- axis_list[[handle]]
            if (!is.character(entry)) {
                stop(sprintf(paste0(
                    "[gmultiMapping<-] %s[['%s']] must be a character ",
                    "vector named by sample, not %s; use NA_character_ for ",
                    "a sample that does not contribute"),
                    axis, handle, class(entry)[[1L]]), call. = FALSE)
            }
            checkmate::assert_character(entry, names = "unique",
                .var.name = sprintf("mapping$%s$%s", axis, handle))
            bad_s <- setdiff(names(entry), sample_names)
            if (length(bad_s) > 0L) {
                stop(sprintf(
                    "[gmultiMapping<-] %s[['%s']] references unknown sample(s): %s",
                    axis, handle, paste(bad_s, collapse = ", ")),
                    call. = FALSE)
            }
            missing_s <- setdiff(sample_names, names(entry))
            if (length(missing_s) > 0L) {
                stop(sprintf(paste0(
                    "[gmultiMapping<-] %s[['%s']] does not key sample(s): ",
                    "%s. Every entry keys every sample; use NA_character_ ",
                    "for a deliberate skip."),
                    axis, handle, paste(missing_s, collapse = ", ")),
                    call. = FALSE)
            }
            for (s in names(entry)) {
                if (is.na(entry[[s]])) next   # deliberate-skip sentinel
                child_keys <- .gm_child_axis_names(objects[[s]], axis)
                if (!entry[[s]] %in% child_keys) {
                    stop(sprintf(paste0(
                        "[gmultiMapping<-] %s[['%s']][['%s']] = '%s' not ",
                        "present on that child (have: %s)"),
                        axis, handle, s, entry[[s]],
                        paste(child_keys, collapse = ", ")),
                        call. = FALSE)
                }
            }
            if (axis == "values" &&
                any(!is.na(entry) & entry == "scaled")) {
                warning(sprintf(paste0(
                    "[gmultiMapping<-] values[['%s']] federates 'scaled' ",
                    "matrices. Per-gene standardization used each child's ",
                    "own gene statistics, so the joint matrix is not ",
                    "comparable across samples. Make sure this is intended."),
                    handle), call. = FALSE)
            }
        }
    }
    for (axis in .gm_mapping_axes) validate_axis(value[[axis]], axis)

    join <- value$join %||% character()
    if (!is.character(join) || (length(join) > 0L && (is.null(names(join)) ||
        anyNA(join) || !all(join %in% c("inner", "outer"))))) {
        stop("[gmultiMapping<-] join must be a character vector named by ",
            "feature-type handle, each \"inner\" or \"outer\"",
            call. = FALSE)
    }
    fts <- names(value$feat_type)
    unknown <- setdiff(names(join), fts)
    if (length(unknown) > 0L) {
        stop(sprintf(paste0("[gmultiMapping<-] join names feature type(s) ",
            "not declared in the mapping: %s (declared: %s)"),
            paste(unknown, collapse = ", "), paste(fts, collapse = ", ")),
            call. = FALSE)
    }
    value$join <- join[fts[fts %in% names(join)]]
    .gm_seed_joins(value)[c(.gm_mapping_axes, "join")]
}

# Block-on-expansion (plan Q1): a handle's participation set cannot be
# expanded once that universe has been materialized at the parent —
# existing joint content was built from a specific participation set, and
# silently widening the declaration afterwards leaves content that omits a
# sample the declaration now claims. Opting a sample in is explicit: drop
# the joint content for that universe, then re-declare.
#' @noRd
.gm_assert_no_participation_expansion <- function(x, old, new) {
    for (axis in c("spat_unit", "feat_type", "values")) {
        old_axis <- old[[axis]] %||% list()
        new_axis <- new[[axis]] %||% list()
        for (handle in names(new_axis)) {
            old_entry <- old_axis[[handle]]
            new_entry <- new_axis[[handle]]
            old_p <- names(old_entry)[!is.na(old_entry)]
            new_p <- names(new_entry)[!is.na(new_entry)]
            added <- setdiff(new_p, old_p)
            if (length(added) == 0L) next
            if (.gm_universe_materialized(x, axis, handle)) {
                stop(sprintf(paste0(
                    "[gmultiMapping<-] cannot expand participation for %s ",
                    "handle '%s' (adding: %s) -- joint content for that ",
                    "universe is already materialized and does not cover ",
                    "the added sample(s).\nDrop the joint content for ",
                    "'%s' first, then re-declare."),
                    axis, handle, paste(added, collapse = ", "), handle),
                    call. = FALSE)
            }
        }
    }
    invisible(NULL)
}

# Invalidate joint-slot state for any universe whose mapping changed.
# Conservative: when `old` is NULL (NULL-assigned reset), drop all joint
# state; when `old` is provided, drop only the universes whose per-sample
# vector changed. Slot nestings differ and are handled per-slot:
# cell_metadata / feat_metadata / spatial_enrichment / nn_network are
# spat_unit -> feat_type; expression adds a values level;
# dimension_reduction is approach -> spat_unit -> feat_type -> ... .
#' @noRd
.gm_invalidate_joint_for_mapping_change <- function(x, old = NULL) {
    if (is.null(old)) {
        # full reset
        x@expression <- NULL
        x@cell_metadata <- NULL
        x@feat_metadata <- NULL
        x@dimension_reduction <- NULL
        x@nn_network <- NULL
        x@spatial_enrichment <- NULL
        x@spatial_network <- NULL
        return(x)
    }
    new <- x@mapping
    su_changed <- .gm_axis_changed_keys(old$spat_unit, new$spat_unit)
    # a feature type whose join changed is a different joint feature set
    # (adr/0010)
    ft_changed <- union(.gm_axis_changed_keys(old$feat_type, new$feat_type),
        .gm_axis_changed_keys(as.list(old$join), as.list(new$join)))
    v_changed <- .gm_axis_changed_keys(old$values, new$values)

    drop_keys <- function(sl, keys) {
        if (is.null(sl)) return(NULL)
        sl[!names(sl) %in% keys]
    }
    drop_lvl2 <- function(sl, keys) {
        if (is.null(sl)) return(NULL)
        lapply(sl, function(l) {
            if (!is.list(l)) return(l)
            l[!names(l) %in% keys]
        })
    }

    # su -> ft nested slots
    x@cell_metadata <- drop_lvl2(drop_keys(x@cell_metadata, su_changed),
        ft_changed)
    x@feat_metadata <- drop_lvl2(drop_keys(x@feat_metadata, su_changed),
        ft_changed)
    x@spatial_enrichment <- drop_lvl2(
        drop_keys(x@spatial_enrichment, su_changed), ft_changed)
    x@nn_network <- drop_lvl2(drop_keys(x@nn_network, su_changed),
        ft_changed)

    # expression: su -> ft -> values
    ex <- drop_lvl2(drop_keys(x@expression, su_changed), ft_changed)
    if (!is.null(ex) && length(v_changed) > 0L) {
        ex <- lapply(ex, function(by_su) {
            lapply(by_su, function(by_ft) {
                by_ft[!names(by_ft) %in% v_changed]
            })
        })
    }
    x@expression <- ex

    # spatial_network: su -> name. No feat_type level, matching giotto's.
    x@spatial_network <- drop_keys(x@spatial_network, su_changed)

    # dimension_reduction: approach -> su -> ft -> method -> name
    if (!is.null(x@dimension_reduction)) {
        x@dimension_reduction <- lapply(x@dimension_reduction,
            function(by_appr) {
                drop_lvl2(drop_keys(by_appr, su_changed), ft_changed)
            })
    }
    x
}

# Return the set of top-level keys whose per-sample vector differs (or
# entries that were added or removed).
#' @noRd
.gm_axis_changed_keys <- function(old_axis, new_axis) {
    old_axis <- old_axis %||% list()
    new_axis <- new_axis %||% list()
    keys <- union(names(old_axis), names(new_axis))
    changed <- vapply(keys, function(k) {
        !identical(old_axis[[k]], new_axis[[k]])
    }, logical(1L))
    keys[changed]
}


# groups accessor — one name for several samples ####

#' @title gmulti sample group accessor
#' @name gmultiGroup
#' @description
#' Get or set the `@groups` slot: registers a name that refers to several
#' samples at once. A group name is usable **anywhere a sample name is** —
#' `samples =`, `object =`, every getter — so registering one adds no new
#' parameter to any signature.
#'
#' ```r
#' gmultiGroup(mg, "tumor_pair") <- c("B191", "B215")
#' getCellMetadata(mg, samples = "tumor_pair")
#' spatPlot2D(mg, samples = "tumor_pair")
#' ```
#'
#' Groups may name other groups; membership is resolved recursively at use
#' time, deduplicated with [unique()] in first-appearance order, so
#' overlapping groups never read a child twice. Assigning `NULL` drops a
#' group.
#'
#' @section Late binding:
#' A group stores the names it was given, not the samples they resolved to
#' at the time. Membership is expanded when the group is *used*, so a group
#' keeps tracking the child population as it changes. The same reason
#' filter predicates resolve against current metadata rather than against
#' a snapshot.
#'
#' The consequence is that a group naming a child that has since been
#' removed is an error at use time, not at removal time — `@groups` is
#' deliberately not pruned by `[`. Renaming a child *does* rewrite group
#' members, because a rename has one correct rewrite and a removal has
#' none.
#'
#' @section Collisions:
#' A group and a child may not share a name, and the clash is rejected at
#' registration from whichever side arrives second — `gmultiGroup<-` refuses
#' a name already held by a child, and `[[<-` / `names<-` refuse a child
#' name already held by a group. Resolution therefore never has to break a
#' tie, which is the point: a tie-break rule would make the answer depend
#' on registration order.
#'
#' @param x a `giottoMulti`
#' @param group `character(1)`. Group name.
#' @param value `character` of member names (samples or other groups), or
#'   `NULL` to drop the group. May be named, in which case the **names**
#'   are the members and the values are per-child content handles, matching
#'   the shape of a `@mapping` entry.
#' @param ... additional arguments, currently unused
#' @returns `gmultiGroup()` the member vector, or `NULL` if unregistered;
#'   `gmultiGroups()` the registered group names
#' @examples
#' \dontrun{
#' gmultiGroup(mg, "tumor_pair") <- c("B191", "B215")
#' gmultiGroup(mg, "all_tumor") <- c("tumor_pair", "B651")  # nested
#' gmultiGroups(mg)
#' gmultiGroup(mg, "tumor_pair") <- NULL
#' }
#' @export
setGeneric("gmultiGroup",
    function(x, group, ...) standardGeneric("gmultiGroup"))

#' @rdname gmultiGroup
#' @export
setMethod("gmultiGroup", signature(x = "giottoMulti"),
    function(x, group, ...) {
        checkmate::assert_string(group, .var.name = "group")
        x@groups[[group]]
    }
)

#' @rdname gmultiGroup
#' @export
setGeneric("gmultiGroup<-",
    function(x, group, ..., value) standardGeneric("gmultiGroup<-"))

#' @rdname gmultiGroup
#' @export
setMethod("gmultiGroup<-", signature(x = "giottoMulti"),
    function(x, group, ..., value) {
        checkmate::assert_string(group, .var.name = "group")
        if (is.null(value)) {
            x@groups[[group]] <- NULL
            return(x)
        }
        # a group name is a `group::name` prefix in reads
        .gm_refuse_sep_name(group, "gmultiGroup<-")
        checkmate::assert_character(value, min.len = 1L, any.missing = FALSE,
            .var.name = "value")

        # Collision, arriving from the group side. The child side of the
        # same rule lives in `[[<-` and `names<-`.
        if (group %in% names(x@objects)) {
            stop("[gmultiGroup<-] '", group, "' is already a child of this ",
                "giottoMulti. A group and a sample cannot share a name -- ",
                "resolution would have to break the tie, and the winner ",
                "would depend on which was registered first.", call. = FALSE)
        }

        # Self-reference is the one cycle cheap enough to catch here. Longer
        # cycles need the whole graph, so `.gm_expand_groups()` guards them
        # at resolution -- a group may legitimately name one that does not
        # exist yet, so registration cannot demand a complete graph.
        if (group %in% .gm_group_members(value)) {
            stop("[gmultiGroup<-] '", group, "' cannot name itself",
                call. = FALSE)
        }

        x@groups[[group]] <- value
        x
    }
)

#' @rdname gmultiGroup
#' @export
setGeneric("gmultiGroups", function(x, ...) standardGeneric("gmultiGroups"))

#' @rdname gmultiGroup
#' @export
setMethod("gmultiGroups", signature(x = "giottoMulti"),
    function(x, ...) names(x@groups) %||% character())

# The members of a group entry. An unnamed vector is pure membership; a
# named one carries per-child content handles, so the *names* are the
# members. Same shape rule as a `@mapping` entry.
#' @noRd
.gm_group_members <- function(entry) {
    if (is.null(entry)) return(character())
    names(entry) %||% unname(entry)
}

# Rewrite the member names of one group entry through a rename map,
# preserving whichever of the two shapes it is in.
#' @noRd
.gm_rename_group_members <- function(entry, old_to_new) {
    if (is.null(entry) || length(entry) == 0L) return(entry)
    if (is.null(names(entry))) {
        hit <- match(unname(entry), names(old_to_new))
        entry[!is.na(hit)] <- old_to_new[hit[!is.na(hit)]]
        return(entry)
    }
    hit <- match(names(entry), names(old_to_new))
    names(entry)[!is.na(hit)] <- old_to_new[hit[!is.na(hit)]]
    entry
}

# Expand any group names in `names` to their member samples, recursively.
#
# Three guards the naive form does not have, each one a way for this to look
# like it worked:
#
#   * cycles terminate. `seen` tracks already-expanded GROUP names, not
#     output names -- deduping the output instead lets `A = "B"`, `B = "A"`
#     re-expand forever, because the output converges while the worklist
#     does not.
#   * first-appearance order survives, and `unique()` runs once at the end,
#     so overlapping groups do not read a child twice.
#   * expanding to nothing is an error. An empty group resolves to an empty
#     sample set, which every downstream caller reads as "no narrowing" --
#     the same silent-no-op shape as the stage-2 `subset(giottoMulti)` bug.
#
# Names that are not groups pass through untouched; whether they are valid
# children is the caller's check, made after expansion so the error can
# name what the user actually typed.
#' @noRd
.gm_expand_groups <- function(x, names_in) {
    groups <- x@groups
    if (length(groups) == 0L) return(names_in)

    out <- character()
    seen <- character()
    worklist <- names_in
    while (length(worklist) > 0L) {
        nm <- worklist[[1L]]
        worklist <- worklist[-1L]
        if (!nm %in% names(groups)) {
            out <- c(out, nm)
            next
        }
        if (nm %in% seen) next
        seen <- c(seen, nm)
        worklist <- c(.gm_group_members(groups[[nm]]), worklist)
    }

    out <- unique(out)
    if (length(out) == 0L) {
        stop("[giottoMulti] ",
            paste(sprintf("'%s'", names_in), collapse = ", "),
            " expanded to no samples. A group that resolves to nothing ",
            "reads downstream as 'no narrowing', which is not what an ",
            "explicit selection means.", call. = FALSE)
    }
    out
}

# THE place a `samples =` value becomes a set of child names.
#
# Every `samples =` formal routes through here, which is the point: group
# expansion has to happen before the names are checked against @objects, and
# a site that validates on its own would reject a perfectly good group name
# before expansion ever ran. Before this existed the check was copied at four
# sites with four error strings, and only one of them was reachable by the
# path groups needed.
#
# `NULL` means "no selection" and is returned untouched -- callers read it as
# "all samples", and turning it into `names(x@objects)` here would erase the
# difference between asking for everything and not asking.
#
# Reaching for this from a function that WRITES into a slot is the tempting
# edit that adr/0006 forbids: an artifact generator takes no sample selector,
# because nothing downstream can recover which rows a selector admitted. Its
# job size comes from the space. Readers are what this helper is for.
#' @noRd
.gm_resolve_samples <- function(x, samples, site = "giottoMulti",
    what = "sample") {
    if (is.null(samples)) return(NULL)
    checkmate::assert_character(samples, min.len = 1L, any.missing = FALSE,
        .var.name = "samples")

    resolved <- .gm_expand_groups(x, samples)
    bad <- setdiff(resolved, names(x@objects))
    if (length(bad) == 0L) return(resolved)

    # Split the blame: a bad name the user typed is a typo, one that only
    # appeared after expansion is a group holding a member that has since
    # left. They need different fixes, so they get different messages.
    typed <- intersect(bad, samples)
    via_group <- setdiff(bad, samples)
    # No group involved: `bad` is entirely what the user typed.
    msg <- sprintf("[%s] unknown %s(s): %s not in @objects. Available: %s",
        site, what, paste(sprintf("'%s'", typed), collapse = ", "),
        paste(names(x@objects), collapse = ", "))
    if (length(via_group) > 0L) {
        holders <- Filter(function(g) {
            any(via_group %in% .gm_group_members(x@groups[[g]]))
        }, names(x@groups))
        msg <- sprintf(paste0(
            "[%s] group(s) %s name %s(s) %s not in @objects. ",
            "Groups are not pruned when a child is removed -- re-register ",
            "with gmultiGroup(). Available: %s"), site,
            paste(sprintf("'%s'", holders), collapse = ", "), what,
            paste(sprintf("'%s'", via_group), collapse = ", "),
            paste(names(x@objects), collapse = ", "))
        if (length(typed) > 0L) {
            msg <- paste0(msg, "\nAlso unknown: ",
                paste(sprintf("'%s'", typed), collapse = ", "))
        }
    }
    stop(msg, call. = FALSE)
}


# SHARED-DOMAIN OVERRIDES ON giottoMulti ####

#' @rdname getExpression
#' @param samples (giottoMulti) character vector of sample names to slice
#'   the joint result to; `NULL` (default) returns all participants
#' @details
#' On a `giottoMulti`, a matrix not stored on the multi is assembled from the
#' samples through [gmultiMapping()]: a sample mapped to the requested
#' matrix that cannot produce it is an error, and differing feature panels
#' are joined as the mapping records for that feature type. An inner join
#' keeps the shared features; an outer join keeps all of them, with a sparse
#' 0 where a sample did not measure a feature and `measured_<sample>`
#' columns in the feature metadata to tell the two apart.
#' @export
setMethod("getExpression", "giottoMulti",
    function(gobject, spat_unit = NULL, feat_type = NULL, name = NULL,
             values = NULL, output = c("exprObj", "matrix"),
             set_defaults = TRUE, samples = NULL, view = NULL) {
        output <- match.arg(output, choices = c("exprObj", "matrix"))

        # `values` is the back-compat alias for `name` — same contract as
        # the gAny method.
        if (!is.null(values)) {
            if (!is.null(name) && !identical(name, values)) {
                stop("[gmulti getExpression] 'name' and 'values' both ",
                    "supplied but differ. Use one -- 'name' is preferred.",
                    call. = FALSE)
            }
            name <- values
        }

        # "sample::name" is `samples =` (adr/0008)
        p <- .gm_parse_name_samples(gobject, name, samples,
            "gmulti getExpression")
        name <- p$name
        samples <- p$samples

        # Expand groups and error on unknown samples up front (participation
        # is checked after assembly, but a typo should not read as
        # non-participation). Expansion has to happen here rather than at the
        # participation check, which compares against the mapping's
        # participant list and would see a group name as a non-participant.
        samples <- .gm_resolve_samples(gobject, samples,
            "gmulti getExpression")
        # A view resolves once at the parent into globals; its sample step
        # also narrows the sample scope.
        vw <- .gm_resolve_view_arg(gobject, view, spat_unit = spat_unit,
            feat_type = feat_type)
        samples <- .gm_view_samples(gobject, samples, vw)

        # Capture before default resolution so the assembly path can tell
        # user-supplied from defaulted (children may have different
        # layouts; assembly resolves per-child through @mapping).
        nospec_unit <- is.null(spat_unit)
        nospec_feat <- is.null(feat_type)

        # Defaults come from @mapping and the multi's instructions
        if (isTRUE(set_defaults)) {
            spat_unit <- spat_unit %||% .gm_default_handle(gobject,
                "spat_unit")
            feat_type <- feat_type %||% .gm_default_handle(gobject,
                "feat_type")
        }

        # Stored joint content is read first, so a matrix computed on the
        # multi is found whether or not the mapping declares its name. The
        # default name comes from the mapping's values axis, never from
        # whatever the slot happens to hold first.
        joint_avail <- if (!is.null(spat_unit) && !is.null(feat_type)) {
            names(gobject@expression[[spat_unit]][[feat_type]])
        } else {
            character()
        }
        target_values <- name %||% .gm_default_handle(gobject, "values")
        if (target_values %in% joint_avail) {
            e <- callNextMethod(gobject, name = target_values,
                spat_unit = spat_unit, feat_type = feat_type,
                output = "exprObj", set_defaults = FALSE)
            # Safety filter — joint slot can drift relative to @cell_ID /
            # @feat_ID when filterGiotto / subsetGiotto narrow without
            # cascading through the joint cache. Cheap re-filter keeps
            # the slot honest.
            e <- .gm_apply_view(e, gobject, cells = vw$cells)
            e <- .gm_slice_to_samples(e, samples, gobject)
            if (output == "matrix") return(e[])
            return(e)
        }

        # Joint slot empty — assemble from children via @mapping, prefix
        # to globals. Integration output overrides assembly via
        # setExpression(mg, ...) — that's the materialization entry point.
        e <- .gm_assemble_expression(gobject,
            spat_unit = if (nospec_unit) NULL else spat_unit,
            feat_type = if (nospec_feat) NULL else feat_type,
            values = name)

        # `samples =` must name participants — a declared skip (NA) is not
        # silently an empty column set
        if (!is.null(samples)) {
            participation <- e@misc$gmulti$participation
            nonpart <- setdiff(samples, participation)
            if (length(nonpart) > 0L) {
                stop(sprintf(paste0(
                    "[gmulti getExpression] sample(s) %s do not participate ",
                    "in this universe (participants: %s). Check ",
                    "gmultiMapping(mg)."),
                    paste(sprintf("'%s'", nonpart), collapse = ", "),
                    paste(participation, collapse = ", ")),
                    call. = FALSE)
            }
        }

        e <- .gm_apply_view(e, gobject, cells = vw$cells)
        e <- .gm_slice_to_samples(e, samples, gobject)
        if (output == "matrix") return(e[])
        e
    }
)

#' @rdname getCellMetadata
#' @param samples (giottoMulti) character vector of sample names to slice
#'   the joint result to; `NULL` (default) returns all participants
#' @details
#' On a `giottoMulti`, metadata not stored on the multi is assembled from
#' the samples through [gmultiMapping()], with the union of their columns
#' and `NA` where a sample lacks one.
#' @export
setMethod("getCellMetadata", "giottoMulti", function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    output = c("cellMetaObj", "data.table"),
    copy_obj = TRUE,
    set_defaults = TRUE,
    samples = NULL,
    view = NULL) {
    output <- match.arg(output, choices = c("cellMetaObj", "data.table"))
    vw <- .gm_resolve_view_arg(gobject, view, spat_unit = spat_unit,
        feat_type = feat_type)
    samples <- .gm_view_samples(gobject, samples, vw)
    nospec_unit <- is.null(spat_unit)
    nospec_feat <- is.null(feat_type)
    if (isTRUE(set_defaults)) {
        spat_unit <- spat_unit %||% .gm_default_handle(gobject, "spat_unit")
        feat_type <- feat_type %||% .gm_default_handle(gobject, "feat_type")
    }

    # Joint slot populated? Defer to gAny, then safety-filter through
    # .gm_apply_view — the slot can drift relative to @cell_ID when
    # filterGiotto / subsetGiotto narrow without re-trimming the joint
    # cache.
    joint <- if (!is.null(spat_unit) && !is.null(feat_type)) {
        gobject@cell_metadata[[spat_unit]][[feat_type]]
    } else {
        NULL
    }
    if (inherits(joint, "cellMetaObj")) {
        cm <- callNextMethod(gobject,
            spat_unit = spat_unit, feat_type = feat_type,
            output = "cellMetaObj", copy_obj = copy_obj,
            set_defaults = FALSE)
        cm <- .gm_apply_view(cm, gobject, cells = vw$cells)
        cm <- .gm_slice_to_samples(cm, samples, gobject)
        if (output == "data.table") return(cm[])
        return(cm)
    }

    # Empty — assemble from children via @mapping. setCellMetadata(mg, ...)
    # is the materialization entry point.
    cm <- .gm_assemble_cell_metadata(gobject,
        spat_unit = if (nospec_unit) NULL else spat_unit,
        feat_type = if (nospec_feat) NULL else feat_type)
    cm <- .gm_apply_view(cm, gobject, cells = vw$cells)
    cm <- .gm_slice_to_samples(cm, samples, gobject)
    if (output == "data.table") return(cm[])
    cm
})

#' @rdname getFeatureMetadata
#' @param samples (giottoMulti) accepted for API symmetry; feature IDs are
#'   not sample-namespaced, so this only validates the names
#' @details
#' On a `giottoMulti`, feature metadata not stored on the multi is assembled
#' from the samples through [gmultiMapping()]. Its features follow the
#' feature type's recorded join, as the expression does; under an outer
#' join it gains a logical `measured_<sample>` column per sample, so a
#' feature a sample did not measure can be told from zero expression.
#' @export
setMethod("getFeatureMetadata", "giottoMulti", function(gobject,
    spat_unit = NULL,
    feat_type = NULL,
    output = c("featMetaObj", "data.table"),
    copy_obj = TRUE,
    set_defaults = TRUE,
    samples = NULL,
    view = NULL) {
    output <- match.arg(output, choices = c("featMetaObj", "data.table"))
    nospec_unit <- is.null(spat_unit)
    nospec_feat <- is.null(feat_type)
    if (isTRUE(set_defaults)) {
        spat_unit <- spat_unit %||% .gm_default_handle(gobject, "spat_unit")
        feat_type <- feat_type %||% .gm_default_handle(gobject, "feat_type")
    }

    # Feature IDs aren't sample-namespaced (passthrough) — `samples = ` is
    # accepted for API symmetry but is a no-op at the featmeta level. It
    # still resolves, so a typo or a stale group errors as loudly here as
    # anywhere the argument does something.
    .gm_resolve_samples(gobject, samples, "gmulti getFeatureMetadata")
    # Same for `view = `: feature metadata is feat-keyed, so a view (which
    # narrows cells) passes it through, as it does on a giotto. Resolving it
    # still validates the name and the sample scope.
    .gm_view_samples(gobject, samples, .gm_resolve_view_arg(gobject, view))
    joint <- if (!is.null(spat_unit) && !is.null(feat_type)) {
        gobject@feat_metadata[[spat_unit]][[feat_type]]
    } else {
        NULL
    }
    if (inherits(joint, "featMetaObj")) {
        return(callNextMethod(gobject,
            spat_unit = spat_unit, feat_type = feat_type,
            output = output, copy_obj = copy_obj, set_defaults = FALSE))
    }

    # Empty — assemble via @mapping, then apply any active narrowing.
    fm <- .gm_assemble_feat_metadata(gobject,
        spat_unit = if (nospec_unit) NULL else spat_unit,
        feat_type = if (nospec_feat) NULL else feat_type)
    fm <- .gm_apply_view(fm, gobject)
    if (output == "data.table") return(fm[])
    fm
})


#' @rdname getDimReduction
#' @param samples (giottoMulti) samples to narrow the joint result to: the
#'   rows of their cells. `NULL` (default) returns every cell. A reduction on
#'   features is not sample-namespaced and is returned whole
#' @export
setMethod("getDimReduction", "giottoMulti", function(gobject,
    spat_unit = NULL, feat_type = NULL, name = NULL, ...,
    output = c("dimObj", "matrix"), samples = NULL) {
    # back-compat: "data.table" used to be accepted for matrix output
    if (identical(output, "data.table")) output <- "matrix"
    output <- match.arg(output, choices = c("dimObj", "matrix"))
    p <- .gm_parse_name_samples(gobject, name, samples,
        "gmulti getDimReduction")
    res <- callNextMethod(gobject, spat_unit = spat_unit,
        feat_type = feat_type, name = p$name, ..., output = "dimObj")
    if (identical(res@reduction, "cells")) {
        res <- .gm_slice_to_samples(res, p$samples, gobject)
    } else {
        .gm_resolve_samples(gobject, p$samples, "gmulti getDimReduction")
    }
    if (output == "matrix") return(res@coordinates)
    res
})

#' @rdname getNearestNetwork
#' @param samples (giottoMulti) samples to narrow the joint network to: the
#'   subgraph on their cells. `NULL` (default) returns the whole network
#' @export
setMethod("getNearestNetwork", "giottoMulti", function(gobject,
    spat_unit = NULL, feat_type = NULL, name = NULL, ...,
    output = c("nnNetObj", "igraph", "data.table"), samples = NULL) {
    output <- match.arg(output)
    p <- .gm_parse_name_samples(gobject, name, samples,
        "gmulti getNearestNetwork")
    res <- callNextMethod(gobject, spat_unit = spat_unit,
        feat_type = feat_type, name = p$name, ..., output = "nnNetObj")
    res <- .gm_slice_to_samples(res, p$samples, gobject)
    switch(output,
        nnNetObj = res,
        igraph = igraph::as.igraph(res),
        data.table = data.table::as.data.table(res))
})

#' @rdname getMultiomics
#' @param samples (giottoMulti) samples to narrow the joint result to, along
#'   each dimension whose names are cell IDs. A result with no cell-named
#'   dimension, such as a nearest-neighbour index matrix, cannot be narrowed
#'   and is refused. `result_name` takes the `"sample::name"` shorthand
#' @export
setMethod("getMultiomics", "giottoMulti", function(gobject,
    spat_unit = NULL, feat_type = NULL, integration_method = "WNN",
    result_name = "theta_weighted_matrix", samples = NULL) {
    site <- "gmulti getMultiomics"
    p <- .gm_parse_name_samples(gobject, result_name, samples, site)
    res <- callNextMethod(gobject, spat_unit = spat_unit,
        feat_type = feat_type, integration_method = integration_method,
        result_name = p$name)
    if (is.null(p$samples)) return(res)
    .gm_narrow_by_cell_names(res,
        .gm_resolve_samples(gobject, p$samples, site), site)
})

#' Narrow a result of no fixed shape to some samples, along every dimension
#' named by `sample::id` cell IDs; a list is narrowed element by element. A
#' value with no such dimension is refused: its rows may be positions
#' (a nearest-neighbour index), which narrowing would silently break.
#' @noRd
.gm_narrow_by_cell_names <- function(x, samples, site) {
    if (is.list(x) && !is.data.frame(x)) {
        return(lapply(x, .gm_narrow_by_cell_names, samples = samples,
            site = site))
    }
    dn <- if (is.null(dim(x))) list(names(x)) else dimnames(x)
    cell_dim <- vapply(dn, function(n) {
        !is.null(n) && !anyNA(.gm_sample_of(n))
    }, logical(1L))
    if (!any(cell_dim)) {
        stop(sprintf(paste0("[%s] this result has no dimension named by ",
            "cell IDs, so it cannot be narrowed by sample; read it without ",
            "`samples =`"), site), call. = FALSE)
    }
    if (is.null(dim(x))) return(x[.gm_sample_of(names(x)) %in% samples])
    idx <- lapply(seq_along(dn), function(i) {
        if (cell_dim[[i]]) .gm_sample_of(dn[[i]]) %in% samples else TRUE
    })
    do.call(`[`, c(list(x), idx, list(drop = FALSE)))
}

#' @rdname getSpatialEnrichment
#' @param samples (giottoMulti) samples to narrow the joint result to: the
#'   rows of their cells. `NULL` (default) returns every cell
#' @export
setMethod("getSpatialEnrichment", "giottoMulti", function(gobject,
    spat_unit = NULL, feat_type = NULL, name = "DWLS", ...,
    output = c("spatEnrObj", "data.table"), samples = NULL) {
    output <- match.arg(output)
    p <- .gm_parse_name_samples(gobject, name, samples,
        "gmulti getSpatialEnrichment")
    res <- callNextMethod(gobject, spat_unit = spat_unit,
        feat_type = feat_type, name = p$name, ..., output = "spatEnrObj")
    res <- .gm_slice_to_samples(res, p$samples, gobject)
    if (output == "data.table") return(res[])
    res
})


# SPATIAL-DOMAIN METHODS — per-child dispatch ####
#
# Getters resolve PARENT-FIRST. Multi-level content is returned when it
# exists for what was asked; otherwise the call fans out over children and
# returns a named list of per-child results. `samples =` narrows whichever
# of the two the multi returns -- the cross-sample network to those samples'
# cells, or the fan-out to those children -- and never reaches past
# multi-level content to a child's own (adr/0008). Children are returned as-is — subset() on the multi
# narrows the joint analysis view, not children's spatial state — except
# that an active @cell_ID / @feat_ID narrowing is applied to the outputs
# (output-level filter; the children themselves are never mutated). The
# same narrowing is applied to parent-level content, which is already in
# globals and so needs no localization.
#
# Setters of joint content write at the MULTI LEVEL ONLY and take no sample
# selector: a setter that could write a joint-type result into one child
# would let a select-sample output sit in the same slot namespace as an
# all-sample one with nothing recording which is which (adr/0006). The
# per-sample networks of a `perSampleSpace` job stay inside network
# creation, which assigns through `gobject@objects[[nm]] <- ...` directly.
#
# `@spatial_network` is the only multi-level spatial slot because a
# cross-sample edge cannot be decomposed into per-sample pieces. Locations,
# polygons, points and images each belong to exactly one sample, so they
# live on that sample, and their four setters take `sample =` naming it
# (adr/0009). `sample` is a write target, not a selector: the content is the
# sample's by definition, so no all-sample version can exist at the same
# key. Such a write may add content -- a new name, an image, points, a new
# spatial unit -- but not change an existing spatial unit's cells, which the
# joint results and the frozen subset are built on.


# ---- multi-level write helpers ------------------------------------------

#' Assert a resolved joint-slot key, naming what was missing.
#' @noRd
.gm_joint_key <- function(k, site, what) {
    if (is.null(k) || length(k) != 1L || is.na(k) || !nzchar(k)) {
        stop(sprintf(
            paste0("[gmulti %s] a multi-level write needs a %s; none was ",
                "given and `x` carries none."),
            site, what), call. = FALSE)
    }
    as.character(k)
}

#' A per-sample spatial write names its one sample with `sample =`. `samples =`
#' is the read selector, so it gets a pointer here rather than the plain
#' unused-argument refusal the child's setter would give.
#' @noRd
.gm_refuse_samples_on_write <- function(site, nms) {
    if (!"samples" %in% nms) return(invisible())
    stop(sprintf(paste0("[gmulti %s] a spatial write goes to one sample: ",
        "name it with `sample =`, not `samples =`"), site), call. = FALSE)
}

#' Refuse a per-sample spatial write that names no sample.
#'
#' A `giottoMulti` has no multi-level slot for these deliberately: each one
#' belongs to exactly one sample, which `sample =` names (adr/0009).
#' @noRd
.gm_refuse_per_sample_write <- function(site, what) {
    stop(sprintf(paste0(
        "[gmulti %s] %s belong to one sample each, and a giottoMulti has no ",
        "multi-level slot for them. Name the sample that owns them:",
        "\n  mg <- %s(mg, x, sample = \"<sample>\")"),
        site, what, site), call. = FALSE)
}

#' Refuse positional metadata input on a `giottoMulti`.
#'
#' A different cause from `.gm_refuse_per_sample_write()`, so a different
#' remedy: there the slot is not here, here the input carries no key.
#'
#' The case this is really for is a value computed through a view or from a
#' subset of samples and then written back. That value describes a narrower
#' population than the joint metadata it lands in, so its row position does
#' not line up with anything -- and the misalignment is silent, because the
#' lengths can still agree. A single `giotto` keeps the positional fallback
#' for back-compat; here there is nothing safe to fall back on.
#' @noRd
.gm_refuse_positional_metadata <- function(site, key) {
    stop(sprintf(paste0(
        "[gmulti %s] positional input is not safe here: a value computed ",
        "through a view or from a subset of samples covers a different ",
        "population than the joint metadata it is written to, so row ",
        "position does not line up. Name the vector with %ss, or pass a ",
        "data.table / data.frame carrying a '%s' column."),
        site, key, key), call. = FALSE)
}

#' Read a key off a subobject, tolerating a class that has no such accessor.
#' @noRd
.gm_key_of <- function(x, f) {
    k <- tryCatch(f(x), error = function(e) NULL)
    if (is.null(k) || length(k) != 1L || is.na(k)) NULL else as.character(k)
}

#' Assign `value` into a joint slot at 1 or 2 levels of nesting.
#' @noRd
.gm_joint_assign <- function(sl, keys, value) {
    sl <- sl %null% list()
    if (length(keys) == 1L) {
        sl[[keys[[1L]]]] <- value
        return(sl)
    }
    if (is.null(sl[[keys[[1L]]]])) sl[[keys[[1L]]]] <- list()
    sl[[keys[[1L]]]][[keys[[2L]]]] <- value
    sl
}

# ---- per-sample spatial writes (adr/0009) --------------------------------

#' The one sample a per-sample spatial write targets. `NULL` is refused,
#' naming `sample =`; a group is refused, since a write target is one sample.
#' @noRd
.gm_write_sample <- function(gobject, sample, site, what) {
    if (is.null(sample)) .gm_refuse_per_sample_write(site, what)
    if (!checkmate::test_string(sample) ||
        !sample %in% names(gobject@objects)) {
        stop(sprintf(paste0("[gmulti %s] `sample` must name one sample of ",
            "this giottoMulti (%s); it is a write target, so a group is ",
            "not accepted."), site,
            paste(names(gobject@objects), collapse = ", ")), call. = FALSE)
    }
    sample
}

#' Translate cell IDs written through the multi to the sample's own IDs.
#' `sample::id`, as a read through the multi returns them, loses its prefix;
#' a local ID is taken as given; another sample's prefix is refused, since it
#' names a cell this sample does not have.
#' @noRd
.gm_localize_ids <- function(ids, sample, site) {
    if (length(ids) == 0L) return(ids)
    samp <- .gm_sample_of(ids)
    foreign <- unique(samp[!is.na(samp) & samp != sample])
    if (length(foreign) > 0L) {
        stop(sprintf(paste0("[gmulti %s] IDs carry another sample's prefix ",
            "(%s) in a write to sample '%s'. Write each sample's content ",
            "with its own `sample =`."), site,
            paste(sprintf("'%s::'", foreign), collapse = ", "), sample),
            call. = FALSE)
    }
    own <- !is.na(samp)
    ids[own] <- substring(ids[own], nchar(sample) + nchar(.gm_id_sep) + 1L)
    ids
}

#' Spatial locations in the sample's own IDs.
#' @noRd
.gm_localize_spatlocs <- function(x, sample, site) {
    if (!inherits(x, "spatLocsObj")) return(x)
    dt <- data.table::copy(x@coordinates)
    data.table::set(dt, j = "cell_ID",
        value = .gm_localize_ids(as.character(dt$cell_ID), sample, site))
    x@coordinates <- dt
    x
}

#' A spatial network in the sample's own IDs. Its graph keys cells by
#' vertex name, so only the names change. A disk-backed network is built in
#' the sample's IDs and is not rewritten here.
#' @noRd
.gm_localize_network <- function(x, sample, site) {
    local <- function(g) {
        if (!igraph::is_igraph(g)) return(g)
        vn <- names(igraph::V(g))
        if (is.null(vn) || !any(grepl(.gm_id_sep, vn, fixed = TRUE))) {
            return(g)
        }
        igraph::set_vertex_attr(g, "name",
            value = .gm_localize_ids(vn, sample, site))
    }
    x@network <- local(x@network)
    x@unfiltered <- local(x@unfiltered)
    x
}

#' Polygons in the sample's own IDs: the geometry, its centroids, the ID
#' cache and the in-memory overlaps, everywhere `remapIDs()` prefixed
#' them. A disk-backed polygon applies a prefix as an op when it is read, so
#' one carrying a prefix cannot be written back yet.
#' @noRd
.gm_localize_polygon <- function(x, sample, site) {
    if (!inherits(x, "giottoPolygon")) return(x)
    ids <- spatIDs(x)
    if (!any(grepl(.gm_id_sep, ids, fixed = TRUE))) return(x)
    if (!inherits(x@spatVector, "SpatVector")) {
        .gm_localize_ids(ids, sample, site)  # refuses a foreign prefix first
        stop(sprintf(paste0("[gmulti %s] these disk-backed polygons carry ",
            "the '%s::' prefix of a read through the multi, which a store ",
            "applies as a read op; writing them back is not supported yet. ",
            "Write polygons in the sample's own IDs."), site, sample),
            call. = FALSE)
    }
    local <- function(v) .gm_localize_ids(as.character(v), sample, site)
    strip_sv <- function(sv) {
        if (!inherits(sv, "SpatVector") || !"poly_ID" %in% names(sv)) {
            return(sv)
        }
        attrs <- terra::as.list(sv)
        attrs$poly_ID <- local(attrs$poly_ID)
        terra::values(sv) <- as.data.frame(attrs)
        sv
    }
    strip_overlap <- function(o) {
        if (inherits(o, "overlapPointDT")) {
            o@spat_ids <- local(o@spat_ids)
        } else if (inherits(o, "overlapIntensityDT") &&
            "poly_ID" %in% names(o@data)) {
            dt <- data.table::copy(o@data)
            data.table::set(dt, j = "poly_ID", value = local(dt$poly_ID))
            o@data <- dt
        }
        o
    }
    x@spatVector <- strip_sv(x@spatVector)
    x@spatVectorCentroids <- strip_sv(x@spatVectorCentroids)
    if (!all(is.na(x@unique_ID_cache))) {
        x@unique_ID_cache <- local(x@unique_ID_cache)
    }
    for (nm in names(x@overlaps)) {
        x@overlaps[[nm]] <- if (identical(nm, "intensity")) {
            lapply(x@overlaps[[nm]], strip_overlap)
        } else {
            strip_overlap(x@overlaps[[nm]])
        }
    }
    x
}

#' Refuse a write that changes an existing spatial unit's cells. A spatial
#' unit the sample does not have yet is an addition, and passes.
#' @noRd
.gm_assert_cell_set <- function(child, su, ids, sample, site, what) {
    have <- child@cell_ID[[su]]
    if (is.null(have) || setequal(ids, have)) return(invisible(TRUE))
    stop(sprintf(paste0("[gmulti %s] these %s would change sample '%s''s ",
        "'%s' cells (%d added, %d missing). A write through a giottoMulti ",
        "may add content but not change an existing spatial unit's cells, ",
        "which the multi's joint results and subset are built on."),
        site, what, sample, su, length(setdiff(ids, have)),
        length(setdiff(have, ids))), call. = FALSE)
}

#' Warn when replaced coordinates may leave spatial networks stale: the
#' sample's own, or those stored on the multi for a combinedSpace it is a
#' member of. The warning the transform methods give; no content is
#' compared.
#' @noRd
.gm_warn_stale_networks <- function(gobject, sample, su) {
    own <- length(gobject@objects[[sample]]@spatial_network[[su]]) > 0L
    combined <- names(Filter(function(sp) {
        inherits(sp, "combinedSpace") && sample %in% names(sp)
    }, gobject@spaces))
    joint <- gobject@spatial_network[[su]]
    built_in <- vapply(joint, function(n) {
        sp <- tryCatch(n@parameters$space, error = function(e) NULL)
        sp %||% objName(n)
    }, character(1L))
    if (own || any(built_in %in% combined)) {
        warning(wrap_txt("spatial locations have been modified.
            Relevant spatial networks may need to be regenerated"),
            call. = FALSE)
    }
}

#' Put a written child back and keep the multi consistent: handles the write
#' added enter `@mapping` as a new child's do, the registry is rebuilt, the
#' frozen subset is kept (it narrows only the spatial units it names), and
#' the write is recorded in the multi's history with its sample.
#'
#' A handle whose joint content already exists is not widened to the sample
#' (block-on-expansion); it stays a declared skip, with a message.
#' @noRd
.gm_commit_sample_write <- function(gobject, sample, child, site, name) {
    old <- gobject@objects[[sample]]
    mapping <- gobject@mapping
    for (axis in c("spat_unit", "feat_type")) {
        added <- setdiff(.gm_child_axis_names(child, axis),
            .gm_child_axis_names(old, axis))
        for (h in added) {
            entry <- mapping[[axis]][[h]]
            if (is.null(entry)) {
                entry <- stats::setNames(
                    rep(NA_character_, length(gobject@objects)),
                    names(gobject@objects))
            } else if (!is.na(entry[[sample]])) {
                next
            } else if (.gm_universe_materialized(gobject, axis, h)) {
                message(sprintf(paste0("[gmulti %s] %s '%s' added to ",
                    "sample '%s' is not federated: the multi holds joint ",
                    "content for '%s' built without it. Drop that content, ",
                    "then map it with gmultiMapping()."),
                    site, axis, h, sample, h))
                next
            }
            entry[[sample]] <- h
            mapping[[axis]][[h]] <- entry
        }
    }
    gobject@mapping <- .gm_seed_joins(mapping)

    narrowing <- list(cell_ID = gobject@cell_ID, feat_ID = gobject@feat_ID)
    gobject@objects[[sample]] <- child
    gobject <- initialize(gobject)
    gobject@cell_ID <- narrowing$cell_ID
    gobject@feat_ID <- narrowing$feat_ID

    if (isTRUE(getOption("giotto.update_param", TRUE))) {
        gobject <- recordGiottoStep(gobject, fn = site,
            params = list(sample = sample, name = name %||% NA_character_),
            description = paste0("_", site))
    }
    gobject
}

# ---- per-child frame scoping ---------------------------------------------

#' Resolve `space =` on the multi, for forwarding to children.
#'
#' A space is registered on the PARENT. Forwarding the *name* to a child
#' makes the child resolve it against its own `@spaces`, which is empty, so
#' `getSpatialLocations(mg, space = "atlas")` failed with "'atlas' is not a
#' registered space" naming a space the multi plainly has. Resolve once
#' here instead and hand each child a handle.
#'
#' **A name, not a handle.** `.resolve_space()` accepts either, and the
#' child getters do too -- that is what makes the forwarding below work.
#' But it is an internal channel, and it stays one: a gobject must own the
#' frames it is asked to work in. Taking a detached `giottoSpace` here would
#' let a caller read this object through a frame it never registered, and
#' anything derived from that read would carry a frame name that resolves
#' against nothing. Register it first -- `giottoSpace(mg, "name") <- sp` --
#' and the object owns what it consumes.
#'
#' Returns `NULL` when no space was asked for, so callers can skip the
#' whole scoping path.
#' @noRd
.gm_resolve_space_arg <- function(gobject, space) {
    if (is.null(space)) return(NULL)
    if (!is.character(space)) {
        stop("[gmulti] `space` must be the name of a space registered on ",
            "this object, not a ", class(space)[[1L]], ". Register it ",
            "first with `giottoSpace(x, \"<name>\") <- <space>`, so the ",
            "object owns the frame it is read in.", call. = FALSE)
    }
    .resolve_space(gobject, space)
}

#' Resolve `view =` on the multi, ONCE, at the parent.
#'
#' A view is evaluated here and nowhere else. Its filter predicates read
#' joint metadata and its crop steps read fused coordinates -- both keyed
#' by `sample::id` globals -- so the answer is one global allow-list, and a
#' child never has to resolve anything. Forwarding the *name* instead made
#' each child look it up in its own empty `@view` and fail with "no view
#' named", which is the bug this replaces.
#'
#' Returns a list with `cells` (the surviving globals, or `NULL` when the
#' view narrows no cell set) and `obj` (the resolved handle, which stays
#' HERE -- the parent applies crop geometry to content that has no cell
#' axis, rather than handing a child a view to apply). `NULL` when no view
#' was asked for, so callers can skip the whole path.
#' @noRd
.gm_resolve_view_arg <- function(gobject, view, coordinator = NULL,
                                 spat_unit = NULL, feat_type = NULL) {
    if (is.null(view)) return(NULL)
    if (!is.character(view)) {
        stop("[gmulti] `view` must be the name of a view registered on ",
            "this object, not a ", class(view)[[1L]], ". Register it ",
            "first with `giottoView(x, \"<name>\") <- <view>`, so the ",
            "object owns the narrowing it is read through.", call. = FALSE)
    }
    checkmate::assert_string(view, .var.name = "view")
    v <- giottoView(gobject, view)
    co <- coordinator %null% .default_view_coordinator(gobject)
    # `cells` already reflects the view's sample step; `samples` is kept as
    # well so per-child reads can skip excluded children outright.
    keep <- resolveKeep(co, gobject, v, spat_unit = spat_unit,
        feat_type = feat_type)
    list(obj = v, cells = keep$vector,
        samples = .resolve_sample_select(gobject, v))
}

#' The sample scope of a read: the call's `samples =`, narrowed by the view's
#' sample step when it has one. `NULL` means every sample.
#'
#' Asking for a sample the view excludes is an error, not a silent drop,
#' since the two arguments then disagree about scope.
#' @noRd
.gm_view_samples <- function(gobject, samples, vw) {
    sel <- vw$samples
    if (is.null(sel) || (length(sel) == 1L && is.na(sel))) return(samples)
    if (is.null(samples)) return(sel)
    asked <- .gm_resolve_objects(gobject, samples)
    bad <- setdiff(asked, sel)
    if (length(bad) > 0L) {
        stop(sprintf(paste0("[gmulti] sample(s) %s excluded by the ",
            "view's sample step. The view keeps: %s"),
            paste(sprintf("'%s'", bad), collapse = ", "),
            paste(sel, collapse = ", ")), call. = FALSE)
    }
    asked
}

#' Children a per-child read visits. The view's selection is a structural
#' cut -- excluded children are never read -- rather than an ID filter that
#' visits every child and returns an empty result for most.
#' @noRd
.gm_read_objects <- function(gobject, samples, vw) {
    objs <- .gm_resolve_objects(gobject, .gm_view_samples(gobject, samples,
        vw))
    objs
}

#' Narrow a resolved space to one child.
#'
#' `sp[nm]` keeps the steps that name `nm` (and rescopes the broadcast ones
#' to it), so what the child receives is a recipe about itself. The child
#' is a plain `giotto` and resolves with `sample = NA_character_`, which
#' `[[` answers through the sole-name rule -- the narrowed handle mentions
#' exactly one sample. That is why no sample identity has to travel
#' alongside the handle.
#' @noRd
.gm_space_for_child <- function(space, nm) {
    if (is.null(space)) return(NULL)
    space[nm]
}

# Every frame registered on the multi, each scoped to child `nm` -- where a
# crop step's recorded frame is looked up when the child's content is clipped.
#' @noRd
.gm_spaces_for_child <- function(gobject, nm) {
    lapply(gobject@spaces, function(sp) sp[nm])
}

# ---- multi-level read helpers -------------------------------------------

#' Descend one keyed level of a joint slot. `NULL` for an absent or
#' unresolved key, so a parent-first check can simply fall through.
#' @noRd
.gm_joint_level <- function(sl, key) {
    if (is.null(sl) || is.null(key) || length(key) != 1L || is.na(key)) {
        return(NULL)
    }
    sl[[key]]
}

#' Pick a named entry from a joint slot's leaf level. A `NULL` name takes
#' the first, matching what a `NULL` name means everywhere else.
#' @noRd
.gm_joint_pick <- function(lst, name) {
    if (is.null(lst) || length(lst) == 0L) return(NULL)
    if (is.null(name)) return(lst[[1L]])
    .gm_joint_level(lst, name)
}

# Narrow a list of per-child subobjects by the global @cell_ID[[su]] /
# @feat_ID[[ft]] allow-lists. Output-level filter — runs once after the
# federation getter has assembled its per-child list; per-class axis
# knowledge is delegated to .narrow_subobject() (shared with the eager
# channel — plan A6). Returns the list unchanged when no narrowing is in
# effect. Cell globals carry the `sample::` prefix and are localized per
# child; feature globals are passthrough.
#' @noRd
.gm_narrow_child_outputs <- function(out_list, gobject, spat_unit = NULL,
    feat_type = NULL, cells = NULL,
    by_sample = .gm_cells_by_sample(gobject, spat_unit, cells)) {
    allowed_feats <- if (!is.null(feat_type) && length(feat_type) == 1L) {
        gobject@feat_ID[[feat_type]]
    } else {
        NULL
    }
    if (is.null(by_sample) && is.null(allowed_feats)) return(out_list)
    Map(function(child_obj, sample_name) {
        .narrow_subobject(child_obj, cells = by_sample[[sample_name]],
            feats = allowed_feats)
    }, out_list, names(out_list))
}

#' The cells in scope for `spat_unit`, in each child's local IDs: a list
#' keyed by every child, where a zero-length entry is a child the narrowing
#' emptied. `NULL` when nothing narrows the unit.
#'
#' `cells` is a view's set, already resolved at the parent to globals. It is
#' folded in here so the frozen narrowing (`@cell_ID`, from `subset()`) and a
#' view can never disagree about which cells are in scope.
#'
#' Splits each global at its first separator, as the rename path does, so
#' the cost follows the size of the narrowing rather than of the samples.
#' @noRd
.gm_cells_by_sample <- function(gobject, spat_unit = NULL, cells = NULL) {
    allowed <- if (!is.null(spat_unit) && length(spat_unit) == 1L) {
        gobject@cell_ID[[spat_unit]]
    } else {
        NULL
    }
    if (!is.null(cells)) {
        allowed <- if (is.null(allowed)) cells else intersect(allowed, cells)
    }
    if (is.null(allowed)) return(NULL)
    samp <- .gm_sample_of(allowed)
    ok <- !is.na(samp)
    local <- substring(allowed[ok],
        nchar(samp[ok]) + nchar(.gm_id_sep) + 1L)
    split(local, factor(samp[ok], levels = names(gobject@objects)))
}

#' Children a cell-keyed read should visit: those the narrowing left at least
#' one cell in. An emptied child stays in the multi -- its raw content is
#' untouched by a subset -- but there is nothing cell-keyed to read from it.
#' @noRd
.gm_skip_emptied <- function(objs, by_sample) {
    if (is.null(by_sample)) return(objs)
    objs[lengths(by_sample[objs]) > 0L]
}

#' The samples a per-sample read visits for one handle, each with its own
#' name for it: those `@mapping` keys to a name (adr/0010). A sample the
#' handle skips is left out, and asking for one by `samples =` is an error
#' rather than an empty entry.
#' @noRd
.gm_handle_names <- function(gobject, axis, handle, objs, samples, site) {
    map <- .gm_resolve_axis(gobject, axis, handle)$map
    skipped <- setdiff(objs, names(map))
    if (!is.null(samples) && length(skipped) > 0L) {
        stop(sprintf(paste0("[gmulti %s] sample(s) %s do not carry %s '%s' ",
            "(see gmultiMapping(mg))."), site,
            paste(sprintf("'%s'", skipped), collapse = ", "), axis, handle),
            call. = FALSE)
    }
    map[intersect(objs, names(map))]
}

#' Each sample's spatial locations, as a named list keyed by sample: the
#' view's narrowing applied, the space's per-sample chain applied, and IDs
#' promoted to `sample::id`. The one read path behind the getter and
#' `.gm_fused_spatlocs()`. `space` is a resolved space object (or `NULL`).
#' @noRd
.gm_spatlocs_by_sample <- function(gobject, spat_unit = NULL, name = NULL,
    samples = NULL, space = NULL, vw = NULL, ...) {
    su <- spat_unit %||% .gm_default_handle(gobject, "spat_unit")
    by_sample <- .gm_cells_by_sample(gobject, su, vw$cells)
    objs <- .gm_skip_emptied(.gm_read_objects(gobject, samples, vw),
        by_sample)
    su_names <- .gm_handle_names(gobject, "spat_unit", su, objs, samples,
        "getSpatialLocations")
    objs <- names(su_names)
    # cell-keyed, so the view is fully expressed by its global ID set and the
    # children are handed no view at all
    out <- lapply(objs, function(nm) {
        getSpatialLocations(gobject@objects[[nm]],
            spat_unit = su_names[[nm]], name = name,
            space = .gm_space_for_child(space, nm), ...)
    })
    names(out) <- objs
    out <- .gm_narrow_child_outputs(out, gobject, by_sample = by_sample)
    # Namespace last: the narrowing above matches in each child's local IDs.
    stats::setNames(lapply(objs, function(nm) {
        sl <- out[[nm]]
        if (!inherits(sl, "spatLocsObj")) {
            stop(sprintf(paste0("[gmulti getSpatialLocations] sample '%s' ",
                "returned more than one set of locations; pass a single ",
                "`name`."), nm), call. = FALSE)
        }
        .gm_with_id_map(gobject, remapIDs(sl, namespace = nm))
    }), objs)
}

#' Fold per-sample locations into one object. Safe because the IDs are
#' already `sample::id`; the children's local IDs collide.
#' @noRd
.gm_fold_spatlocs <- function(per_sample) {
    if (length(per_sample) == 0L) return(NULL)
    Reduce(rbind2, unname(per_sample))
}

# ---- one frame per read (adr/0014) ---------------------------------------
#
# Locations, polygons, points and images carry coordinates, and each sample's
# are in its own frame. A read returns one object in one frame: one sample's,
# or a combinedSpace the user declared, which is the only place several
# samples share a frame. Asking for several samples without one is refused
# rather than answered with a list, unless the caller asks for the list with
# `per_sample = TRUE`, so the shape follows an argument and never how many
# samples matched. Networks carry no coordinates (adr/0004) and merge instead;
# see getSpatialNetwork().

#' The samples holding a spatial slot's item, from the multi's "sample"
#' manifest records (adr/0011). The walk reads tags, not data, and is the one
#' objManifest() reports, so what a read visits and what the manifest lists
#' agree. A sample whose mapping skips the handle, or that has no such item,
#' holds nothing. `keys` are record fields to match; `NULL` matches any.
#' @noRd
.gm_holding_samples <- function(gobject, slot, keys) {
    keys <- keys[!vapply(keys, is.null, logical(1L))]
    recs <- .gm_manifest_sample(gobject, slot, detail = "keys",
        wenv = .manifest_wenv(), levels = FALSE, tags = FALSE)
    hit <- vapply(recs, function(r) {
        all(vapply(names(keys), function(f) {
            identical(r$keys[[f]], keys[[f]])
        }, logical(1L)))
    }, logical(1L))
    held <- vapply(recs[hit], `[[`, character(1L), "sample")
    intersect(names(gobject@objects), held)
}

#' What a spatial read is of, for messages: "spatial locations (spat_unit
#' 'cell', name 'raw')".
#' @noRd
.gm_item_desc <- function(what, keys) {
    keys <- keys[!vapply(keys, is.null, logical(1L))]
    if (length(keys) == 0L) return(what)
    sprintf("%s (%s)", what, paste(sprintf("%s '%s'", names(keys),
        unlist(keys)), collapse = ", "))
}

#' The samples a spatial read visits. Named ones must hold the item and have
#' cells in scope. Otherwise every sample in scope that holds it: the view's
#' sample step, a combinedSpace's members, and, for cell-keyed content
#' (`by_sample`), samples the subset or view emptied are left out. Without
#' `per_sample`, or a combinedSpace for content that folds (`fold`), that
#' must come to one sample.
#' @noRd
.gm_spatial_samples <- function(gobject, slot, keys, samples, sp, vw,
    by_sample = NULL, per_sample = FALSE, site, what, fold = TRUE) {
    held <- .gm_holding_samples(gobject, slot, keys)
    item <- .gm_item_desc(what, keys)
    combined <- inherits(sp, "combinedSpace")
    emptied <- function(s) {
        if (is.null(by_sample)) return(logical(length(s)))
        lengths(by_sample[s]) == 0L
    }
    if (!is.null(samples)) {
        objs <- .gm_read_objects(gobject, samples, vw)
        if (combined) {
            bad <- setdiff(objs, names(sp))
            if (length(bad) > 0L) {
                stop(sprintf(paste0("[gmulti %s] sample(s) %s are not ",
                    "members of combinedSpace '%s' (members: %s)"), site,
                    paste(sprintf("'%s'", bad), collapse = ", "), sp@name,
                    paste(names(sp), collapse = ", ")), call. = FALSE)
            }
        }
        none <- setdiff(objs, held)
        if (length(none) > 0L) {
            stop(sprintf("[gmulti %s] sample(s) %s hold no %s. Held by: %s",
                site, paste(sprintf("'%s'", none), collapse = ", "), item,
                if (length(held) > 0L) paste(held, collapse = ", ") else
                    "none"), call. = FALSE)
        }
        gone <- objs[emptied(objs)]
        if (length(gone) > 0L) {
            stop(sprintf(paste0("[gmulti %s] sample(s) %s have no %s in ",
                "scope: the subset or view left no cells"), site,
                paste(sprintf("'%s'", gone), collapse = ", "), what),
                call. = FALSE)
        }
    } else {
        objs <- .gm_read_objects(gobject, NULL, vw)
        if (combined) objs <- intersect(names(sp), objs)
        objs <- intersect(objs, held)
        objs <- objs[!emptied(objs)]
        if (length(objs) == 0L) {
            stop(sprintf("[gmulti %s] no sample in scope holds %s", site,
                item), call. = FALSE)
        }
    }
    if (!per_sample && !(combined && fold) && length(objs) > 1L) {
        stop(sprintf(paste0("[gmulti %s] %s are read one sample at a time, ",
            "since each sample has its own frame. Name one with `samples =` ",
            "or `name = \"<sample>::<name>\"`%s, or pass `per_sample = TRUE` ",
            "for a list with one entry per sample. Samples: %s"), site, what,
            if (fold) {
                ", read several in one frame with a combinedSpace as `space =`"
            } else "",
            paste(objs, collapse = ", ")), call. = FALSE)
    }
    objs
}

#' What a spatial read returns: the per-sample list when asked for, else one
#' sample's object or a combinedSpace's members folded into one.
#' @noRd
.gm_spatial_result <- function(out, objs, per_sample, site, what) {
    names(out) <- objs
    if (per_sample) return(out)
    if (length(out) == 1L) return(out[[1L]])
    nested <- vapply(out, function(x) {
        is.list(x) && !isS4(x) && !is.data.frame(x)
    }, logical(1L))
    if (any(nested)) {
        stop(sprintf(paste0("[gmulti %s] more than one %s per sample; pass ",
            "a single `name`"), site, what), call. = FALSE)
    }
    # IDs are already `sample::id`, so the children's colliding local IDs
    # cannot meet here
    do.call(rbind, unname(out))
}

#' @rdname getSpatialLocations
#' @param samples (giottoMulti) the sample to read, or, with a
#'   `combinedSpace` or `per_sample = TRUE`, which samples
#' @param space (giottoMulti) name of a coordinate frame registered on the
#'   **multi**. Each child is handed the frame narrowed to itself
#' @param per_sample (giottoMulti) `TRUE` returns a named list with one entry
#'   per sample, each in its own frame (or the `combinedSpace`'s)
#' @details
#' On a `giottoMulti`, cell IDs are always `sample::cell_ID`, the vocabulary
#' of joint cell metadata and expression. A read returns one object in one
#' frame. Each sample has its own frame, in its native coordinates or a
#' `perSampleSpace`, so name one sample with `samples =` (or
#' `name = "<sample>::<name>"`); asking for several is an error. A
#' `combinedSpace` puts its members in one shared frame, so with one the
#' result is a single object across them; `samples =` then narrows the
#' members, and naming a non-member is an error. Samples that do not hold the
#' locations, or that a subset or view emptied, are left out when no sample
#' is named. `per_sample = TRUE` returns every sample's locations as a named
#' list instead.
#' @export
setMethod("getSpatialLocations", signature("giottoMulti"),
    function(gobject, spat_unit = NULL, name = NULL,
        output = c("spatLocsObj", "data.table"), ...,
        samples = NULL, space = NULL, view = NULL, per_sample = FALSE) {
        site <- "getSpatialLocations"
        output <- match.arg(output)
        checkmate::assert_flag(per_sample)
        p <- .gm_parse_name_samples(gobject, name, samples,
            paste("gmulti", site))
        name <- p$name
        sp <- .gm_resolve_space_arg(gobject, space)
        su <- spat_unit %||%
            .gm_default_handle(gobject, "spat_unit")
        vw <- .gm_resolve_view_arg(gobject, view, spat_unit = su)
        objs <- .gm_spatial_samples(gobject, "spatial_locs",
            list(spat_unit = su, name = name), p$samples, sp, vw,
            by_sample = .gm_cells_by_sample(gobject, su, vw$cells),
            per_sample = per_sample, site = site, what = "spatial locations")
        out <- .gm_spatlocs_by_sample(gobject,
            spat_unit = spat_unit, name = name, samples = objs,
            space = sp, vw = vw, ...)
        if (output == "data.table") out <- lapply(out, `[`)
        .gm_spatial_result(out, objs, per_sample, site, "spatial locations")
    }
)

#' @rdname setSpatialLocations
#' @param sample (giottoMulti) the one sample the locations belong to. IDs
#'   may be the sample's own or `sample::id`, as read through the multi. A
#'   write may add locations, but not change an existing spatial unit's
#'   cells
#' @export
setMethod("setSpatialLocations", signature("giottoMulti"),
    function(gobject, x, spat_unit = NULL, name = NULL, ..., sample = NULL) {
        site <- "setSpatialLocations"
        .gm_refuse_samples_on_write(site, ...names())
        sample <- .gm_write_sample(gobject, sample, site, "spatial locations")
        .gm_refuse_sep_name(name, site)
        if (!inherits(x, "spatLocsObj")) {
            stop("[gmulti ", site, "] `x` must be one spatLocsObj",
                call. = FALSE)
        }
        child <- gobject@objects[[sample]]
        x <- .gm_localize_spatlocs(x, sample, site)
        su <- spat_unit %||% .gm_key_of(x, spatUnit) %||%
            set_default_spat_unit(child)
        nm <- name %||% .gm_key_of(x, objName) %||% "raw"
        .gm_assert_cell_set(child, su, x@coordinates$cell_ID, sample, site,
            "spatial locations")
        if (nm %in% .list_spatial_locations_names(child, spat_unit = su)) {
            .gm_warn_stale_networks(gobject, sample, su)
        }
        child <- setSpatialLocations(child, x, spat_unit = su, name = nm, ...)
        .gm_commit_sample_write(gobject, sample, child, site, nm)
    }
)

#' @rdname getSpatialNetwork
#' @param samples (giottoMulti) samples to narrow the result to. A network
#'   stored on the multi, which is read only by `name`, is narrowed to their
#'   cells; otherwise only their own networks are read. `NULL` = all samples
#' @param per_sample (giottoMulti) `TRUE` returns each sample's own network
#'   as a named list instead of merging them
#' @details
#' On a `giottoMulti` the result is one network. A network stored on the
#' multi (built in a `combinedSpace`) is returned narrowed to `samples`.
#' Otherwise each sample that holds the network is read and, for several
#' samples, they are merged into one network whose cell IDs are
#' `sample::cell_ID`. A network holds no coordinates, so merging puts no
#' frames together, and its edges never cross samples. A merged network keeps
#' the first sample's `parameters` and none of their `misc`;
#' `output = "outputObj"` needs a single sample or `per_sample = TRUE`. An
#' edge table (`"networkDT"`, `"unfiltered"`) is the samples' tables stacked,
#' with no merged graph built, so it is the cheap form for several samples.
#' Disk-backed networks merge into one disk-backed network when their class
#' combines with `rbind2()`, without being read into memory.
#' @export
setMethod("getSpatialNetwork", signature("giottoMulti"),
    function(gobject, spat_unit = NULL, name = NULL,
        output = c("spatialNetworkObj", "igraph", "networkDT", "unfiltered",
            "outputObj"), ...,
        samples = NULL, view = NULL, per_sample = FALSE) {
        site <- "getSpatialNetwork"
        output <- match.arg(output)
        checkmate::assert_flag(per_sample)
        p <- .gm_parse_name_samples(gobject, name, samples,
            "gmulti getSpatialNetwork")
        name <- p$name
        samples <- p$samples
        su <- spat_unit %||%
            .gm_default_handle(gobject, "spat_unit")
        vw <- .gm_resolve_view_arg(gobject, view, spat_unit = su)

        # A cross-sample network lives in the multi's own slot and is named
        # for the frame it was built in, so a plain name lookup finds it --
        # no second parameter saying "look in the joint slot". `samples =`
        # narrows it rather than reaching past it to the children (adr/0008).
        # Only a name reaches it: with none, the read is each sample's own
        # default, since a combined space is not the samples' default frame.
        joint <- if (!is.null(name)) {
            .gm_joint_level(.gm_joint_level(gobject@spatial_network, su),
                name)
        }
        if (!is.null(joint)) {
            if (per_sample) {
                stop("[gmulti getSpatialNetwork] network '", name, "' is ",
                    "stored on the multi, built across samples, so it has ",
                    "no per-sample form; read it without `per_sample`",
                    call. = FALSE)
            }
            # joint content is already in globals, so the view's set
            # applies directly -- no localization step
            joint <- .gm_apply_view(joint, gobject, cells = vw$cells)
            joint <- .gm_slice_to_samples(joint, samples, gobject)
            return(.gm_network_output(joint, output))
        }

        by_sample <- .gm_cells_by_sample(gobject, su, vw$cells)
        # a network has no frame, so any number of samples is one read
        objs <- .gm_spatial_samples(gobject, "spatial_network",
            list(spat_unit = su, name = name), samples, NULL, vw,
            by_sample = by_sample, per_sample = TRUE, site = site,
            what = "spatial network")
        su_names <- .gm_handle_names(gobject, "spat_unit", su, objs, objs,
            site)
        out <- lapply(objs, function(nm) {
            getSpatialNetwork(gobject@objects[[nm]],
                spat_unit = su_names[[nm]], name = name, ...)
        })
        names(out) <- objs
        out <- .gm_narrow_child_outputs(out, gobject, by_sample = by_sample)
        # Namespace last: the narrowing above matches in each child's local
        # IDs.
        out <- lapply(objs, function(nm) {
            sn <- out[[nm]]
            if (!inherits(sn, "spatialNetworkObj")) {
                stop(sprintf(paste0("[gmulti getSpatialNetwork] sample '%s' ",
                    "returned more than one network; pass a single ",
                    "`name`."), nm), call. = FALSE)
            }
            .gm_with_id_map(gobject, remapIDs(sn, namespace = nm))
        })
        if (per_sample) {
            return(stats::setNames(lapply(out, .gm_network_output,
                output = output), objs))
        }
        if (output %in% c("networkDT", "unfiltered")) {
            return(.gm_stack_network_dts(out, output))
        }
        .gm_network_output(.gm_merge_networks(out, output), output)
    }
)

#' Merge per-sample spatial networks into one. Their cell IDs are already
#' `sample::id` and no edge crosses samples, so the merge is a disjoint union
#' and creates no edge. It is what lets a multi-sample analysis run once
#' over one edge table instead of once per sample; one sample's network is
#' still `samples =` away.
#' @noRd
.gm_merge_networks <- function(nets, output) {
    if (length(nets) == 1L) return(nets[[1L]])
    if (output == "outputObj") {
        stop("[gmulti getSpatialNetwork] `output = \"outputObj\"` is ",
            "per sample; pass one sample with `samples =`", call. = FALSE)
    }
    out <- nets[[1L]]
    out@network <- .gm_merge_graphs(lapply(nets, methods::slot, "network"))
    if (is.null(out@network)) {
        stop("[gmulti getSpatialNetwork] these samples' networks do not ",
            "merge: in-memory and disk-backed networks mixed, or a ",
            "disk-backed class with no rbind2() method; pass one sample ",
            "with `samples =`, or `per_sample = TRUE`", call. = FALSE)
    }
    out@unfiltered <- .gm_merge_graphs(lapply(nets, methods::slot,
        "unfiltered"))
    # each sample's geometry and derived results (weight matrices and the
    # like, in @misc), kept on the sample: none of them describe the union
    out@outputObj <- NULL
    out@cellShapeObj <- NULL
    out@crossSectionObjects <- NULL
    out@misc <- NULL
    out
}

#' One graph from several, or NULL when they do not merge. In-memory graphs
#' are unioned here. A disk-backed graph is combined by its own class through
#' `rbind2()`, as a backend's union stores are, so it stays on disk.
#' @noRd
.gm_merge_graphs <- function(graphs) {
    if (all(vapply(graphs, igraph::is_igraph, logical(1L)))) {
        return(.gm_union_graphs(graphs))
    }
    if (any(vapply(graphs, function(g) is.null(g) || igraph::is_igraph(g),
        logical(1L)))) {
        return(NULL)
    }
    # rbind2()'s ANY method is base rbind(), which does not apply
    for (i in seq_along(graphs)[-1L]) {
        m <- methods::selectMethod("rbind2",
            list(class(graphs[[1L]]), class(graphs[[i]])), optional = TRUE)
        if (is.null(m) || all(m@defined == "ANY")) return(NULL)
    }
    Reduce(methods::rbind2, graphs)
}

#' The disjoint union of graphs whose vertex names are already distinct,
#' built from their stacked edge and vertex tables. Measured at 8 samples of
#' 200k cells, this is about a third faster than igraph::disjoint_union(),
#' whose cost is in carrying edge attributes across, and gives the same graph.
#' @noRd
.gm_union_graphs <- function(graphs) {
    stack <- function(what) {
        data.table::rbindlist(lapply(graphs, igraph::as_data_frame,
            what = what), use.names = TRUE, fill = TRUE)
    }
    igraph::graph_from_data_frame(stack("edges"),
        directed = igraph::is_directed(graphs[[1L]]),
        vertices = stack("vertices"))
}

#' Several samples' networks as one edge table: each sample's table, stacked.
#' An edge table needs no merged graph, and building one costs several times
#' more than the read itself on large networks. Reading the table out of a
#' disk-backed network also needs no merge, so this path takes those too.
#' @noRd
.gm_stack_network_dts <- function(nets, output) {
    data.table::rbindlist(lapply(nets, .gm_network_output, output = output),
        use.names = TRUE, fill = TRUE)
}

#' A multi's spatial network in the form `output` asks for, as the giotto
#' method converts it.
#' @noRd
.gm_network_output <- function(sn, output) {
    switch(output,
        spatialNetworkObj = sn,
        igraph = igraph::as.igraph(sn),
        networkDT = data.table::as.data.table(sn),
        unfiltered = .network_as_dt(sn@unfiltered),
        outputObj = sn@outputObj
    )
}


#' @rdname setSpatialNetwork
#' @param sample (giottoMulti) the one sample a network built in its own
#'   frame belongs to. Without it the network is written to the multi, which
#'   is where one built across samples in a `combinedSpace` lives. IDs may be
#'   the sample's own or `sample::id`
#' @export
setMethod("setSpatialNetwork", signature("giottoMulti"),
    function(gobject, x, spat_unit = NULL, name = NULL, verbose = NULL, ...,
        sample = NULL) {
        site <- "setSpatialNetwork"
        .gm_refuse_samples_on_write(site, ...names())
        if (!is.null(sample)) {
            # a sample's own network, as spatial locations are (adr/0009)
            sample <- .gm_write_sample(gobject, sample, site,
                "spatial networks")
            .gm_refuse_sep_name(name, site)
            if (!inherits(x, "spatialNetworkObj")) {
                stop("[gmulti ", site, "] `x` must be one spatialNetworkObj",
                    call. = FALSE)
            }
            child <- gobject@objects[[sample]]
            x <- .gm_localize_network(x, sample, site)
            child <- setSpatialNetwork(child, x, spat_unit = spat_unit,
                name = name, verbose = verbose, ...)
            return(.gm_commit_sample_write(gobject, sample, child, site,
                name %||% objName(x)))
        }
        # A cross-sample network has to live here: no child's slot can hold
        # an edge whose endpoints are in different samples.
        .check_setter_dots(site, gobject, ...)
        su <- .gm_joint_key(
            spat_unit %null% .gm_key_of(x, spatUnit) %null%
                .gm_default_handle(gobject, "spat_unit"),
            "setSpatialNetwork", "spat_unit")
        nm <- .gm_joint_key(name %null% .gm_key_of(x, objName),
            "setSpatialNetwork", "name")
        .gm_refuse_sep_name(nm, "setSpatialNetwork")
        # the replacement notice the giotto method gives
        if (!is.null(.gm_joint_level(.gm_joint_level(gobject@spatial_network,
            su), nm))) {
            vmsg(.v = verbose, '> "', nm,
                '" already exists and will be replaced with new spatial network')
        }
        gobject@spatial_network <- .gm_joint_assign(
            gobject@spatial_network, c(su, nm), x)
        gobject
    }
)

#' @rdname getPolygonInfo
#' @param samples (giottoMulti) the sample to read, or, with a
#'   `combinedSpace` or `per_sample = TRUE`, which samples
#' @param space (giottoMulti) name of a coordinate frame registered on the
#'   **multi**
#' @param per_sample (giottoMulti) `TRUE` returns a named list with one entry
#'   per sample
#' @details
#' On a `giottoMulti` a read returns one sample's polygons, or with a
#' `combinedSpace` its members' polygons in one object, as
#' [getSpatialLocations()] does. Polygon IDs are `sample::poly_ID`.
#' @export
setMethod("getPolygonInfo", signature("giottoMulti"),
    function(gobject, name = NULL, ..., samples = NULL, space = NULL,
        view = NULL, per_sample = FALSE) {
        site <- "getPolygonInfo"
        checkmate::assert_flag(per_sample)
        # `name` is poly_info's analogue of spat_unit for narrowing, and
        # falls back to the default handle when absent. `polygon_name` is its
        # deprecated alias, so it takes the `sample::` shorthand too.
        args <- list(...)
        p <- .gm_parse_name_samples(gobject,
            name %||% args$polygon_name %||% args$spat_unit, samples,
            paste("gmulti", site))
        name <- p$name
        su <- name %||% .gm_default_handle(gobject, "spat_unit")
        sp <- .gm_resolve_space_arg(gobject, space)
        vw <- .gm_resolve_view_arg(gobject, view, spat_unit = su)
        by_sample <- .gm_cells_by_sample(gobject, su, vw$cells)
        objs <- .gm_spatial_samples(gobject, "spatial_info",
            list(name = su), p$samples, sp, vw, by_sample = by_sample,
            per_sample = per_sample, site = site, what = "polygons")
        su_names <- .gm_handle_names(gobject, "spat_unit", su, objs, objs,
            site)
        # Each child's polygons are read whole, narrowed, and then only the
        # part the call returns is namespaced: rewriting an in-memory
        # SpatVector copies it, so overlaps the caller did not ask for are
        # left alone.
        want_gp <- isTRUE(args$return_giottoPolygon)
        overlap <- args$polygon_overlap
        child_args <- args
        child_args$return_giottoPolygon <- TRUE
        child_args$polygon_overlap <- NULL
        child_args$polygon_name <- NULL
        child_args$spat_unit <- NULL
        out <- lapply(objs, function(nm) {
            do.call(getPolygonInfo, c(list(gobject@objects[[nm]],
                name = su_names[[nm]], space = .gm_space_for_child(sp, nm)),
                child_args))
        })
        names(out) <- objs
        out <- .gm_narrow_child_outputs(out, gobject, by_sample = by_sample)
        out <- .gm_with_id_map(gobject, lapply(objs, function(nm) {
            one <- function(gp) .gm_poly_output(gp, nm, want_gp, overlap)
            # several polygon sets come back as a list
            if (inherits(out[[nm]], "giottoPolygon")) one(out[[nm]]) else
                lapply(out[[nm]], one)
        }))
        .gm_spatial_result(out, objs, per_sample, site, "polygons")
    }
)

#' One child's polygons as `getPolygonInfo()` returns them, namespaced.
#' @noRd
.gm_poly_output <- function(gp, sample, want_gp, overlap = NULL) {
    if (want_gp) return(remapIDs(gp, namespace = sample))
    if (!is.null(overlap)) {
        o <- gp@overlaps[[overlap]]
        if (is.null(o)) {
            stop(sprintf(paste0("[gmulti getPolygonInfo] sample '%s' has no ",
                "polygon overlap information named '%s'"), sample, overlap),
                call. = FALSE)
        }
        return(remapIDs(gp, o, namespace = sample))
    }
    remapIDs(gp, gp[], namespace = sample)
}

#' @rdname setPolygonInfo
#' @param sample (giottoMulti) the one sample the polygons belong to. IDs
#'   may be the sample's own or `sample::id`, as read through the multi. A
#'   write may add a polygon set, but not change an existing spatial unit's
#'   cells
#' @export
setMethod("setPolygonInfo", signature("giottoMulti"),
    function(gobject, x, name = NULL, ..., sample = NULL) {
        site <- "setPolygonInfo"
        .gm_refuse_samples_on_write(site, ...names())
        sample <- .gm_write_sample(gobject, sample, site, "polygons")
        .gm_refuse_sep_name(name, site)
        if (!inherits(x, "giottoPolygon")) {
            stop("[gmulti ", site, "] `x` must be one giottoPolygon",
                call. = FALSE)
        }
        child <- gobject@objects[[sample]]
        x <- .gm_localize_polygon(x, sample, site)
        su <- name %||% .gm_key_of(x, objName) %||% "cell"
        .gm_assert_cell_set(child, su, spatIDs(x), sample, site, "polygons")
        if (su %in% names(child@spatial_info)) {
            .gm_warn_stale_networks(gobject, sample, su)
        }
        child <- setPolygonInfo(child, x, name = su, ...)
        .gm_commit_sample_write(gobject, sample, child, site, su)
    }
)

#' @rdname getFeatureInfo
#' @param samples (giottoMulti) the sample to read, or, with a
#'   `combinedSpace` or `per_sample = TRUE`, which samples
#' @param space (giottoMulti) name of a coordinate frame registered on the
#'   **multi**
#' @param per_sample (giottoMulti) `TRUE` returns a named list with one entry
#'   per sample
#' @details
#' On a `giottoMulti` a read returns one sample's points, or with a
#' `combinedSpace` its members' points in one object, as
#' [getSpatialLocations()] does.
#' @export
setMethod("getFeatureInfo", signature("giottoMulti"),
    function(gobject, feat_type = NULL, ..., samples = NULL, space = NULL,
        view = NULL, per_sample = FALSE) {
        site <- "getFeatureInfo"
        checkmate::assert_flag(per_sample)
        ft <- feat_type %||%
            .gm_default_handle(gobject, "feat_type")
        sp <- .gm_resolve_space_arg(gobject, space)
        vw <- .gm_resolve_view_arg(gobject, view)
        # points have no cell axis, so nothing empties a sample of them
        objs <- .gm_spatial_samples(gobject, "feat_info",
            list(feat_type = ft), samples, sp, vw, per_sample = per_sample,
            site = site, what = "points")
        ft_names <- .gm_handle_names(gobject, "feat_type", ft, objs, objs,
            site)
        # Points have no cell axis, so a crop clips them geometrically, here
        # at the parent: each child returns in its output frame, and each
        # region is projected into it from the frame its step names.
        out <- lapply(objs, function(nm) {
            child <- getFeatureInfo(gobject@objects[[nm]],
                feat_type = ft_names[[nm]],
                space = .gm_space_for_child(sp, nm), ...)
            if (is.null(vw)) child else
                .apply_crops_geometrically(child, vw$obj,
                    spaces = .gm_spaces_for_child(gobject, nm),
                    space = .gm_space_for_child(sp, nm))
        })
        names(out) <- objs
        # feature-axis narrowing (@feat_ID) — the fourth call site of the
        # output-level filter (plan A6 closes the feature-axis gap)
        out <- .gm_narrow_child_outputs(out, gobject, feat_type = ft)
        .gm_spatial_result(unname(out), objs, per_sample, site, "points")
    }
)

#' @rdname setFeatureInfo
#' @param sample (giottoMulti) the one sample the points belong to. Points
#'   of a new feature type enter the multi's mapping
#' @export
setMethod("setFeatureInfo", signature("giottoMulti"),
    function(gobject, x, feat_type = NULL, ..., sample = NULL) {
        site <- "setFeatureInfo"
        .gm_refuse_samples_on_write(site, ...names())
        sample <- .gm_write_sample(gobject, sample, site, "feature points")
        .gm_refuse_sep_name(feat_type, site)
        child <- setFeatureInfo(gobject@objects[[sample]], x,
            feat_type = feat_type, ...)
        .gm_commit_sample_write(gobject, sample, child, site,
            feat_type %||% .gm_key_of(x, featType))
    }
)

#' @rdname getGiottoImage
#' @param samples (giottoMulti) the sample to read, or, with
#'   `per_sample = TRUE`, which samples
#' @param space (giottoMulti) name of a coordinate frame registered on the
#'   **multi**
#' @param per_sample (giottoMulti) `TRUE` returns a named list with one image
#'   per sample
#' @details
#' On a `giottoMulti` a read returns one sample's image. Images are not
#' combined, so this holds in a `combinedSpace` too, which places the one
#' sample's image in the shared frame. `per_sample = TRUE` returns several
#' samples' images as a named list.
#' @export
setMethod("getGiottoImage", signature("giottoMulti"),
    function(gobject, name = NULL, ..., samples = NULL, space = NULL,
        view = NULL, per_sample = FALSE) {
        site <- "getGiottoImage"
        checkmate::assert_flag(per_sample)
        p <- .gm_parse_name_samples(gobject, name, samples,
            paste("gmulti", site))
        name <- p$name
        sp <- .gm_resolve_space_arg(gobject, space)
        vw <- .gm_resolve_view_arg(gobject, view)
        # rasters do not fold, so a combinedSpace still reads one member
        objs <- .gm_spatial_samples(gobject, "images", list(name = name),
            p$samples, sp, vw, per_sample = per_sample, site = site,
            what = "images", fold = FALSE)
        # images have no ID axis either -- see getFeatureInfo above
        out <- lapply(objs, function(nm) {
            child <- getGiottoImage(gobject@objects[[nm]], name = name,
                space = .gm_space_for_child(sp, nm), ...)
            if (is.null(vw)) child else
                .apply_crops_geometrically(child, vw$obj,
                    spaces = .gm_spaces_for_child(gobject, nm),
                    space = .gm_space_for_child(sp, nm))
        })
        .gm_spatial_result(out, objs, per_sample, site, "images")
    }
)

#' @rdname setGiottoImage
#' @param sample (giottoMulti) the one sample the image belongs to
#' @export
setMethod("setGiottoImage", signature("giottoMulti"),
    function(gobject, x, name = NULL, ..., sample = NULL) {
        site <- "setGiottoImage"
        .gm_refuse_samples_on_write(site, ...names())
        sample <- .gm_write_sample(gobject, sample, site, "images")
        .gm_refuse_sep_name(name, site)
        child <- setGiottoImage(gobject@objects[[sample]], x, name = name,
            ...)
        .gm_commit_sample_write(gobject, sample, child, site,
            name %||% .gm_key_of(x, objName))
    }
)
