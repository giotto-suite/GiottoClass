# View step optimizer ####
#
# A view is read through `.read_view()`, which rewrites its steps before any
# coordinator sees them. The rewrite is storage-agnostic and keeps the step
# vocabulary: coordinators run the optimized steps exactly as they run
# recorded ones, and choose their own predicates for them. The recorded view
# is untouched, so a recipe still saves and prints as the user wrote it.
#
# Rules run in order over the step list. Each takes and returns steps.
#
# * crops: a crop drawn in a space is moved into the native frame when that
#   space is one affine for every sample, then centroid crops sharing a
#   relation are intersected into one. On a multi, a space with
#   sample-scoped steps maps one region to a different native region per
#   sample, which one step cannot hold, so those crops stay as recorded.
#   Polygon crops never fold: a cell touching A and touching B need not
#   touch A and B's overlap.

# Centroid relations under which "in A and in B" is "in A's overlap with B".
.fold_crop_relations <- c("intersects", "covered_by", "within")

# The view named `view` as reads see it: the recorded one, optimized.
#' @keywords internal
#' @noRd
.read_view <- function(gobject, view) {
    v <- giottoView(gobject, view)
    v@steps <- .optimize_steps(v@steps, gobject@spaces)
    v
}

#' @keywords internal
#' @noRd
.optimize_steps <- function(steps, spaces = NULL) {
    for (rule in .view_step_rules()) steps <- rule(steps, spaces)
    steps
}

#' @keywords internal
#' @noRd
.view_step_rules <- function() {
    list(crop = .rule_fold_crops)
}


# crop rule ####

#' @keywords internal
#' @noRd
.rule_fold_crops <- function(steps, spaces) {
    is_crop <- vapply(steps, function(s) identical(s$type, "crop"),
        logical(1L))
    if (!any(is_crop)) return(steps)
    steps[is_crop] <- lapply(steps[is_crop], .crop_to_native,
        spaces = spaces)
    foldable <- which(vapply(steps, function(s) {
        identical(s$type, "crop") && identical(s$geom, "centroid") &&
            is.na(s$space) && s$relation %in% .fold_crop_relations
    }, logical(1L)))
    by_relation <- split(foldable,
        vapply(steps[foldable], `[[`, character(1L), "relation"))
    drop <- integer(0L)
    for (idx in by_relation) {
        if (length(idx) < 2L) next
        region <- Reduce(.region_intersect,
            lapply(steps[idx], `[[`, "region"))
        # an empty overlap selects nothing; the steps as they are say so
        if (is.null(region)) next
        steps[[idx[[1L]]]]$region <- region
        drop <- c(drop, idx[-1L])
    }
    if (length(drop)) steps <- steps[-drop]
    steps
}

# A crop drawn in a space, redrawn in the native frame when the space is the
# same affine for every sample. A box stays a box when the affine keeps axes.
#' @keywords internal
#' @noRd
.crop_to_native <- function(step, spaces) {
    if (is.na(step$space)) return(step)
    sp <- spaces[[step$space]]
    # unknown names are reported where the step is run
    if (is.null(sp)) return(step)
    if (length(.space_step_samples(sp@steps))) return(step)
    m <- .space_composite_affine(sp)
    step$space <- NA_character_
    if (is.null(m)) return(step)
    inv <- solve(m)
    r <- step$region
    if (is.numeric(r) && inv[1L, 2L] == 0 && inv[2L, 1L] == 0) {
        x <- sort(inv[1L, 1L] * r[1:2] + inv[1L, 3L])
        y <- sort(inv[2L, 2L] * r[3:4] + inv[2L, 3L])
        step$region <- c(x, y)
        return(step)
    }
    step$region <- .region_record(.affine_vect(.materialize_crop_region(r),
        inv))
    step
}

# Two recorded regions' overlap, recorded the same way; NULL when empty.
#' @keywords internal
#' @noRd
.region_intersect <- function(a, b) {
    if (is.numeric(a) && is.numeric(b)) {
        r <- c(max(a[[1L]], b[[1L]]), min(a[[2L]], b[[2L]]),
            max(a[[3L]], b[[3L]]), min(a[[4L]], b[[4L]]))
        if (r[[1L]] > r[[2L]] || r[[3L]] > r[[4L]]) return(NULL)
        return(r)
    }
    v <- terra::intersect(.materialize_crop_region(a),
        .materialize_crop_region(b))
    if (!nrow(v) || !nrow(terra::geom(v))) return(NULL)
    .region_record(v)
}

# A polygon as a step records it: a box when it is an axis-aligned
# rectangle, open sides restored; WKT otherwise.
#' @keywords internal
#' @noRd
.region_record <- function(v) {
    if (.region_is_rect(v)) {
        b <- as.vector(terra::ext(v))[1:4]
        b[b <= -1e14] <- -Inf
        b[b >= 1e14] <- Inf
        return(unname(b))
    }
    terra::geom(v, wkt = TRUE)
}

#' @keywords internal
#' @noRd
.affine_vect <- function(v, m) {
    g <- terra::geom(v)
    xy <- g[, c("x", "y"), drop = FALSE]
    g[, "x"] <- m[1L, 1L] * xy[, 1L] + m[1L, 2L] * xy[, 2L] + m[1L, 3L]
    g[, "y"] <- m[2L, 1L] * xy[, 1L] + m[2L, 2L] * xy[, 2L] + m[2L, 3L]
    terra::vect(g, type = "polygons")
}
