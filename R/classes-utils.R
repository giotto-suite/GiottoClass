#' @include classes-virtuals.R
NULL

# ** affine2d ####

#' @title Affine Transform Object
#' @name affine2d-class
#' @aliases affine2d
#' @description
#' Container for accumulating 2D affine transformations. Simple spatial
#' transforms ([spatShift()], [spin()], [rescale()], [flip()], [t()],
#' [shear()]) can be chained on an \code{affine2d} to build up a combined
#' transform, which is then applied to spatial objects in a single step via
#' [affine()].
#'
#' Create an identity \code{affine2d} with \code{affine()} (no arguments).
#' Before chaining centroid-relative operations (\code{spin()},
#' \code{rescale()}) without explicit \code{x0}/\code{y0}, set
#' \code{ext(aff) <- ext(your_object)} so the pivot point matches your data.
#'
#' The combined linear transform is stored as a 3x3 homogeneous matrix in
#' \code{@@affine}. Translations are encoded in column 3 (rows 1-2). The
#' convention is the standard pre-multiply one on column vectors:
#' \code{c(x_out, y_out, 1) = A \%*\% c(x_in, y_in, 1)}.
#'
#' @slot anchor numeric(4). Anchoring spatial extent
#'   (\code{xmin, xmax, ymin, ymax}). Set via \code{ext(aff) <-} to match
#'   the data extent. Used as the centroid pivot for [spin()] and [rescale()]
#'   when \code{x0}/\code{y0} are not supplied, and for translation
#'   calculation during transform composition.
#' @slot affine matrix. 3x3 homogeneous transform matrix encoding the
#'   combined linear + translation transform.
#' @slot order character. Records the order in which component operations
#'   were applied.
#' @slot rotate numeric(1). Accumulated rotation angle in radians.
#' @slot shear numeric(2). Accumulated shear factors \code{(x, y)}.
#' @slot scale numeric(2). Accumulated scale factors \code{(x, y)}.
#' @slot translate numeric(2). Accumulated translation \code{(x, y)}.
#' @exportClass affine2d
setClass(
    Class = "affine2d",
    slots = list(
        anchor = "ANY",
        affine = "matrix",
        order = "character",
        rotate = "numeric",
        shear = "numeric",
        scale = "numeric",
        translate = "numeric"
    ),
    prototype = list(
        anchor = c(-180, 180, -90, 90),
        affine = diag(rep(1, 2L)),
        order = c("rotate", "shear", "scale", "translate"),
        rotate = 0,
        shear = c(0, 0),
        scale = c(1, 1),
        translate = c(0, 0)
    )
)

# The param families (processParam, ..., spatialDomainParam) are
# GiottoGenerics', re-exported in reexports-GiottoGenerics.R (adr/0020)

# ** gkey ####
#' @name gkey-class
#' @title Subobject key
#' @description
#' Where a subobject is: its `slot` and the keys a manifest record carries.
#' Built with [gkey()] and read with [getGiotto()]; [svkey-class] extends it
#' with the values to read. A key carries no `view`, `space` or `samples`;
#' those are settings of a read (adr/0012).
#' @slot slot character. The slot, such as `"expression"`. `NULL` only in an
#'   svkey, which then searches
#' @slot spat_unit,feat_type,name,reduction,reduction_method,nn_type
#'   the record's keys; `NULL` where a key does not apply or is left to the
#'   object's default
#' @exportClass gkey
setClass("gkey",
    slots = list(
        slot = "nullOrChar",
        spat_unit = "nullOrChar",
        feat_type = "nullOrChar",
        name = "nullOrChar",
        reduction = "nullOrChar",
        reduction_method = "nullOrChar",
        nn_type = "nullOrChar"
    )
)

# ** svkey ####

#' @name svkey-class
#' @title Spatial Value Key
#' @description
#' A [gkey-class] plus the values to read from where it points: `feats`.
#' Read with [spatValues()], or as `svkey@get(gobject)`. Referenced data will
#' be retrieved as a `data.table`. Unlike a `gkey`, it may leave its slot out
#' and search, and may name several spatial units.
#' @keywords internal
setClass("svkey",
    contains = "gkey",
    slots = list(
        feats = "character",
        verbose = "nullOrLogical",
        get = "function"
    )
)