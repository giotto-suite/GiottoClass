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

# ** processParam ####

#' @title Parameter Classes for Data Processing Operations
#' @name processParam-class
#' @aliases processParam
#' @description
#' Utility class that defines a data processing procedure and any params used
#' in performing it. Packages defining processing methods will create their own
#' child classes. These parameter objects are intended to be passed alongside
#' the data to process to [processData()].
#' @slot param list. Named parameters to use with the intended processing
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass processParam
setClass("processParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** analyzeParam ####

#' @title Parameter Classes for Data Analysis Operations
#' @name analyzeParam-class
#' @aliases analyzeParam
#' @description
#' Utility class that defines a data analysis procedure and any params used
#' in performing it. Packages defining analysis methods will create their own
#' child classes. These parameter objects are intended to be passed alongside
#' the data to analyze to [analyzeData()].
#' @slot param list. Named parameters to use with the intended analysis
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass analyzeParam
setClass("analyzeParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** filterParam ####

#' @title Parameter Classes for Data Filter Operations
#' @name filterParam-class
#' @aliases filterParam
#' @description
#' Utility class that defines a data filter procedure and any params used
#' in performing it. Packages defining filter methods will create their own
#' child classes. These parameter objects are intended to be passed alongside
#' the data to filter to [filterData()]. Filter methods return a selection
#' (typically `list(feats_keep, cells_keep)` of character IDs) rather than
#' transformed data, distinguishing them from [processData()].
#' @slot param list. Named parameters to use with the intended filter
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass filterParam
setClass("filterParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** reduceParam ####

#' @title Parameter Classes for Data Reduction Operations
#' @name reduceParam-class
#' @aliases reduceParam
#' @description
#' Utility class that defines a dimensionality-reduction or decomposition
#' procedure and any params used in performing it. Packages defining
#' reduction methods (PCA, UMAP, tSNE, ...) will create their own child
#' classes. These parameter objects are intended to be passed alongside the
#' data to reduce to [reduceData()]. Reduction methods return a decomposition
#' (typically a list of matrices/vectors such as `list(u, d, v, ...)`),
#' distinguishing them from [processData()] (same-shape transform),
#' [analyzeData()] (summary stats), and [filterData()] (selection).
#' @slot param list. Named parameters to use with the intended reduction
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass reduceParam
setClass("reduceParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** networkParam ####

#' @title Parameter Classes for Network Construction
#' @name networkParam-class
#' @aliases networkParam
#' @description
#' Utility class that defines a network-construction procedure (kNN, sNN,
#' Delaunay, ...) and any params used in performing it. Packages defining
#' network methods will create their own child classes. These parameter
#' objects are intended to be passed alongside data to [createNetwork()].
#' Network constructors return a graph (edges and optionally weights /
#' distances), distinguishing them from analysis-stage operations such as
#' [processData()], [filterData()], [reduceData()], and [analyzeData()].
#' @slot param list. Named parameters to use with the intended network
#' operation. Accessed and updated via the `$` operator.
#' @exportClass networkParam
setClass("networkParam", contains = "VIRTUAL", slots = list(param = "list"))

# * Param families ####
# Virtual family classes live here, with no methods, so that any package
# (Giotto, GiottoDisk, GiottoConnect, an engine package) can add an engine to
# a family without importing the package that holds the family's methods.

# ** spatAutoCorParam ####

#' @title Spatial autocorrelation parameter family
#' @name spatAutoCorParam-class
#' @description
#' Virtual family class for methods that test each feature for spatial
#' autocorrelation (spatially variable features). Each engine is a concrete
#' subclass with an [analyzeData()] method that returns a `data.table` with
#' one row per tested feature and at least the columns `feats`, `statistic`,
#' `p.value` and `adj.p.value`; engines may add their own columns. Giotto
#' provides Moran's I, Geary's C and binSpect (see `Giotto::spatAutoCorParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass spatAutoCorParam
setClass("spatAutoCorParam", contains = c("VIRTUAL", "analyzeParam"))

# ** markersParam ####

#' @title Marker feature parameter family
#' @name markersParam-class
#' @description
#' Virtual family class for methods that find marker features of groups of
#' cells. Each engine is a concrete subclass with an [analyzeData()] method.
#' The family has no shared result table yet: see each engine's help page.
#' Giotto provides scran and Gini markers (see `Giotto::markersParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass markersParam
setClass("markersParam", contains = c("VIRTUAL", "analyzeParam"))

# ** cccParam ####

#' @title Cell-cell communication parameter family
#' @name cccParam-class
#' @description
#' Virtual family class for methods that infer cell-cell communication
#' (ligand-receptor interactions between cell types). Each engine is a
#' concrete subclass with an [analyzeData()] method. The family has no shared
#' result table yet: see each engine's help page. Giotto provides lrmap (see
#' `Giotto::cccParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass cccParam
setClass("cccParam", contains = c("VIRTUAL", "analyzeParam"))

# ** spatialDomainParam ####

#' @title Spatial domain parameter family
#' @name spatialDomainParam-class
#' @description
#' Virtual family class for methods that find spatial domains: cluster labels
#' that use the cells' spatial neighbours (a spatial network or grid) as well
#' as their values. Each engine is a concrete subclass with a
#' [clusterData()] method that returns a `data.table` with the columns
#' `cell_ID` and `cluster`; to run from a `giotto` object, an engine also
#' defines `clusterData()` on `giotto`, which reads its inputs (values and
#' spatial network) and returns the same table. Unlike the
#' `bluster::BlusterParam` classes, which cluster the rows of a matrix, these
#' need the spatial context. Giotto provides HMRF (see `Giotto::hmrfParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass spatialDomainParam
setClass("spatialDomainParam", contains = "VIRTUAL",
    slots = list(param = "list"))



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