
# OLDCLASS ####
setOldClass("giottoInstructions")

# MISC ####
## * Define class unions ####

setClassUnion("nullOrChar", c("NULL", "character"))
setClassUnion("nullOrList", c("NULL", "list"))
setClassUnion("nullOrInstructions", c("nullOrList", "giottoInstructions"))
setClassUnion("nullOrDatatable", c("NULL", "data.table"))
setClassUnion("nullOrLogical", c("NULL", "logical"))

#' @title allMatrix
#' @name allMatrix-class
#' @aliases allMatrix
#' @description
#' Class union of the matrix representations that expression-type methods
#' dispatch on: base `matrix` and \pkg{Matrix} classes, plus `DelayedArray`
#' and \pkg{BPCells} `IterableMatrix` when those packages are installed. The
#' optional members are added at load time (see `zzz.R`), so this package
#' does not depend on either.
#' @exportClass allMatrix
setClassUnion("allMatrix", members = c("matrix", "Matrix"))

#' @title gIndex
#' @description
#' class for handling indices similar to `index` class from \pkg{Matrix}
#' simple class union (setClassUnion) of "numeric", "logical" and "character".
#' @keywords internal
#' @noRd
setClassUnion("gIndex", c("numeric", "logical", "character"))

# ** gAny Class ####
#' @title gAny virtual class
#' @description
#' Base extension point for giotto-compatible analysis objects. Acts purely as
#' a dispatch tag, so shared-domain methods (expression, dim reduction, NN
#' networks, cell metadata, etc.) are written once via
#' `setMethod("foo", "gAny", ...)` and apply to every container that opts in.
#'
#' Defines no slots. A subclass is free to represent shared concepts however it
#' likes, and `gAny`-level methods reach them through accessor generics rather
#' than direct slot access. That is what lets a container participate in the
#' shared-domain API without inheriting `giotto`'s spatial slots — and without
#' spatial-domain methods silently falling through to slots it does not have.
#' An unimplemented method fails loudly via no-method dispatch instead.
#'
#' Exported so that analysis packages can attach their container-level
#' methods to `gAny` too, covering `giotto` and `giottoMulti` with one method.
#' @name gAny-class
#' @keywords internal
#' @exportClass gAny
setClass(
    "gAny",
    contains = "VIRTUAL"
)

# ** giottoSubobject Class ####
#' @keywords internal
#' @noRd
setClass(
    "giottoSubobject",
    contains = "VIRTUAL"
)

# ** gdtData Class ####
#' @description
#' umbrella class for referring to Giotto's normal data.table-based slots for
#' extraction purposes
#' @keywords internal
#' @noRd
setClass(
    "gdtData",
    contains = "VIRTUAL"
)


# ** nameData Class ####
#' @keywords internal
#' @noRd
setClass("nameData",
    contains = "VIRTUAL",
    slots = list(name = "character"),
    prototype = prototype(name = NA_character_)
)

# ** exprData Class ####
#' Basic class for classes with expression information
#' @keywords internal
#' @noRd
setClass("exprData",
    contains = "VIRTUAL",
    slots = list(exprMat = "ANY"),
    prototype = prototype(exprMat = NULL)
)



# ** coordData Class ####
#' Basic class for classes with coordinate information
#'
#' @description
#' The coordinates are a `data.table` in memory or a store (for example a
#' {GiottoDisk} parquet store) on disk-backed objects. Basic generic operators
#' for retrieval and setting work as they do on a `data.table`.
#'
#' @keywords internal
#' @noRd
setClass("coordData",
    contains = c("VIRTUAL", "gdtData"),
    slots = list(coordinates = "ANY"),
    prototype = prototype(coordinates = data.table::data.table())
)





# setClass('coordDataMT',
#          slots = list(coordinates = 'matrix'),
#          prototype = prototype(coordinates = matrix()))


# ** metaData Class ####
#' Basic class for classes with metadata information
#'
#' @description
#' Classes that inherit from this class will contain a metadata slot that
#' stores information in a data.table and should work similarly to data.table
#' when interacting with some basic generic operators for data retrieval and
#' setting
#' @keywords internal
#' @noRd
setClass("metaData",
    contains = c("VIRTUAL", "gdtData"),
    slots = list(
        metaDT = "data.table",
        col_desc = "character"
    ),
    prototype = methods::prototype(
        metaDT = data.table::data.table(),
        col_desc = NA_character_
    )
)





# ** enrData ####
#' enrData
#' @keywords internal
#' @noRd
setClass("enrData",
    contains = c("VIRTUAL", "gdtData"),
    slots = list(
        method = "character",
        enrichDT = "nullOrDatatable"
    ),
    prototype = methods::prototype(
        method = NA_character_,
        enrichDT = NULL
    )
)





# ** nnData ####
#' @keywords internal
#' @noRd
setClass("nnData",
    contains = "VIRTUAL",
    slots = list(
        nn_type = "character",
        network = "ANY"
    ),
    prototype = methods::prototype(
        nn_type = NA_character_,
        network = NULL
    )
)


# ** spatNetData ####
#' @keywords internal
#' @noRd
setClass("spatNetData",
    contains = "VIRTUAL",
    slots = list(
        method = "character",
        parameters = "ANY",
        outputObj = "ANY",
        network = "ANY",
        unfiltered = "ANY",
        cellShapeObj = "ANY"
    ),
    prototype = methods::prototype(
        method = NA_character_,
        parameters = NULL,
        outputObj = NULL,
        network = NULL,
        unfiltered = NULL,
        cellShapeObj = NULL
    )
)




# ** spatGridData ####
#' @keywords internal
#' @noRd
setClass("spatGridData",
    contains = "VIRTUAL",
    slots = list(
        method = "character",
        parameters = "ANY",
        gridDT = "nullOrDatatable"
    ),
    prototype = prototype(
        method = NA_character_,
        parameters = NULL,
        gridDT = NULL
    )
)





# ** provData Class ####
#' Basic class for classes with provenance information.
#'
#' @description
#' This kind of information is necessary when generating data that is
#' aggregated from multiple original sources of raw information. This could
#' refer to situations such as when producing cellxfeature expression matrices
#' from subcellular transcript information and polygons that are provided as
#' multiple z layers. Provenance is Giotto's method of mapping this aggregated
#' information back to the original z layers that were used in its generation.
#'
#' @keywords internal
#' @noRd
setClass("provData",
    contains = "VIRTUAL",
    slots = list(provenance = "ANY"),
    prototype = prototype(provenance = NULL)
)



# ** spatData Class ####
#' Basic class for classes with spatial information
#'
#' @description
#' Classes that inherit from this class will contain a spat_unit slot that
#' describes which spatial unit the data belongs to. This is most relevant
#' to aggregated information. Subcellular information such as poly data
#' in \code{spatial_info} slot essentially define their own spatial units.
#' Within slots that deal with classes that contain spatData,
#' there is a nesting structure that first nests by spatial unit.
#' @keywords internal
#' @noRd
setClass("spatData",
    contains = c("provData", "VIRTUAL"),
    slots = list(spat_unit = "character"), # not allowed to be NULL
    prototype = prototype(spat_unit = NA_character_)
)



# ** featData Class ####
#' @title Basic class for classes with feature information
#'
#' @description
#' Features in Giotto are a blanket term for any features that are detected,
#' covering modalities such as, but not limited to rna, protein, ATAC, and
#' even QC probes. Classes that inherit from this class will contain a
#' feat_type slot that describes which feature type the data is. Within slots
#' that deal with classes that contain featData, there is a nesting structure
#' that usually first nests by spatial unit and then by feature type.
#' @keywords internal
#' @noRd
setClass("featData",
    contains = "VIRTUAL",
    slots = list(feat_type = "character"), # not allowed to be NULL
    prototype = prototype(feat_type = NA_character_)
)

# ** spatFeatData ####
#' @description Superclass for classes that contain both spatial and feature
#' data
#' @keywords internal
#' @noRd
setClass("spatFeatData",
         contains = c("spatData", "featData", "VIRTUAL")
)

# ** miscData Class ####
#' @title Basic class for additional miscellaneous information
#'
#' @description
#' Classes (such as dimObj) that can hold information from multiple types of
#' methods use the misc slot to hold additional information specific to each
#' method. Information may be stored within as S3 structures.
#' @returns slot for miscellaneous information
#' @examples
#' g <- GiottoData::loadSubObjectMini("dimObj")
#'
#' slot(g, "misc")
setClass("miscData",
    contains = "VIRTUAL",
    slots = list(misc = "ANY"),
    prototype = prototype(misc = NULL)
)


# ** terraVectData Class ####
#' @title Basic class for terra SpatVector-based objects
#' @description
#' Classes that inherit from this class will contain a spatVector slot meant to
#' hold and work with terra SpatVector objects
#' @returns object with spatVector slot
terraVectData <- setClass(
    "terraVectData",
    contains = "VIRTUAL",
    slots = list(spatVector = "ANY"),
    prototype = prototype(spatVector = NULL)
)



# ** cellGeom Class ####
#' @title Cell geometry
#' @name cellGeom-class
#' @aliases cellGeom
#' @description
#' Virtual class for what a spatial unit's cells are and where: every cell
#' geometry has a cell ID and a point per cell. `spatLocsObj` holds the points
#' only; `giottoPolygon` an outline per cell as well (adr/0020).
#' @returns cellGeom
#' @keywords internal
#' @exportClass cellGeom
setClass("cellGeom",
    contains = c("VIRTUAL", "nameData", "spatData", "giottoSubobject")
)
