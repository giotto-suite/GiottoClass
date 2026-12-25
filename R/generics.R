#' @include package_imports.R
#' @include classes.R
NULL


# Giotto Object Settings ####
# Methods and documentations found in methods-IDs.R
setGeneric("spatIDs", function(x, ...) standardGeneric("spatIDs"))
setGeneric("spatIDs<-", function(x, ..., value) standardGeneric("spatIDs<-"))
setGeneric("featIDs", function(x, ...) standardGeneric("featIDs"))
# Methods and documentations found in methods-remapIDs.R
# The arguments are checked here, once for every method, including the store
# methods other packages register. Exactly one mode is given.
setGeneric("remapIDs",
    function(x, y, ..., namespace = NULL, rename = NULL,
        ids = c("cell", "feat")) {
        site <- "[remapIDs]"
        if (is.null(namespace) == is.null(rename)) {
            stop(site, " give one of `namespace` or `rename`", call. = FALSE)
        }
        ids <- ids[[1L]]
        checkmate::assert_choice(ids, c("cell", "feat"), .var.name = "ids")
        if (!is.null(namespace)) {
            checkmate::assert_string(namespace, min.chars = 1L)
            if (grepl(.gm_id_sep, namespace, fixed = TRUE)) {
                stop(site, " `namespace` cannot contain '", .gm_id_sep, "'",
                    call. = FALSE)
            }
            if (ids != "cell") {
                stop(site, " only cell IDs take a namespace", call. = FALSE)
            }
        }
        if (!is.null(rename)) .check_rename(rename, site)
        standardGeneric("remapIDs")
    },
    signature = c("x", "y")
)

## instructions ####
# Methods and documentations found in methods-instructions.R
setGeneric(
    "instructions",
    function(gobject, param, ...) standardGeneric("instructions")
)
setGeneric(
    "instructions<-",
    function(gobject, param, initialize, ..., value) {
        standardGeneric("instructions<-")
    }
)

## set defaults ####
# Methods and documentations found in methods-instructions.R
setGeneric(
    "activeSpatUnit",
    function(gobject, ...) standardGeneric("activeSpatUnit")
)
setGeneric(
    "activeSpatUnit<-",
    function(gobject, ..., value) standardGeneric("activeSpatUnit<-")
)



# Object creation ####
setGeneric(
    "createGiottoPoints",
    function(x, ...) standardGeneric("createGiottoPoints")
)
setGeneric(
    "createGiottoPolygon",
    function(x, ...) standardGeneric("createGiottoPolygon")
)


# Object reconnection ####
# Some objects may operate base on on-disk files.
setGeneric("reconnect", function(x, ...) standardGeneric("reconnect"))

# copy() S4 generic ####
setGeneric("copy",
    function(x) standardGeneric("copy"),
    useAsDefault = data.table::copy
)

# lazy operations ####
setGeneric("doDeferred", function(x, ...) standardGeneric("doDeferred"))

# Object Characteristics ####

## nrow() S4 generic ####
if (!isGeneric("nrow")) setOldClass("nrow")
if (!isGeneric("ncol")) setOldClass("ncol")
if (!isGeneric("dim")) setOldClass("dim")

## colnames and rownames generics ####
if (!isGeneric("colnames")) setOldClass("colnames")
if (!isGeneric("rownames")) setOldClass("rownames")

# The verb generics (processData, filterData, reduceData, clusterData,
# analyzeData, createNetwork) are GiottoGenerics', imported in
# imports-GiottoGenerics.R and not re-exported (adr/0020). GiottoClass's
# methods of them are documented on these pages.

#' @title Data Processing methods in GiottoClass
#' @name processData-methods
#' @description Methods of [GiottoGenerics::processData()] for GiottoClass's
#' data classes and params. On a `giotto` object, `key =` names the input
#' (see [gkey()]) and the processed values are written back.
#' @param x a data object
#' @param param a [GiottoGenerics::processParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns An object of the same class containing the processed values
NULL

#' @title Data Analysis methods in GiottoClass
#' @name analyzeData-methods
#' @description Methods of [GiottoGenerics::analyzeData()] for GiottoClass's
#' data classes: the arithmetic summaries other packages build on
#' ([featStatsParam-class], [cellStatsParam-class]) and
#' [labelProportionsParam-class].
#' @param x a data object
#' @param param a [GiottoGenerics::analyzeParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A `data.table` of computed values or summary statistics
NULL

#' @title Create a Network: methods in GiottoClass
#' @name createNetwork-methods
#' @description Methods of [GiottoGenerics::createNetwork()] for GiottoClass's
#' network params, on a matrix, [spatLocsObj-class], [dimObj-class],
#' [exprObj-class] or [giotto-class] object.
#' @param x a data object
#' @param param a [GiottoGenerics::networkParam-class]-inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A network. Concrete type depends on the Param's `output` slot
#' and any supplied `backend`: `"data.table"` of edges, `igraph`, or a
#' GiottoDisk `parquetEdgeStore`.
NULL

# spatial operations ####
setGeneric(
    "calculateOverlap",
    function(x, y, ...) standardGeneric("calculateOverlap")
)
setGeneric(
    "overlapToMatrix",
    function(x, ...) standardGeneric("overlapToMatrix")
)

# Methods and documentations found in methods-spatShift.R

setGeneric("spatShift", function(x, ...) standardGeneric("spatShift"))
setGeneric("affine", function(x, y, ...) standardGeneric("affine"))
setGeneric("shear", function(x, ...) standardGeneric("shear"))
setGeneric("XY", function(x, ...) standardGeneric("XY"))
setGeneric("XY<-", function(x, ..., value) standardGeneric("XY<-"))
setGeneric("settleGeom", function(x, ...) standardGeneric("settleGeom"))
setGeneric("combineGeom", function(x, ...) standardGeneric("combineGeom"))
setGeneric("splitGeom", function(x, ...) standardGeneric("splitGeom"))


# Methods and documentations found in methods-overlaps.R
setGeneric("overlaps", function(x, ...) standardGeneric("overlaps"))


# Methods and documentations found in methods-relate.R
setGeneric(
    "spatRelate",
    function(x, y, relation = "intersects", ...) standardGeneric("spatRelate")
)



# Giotto subnesting ####
# All methods and documentations found in methods-nesting.R

## prov() S4 generic ####
setGeneric("prov", function(x) standardGeneric("prov"))
setGeneric("prov<-", function(x, value) standardGeneric("prov<-"))

## spatUnit() S4 generic ####
setGeneric("spatUnit", function(x) standardGeneric("spatUnit"))
setGeneric("spatUnit<-", function(x, ..., value) standardGeneric("spatUnit<-"))

## featType() S4 generic ####
setGeneric("featType", function(x) standardGeneric("featType"))
setGeneric("featType<-", function(x, ..., value) standardGeneric("featType<-"))

## objName() generic ####
setGeneric("objName", function(x) standardGeneric("objName"))
setGeneric("objName<-", function(x, value) standardGeneric("objName<-"))

## objManifest() generic ####
# Documentation and methods found in manifest.R
setGeneric("objManifest", function(x, ...) standardGeneric("objManifest"))

## objHistory() generic ####
# Documentation and methods found in function_logging.R
setGeneric("objHistory", function(x, ...) standardGeneric("objHistory"))

## methodCitation() generic ####
# Documentation and methods found in citations.R
setGeneric("methodCitation", function(x, ...) standardGeneric("methodCitation"))

## fingerprint_data() generic ####
# Documentation and methods found in manifest.R
setGeneric("fingerprint_data",
    function(x, ...) standardGeneric("fingerprint_data"))

## setGiotto() generic ####
setGeneric("setGiotto", function(gobject, x, ...) standardGeneric("setGiotto"))

## valuesCarrier() generic ####
# Documentation and methods found in methods-valuesCarrier.R
setGeneric("valuesCarrier",
    function(coordinator, output, ...) standardGeneric("valuesCarrier"))


# coerce ####
setGeneric("as.sf", function(x, ...) standardGeneric("as.sf"))
setGeneric("as.sp", function(x, ...) standardGeneric("as.sp"))
setGeneric("as.stars", function(x, ...) standardGeneric("as.stars"))
setGeneric("as.terra", function(x, ...) standardGeneric("as.terra"))
