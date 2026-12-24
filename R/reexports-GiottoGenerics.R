# The verb generics and param families live in GiottoGenerics, which an
# engine package can import without the rest of GiottoClass (adr/0020).
# Re-exported here, as the same objects, so that `GiottoClass::reduceData()`
# and methods or subclasses registered through GiottoClass keep working.

#' @importFrom GiottoGenerics processData
#' @export
GiottoGenerics::processData
#' @importFrom GiottoGenerics filterData
#' @export
GiottoGenerics::filterData
#' @importFrom GiottoGenerics reduceData
#' @export
GiottoGenerics::reduceData
#' @importFrom GiottoGenerics clusterData
#' @export
GiottoGenerics::clusterData
#' @importFrom GiottoGenerics analyzeData
#' @export
GiottoGenerics::analyzeData
#' @importFrom GiottoGenerics createNetwork
#' @export
GiottoGenerics::createNetwork

#' @title Param families re-exported from GiottoGenerics
#' @name GiottoGenerics-families
#' @aliases processParam-class analyzeParam-class filterParam-class reduceParam-class networkParam-class spatAutoCorParam-class markersParam-class cccParam-class spatialDomainParam-class
#' @description
#' The virtual param family classes are defined in \pkg{GiottoGenerics} and
#' re-exported by GiottoClass. See their documentation there:
#' [GiottoGenerics::processParam-class], [GiottoGenerics::analyzeParam-class],
#' [GiottoGenerics::filterParam-class], [GiottoGenerics::reduceParam-class],
#' [GiottoGenerics::networkParam-class],
#' [GiottoGenerics::spatAutoCorParam-class],
#' [GiottoGenerics::markersParam-class], [GiottoGenerics::cccParam-class] and
#' [GiottoGenerics::spatialDomainParam-class].
#' @keywords internal
#' @importClassesFrom GiottoGenerics processParam analyzeParam filterParam
#' @importClassesFrom GiottoGenerics reduceParam networkParam spatAutoCorParam
#' @importClassesFrom GiottoGenerics markersParam cccParam spatialDomainParam
#' @importMethodsFrom GiottoGenerics $ $<- [ [<-
#' @exportClass processParam analyzeParam filterParam reduceParam networkParam
#' @exportClass spatAutoCorParam markersParam cccParam spatialDomainParam
NULL
