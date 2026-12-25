# The verb generics and param families live in GiottoGenerics, which an
# engine package can import without the rest of GiottoClass (adr/0020).
# GiottoClass imports them for its own methods and does not re-export them:
# they are an extension API, kept out of what library(Giotto) attaches.

#' @importFrom GiottoGenerics processData filterData reduceData clusterData
#' @importFrom GiottoGenerics analyzeData createNetwork
#' @importClassesFrom GiottoGenerics processParam analyzeParam filterParam
#' @importClassesFrom GiottoGenerics reduceParam networkParam spatAutoCorParam
#' @importClassesFrom GiottoGenerics markersParam cccParam spatialDomainParam
#' @importMethodsFrom GiottoGenerics $ $<- [ [<-
NULL
