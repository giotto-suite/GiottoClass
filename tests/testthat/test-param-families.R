test_that("the verb generics are GiottoGenerics', re-exported as the same objects", {
    for (g in c("processData", "filterData", "reduceData", "clusterData",
        "analyzeData", "createNetwork")) {
        expect_identical(getExportedValue("GiottoClass", g),
            getExportedValue("GiottoGenerics", g))
    }
})

test_that("the param families are GiottoGenerics' classes, exported here too", {
    fams <- c("processParam", "analyzeParam", "filterParam", "reduceParam",
        "networkParam", "spatAutoCorParam", "markersParam", "cccParam",
        "spatialDomainParam")
    exported <- getNamespaceExports("GiottoClass")
    for (cl in fams) {
        expect_identical(methods::getClass(cl)@package, "GiottoGenerics")
        expect_true(paste0(".__C__", cl) %in% exported)
    }
})

test_that("GiottoClass carries no method on a family class itself", {
    # an engine never inherits another engine's arithmetic
    for (x in list(c("analyzeData", "spatAutoCorParam"),
        c("analyzeData", "markersParam"), c("analyzeData", "cccParam"),
        c("clusterData", "spatialDomainParam"))) {
        expect_false(methods::existsMethod(x[[1L]], c("ANY", x[[2L]]),
            where = asNamespace("GiottoClass")))
    }
})

test_that("GiottoClass's engines keep the families' `$` accessors", {
    p <- kNNNetworkParam(k = 7L)
    expect_identical(p$k, 7L)
    p$k <- 9L
    expect_identical(p$k, 9L)
    expect_true("k" %in% utils::.DollarNames(p, ""))
})
