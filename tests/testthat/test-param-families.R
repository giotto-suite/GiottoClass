test_that("spatAutoCorParam is a virtual analyzeParam family with no methods", {
    def <- methods::getClass("spatAutoCorParam")
    expect_true(def@virtual)
    expect_true(methods::extends("spatAutoCorParam", "analyzeParam"))
    # the family carries no analyzeData method of its own in GiottoClass, so
    # an engine never inherits another engine's arithmetic
    m <- methods::existsMethod("analyzeData",
        c("ANY", "spatAutoCorParam"), where = asNamespace("GiottoClass"))
    expect_false(m)
})

test_that("markersParam and cccParam are virtual analyzeParam families", {
    for (cl in c("markersParam", "cccParam")) {
        expect_true(methods::getClass(cl)@virtual)
        expect_true(methods::extends(cl, "analyzeParam"))
        expect_false(methods::existsMethod("analyzeData", c("ANY", cl),
            where = asNamespace("GiottoClass")))
    }
})

test_that("spatialDomainParam is a virtual clusterData family, not bluster's", {
    def <- methods::getClass("spatialDomainParam")
    expect_true(def@virtual)
    expect_false(methods::extends("spatialDomainParam", "BlusterParam"))
    expect_false(methods::existsMethod("clusterData",
        c("ANY", "spatialDomainParam"), where = asNamespace("GiottoClass")))
    # an engine gets the `$` accessors of the family
    setClass("toyDomainParam", contains = "spatialDomainParam",
        where = globalenv())
    on.exit(methods::removeClass("toyDomainParam", where = globalenv()))
    p <- new("toyDomainParam", param = list(k = 3L))
    expect_identical(p$k, 3L)
    p$k <- 5L
    expect_identical(p$k, 5L)
})
