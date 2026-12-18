test_that("setGiotto(list) restores init options when an item fails", {
    op <- options(giotto.init = TRUE, giotto.check_valid = TRUE)
    on.exit(options(op), add = TRUE)

    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    ex <- getExpression(g)
    expect_error(setGiotto(g, list(ex, "not a subobject"), verbose = FALSE))

    expect_true(getOption("giotto.init"))
    expect_true(getOption("giotto.check_valid"))
})

test_that("setters refuse an argument they do not take", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    ex <- getExpression(g)
    expect_error(setExpression(g, ex, name = "x", nmae = "y"),
        "\\[setExpression\\] unused argument: `nmae`")
    expect_error(setExpression(g, ex, name = "x", nmae = "y", provenence = 1),
        "unused arguments: `nmae`, `provenence`")
    # an old argument name is named, not swallowed into a missing `x`
    expect_error(setSpatialLocations(g, name = "u",
        spatlocs = getSpatialLocations(g)),
        "\\[setSpatialLocations\\] unused argument: `spatlocs`")
    expect_no_error(setExpression(g, ex, name = "x", verbose = FALSE))
})
