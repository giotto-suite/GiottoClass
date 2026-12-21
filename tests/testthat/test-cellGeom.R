describe("spatLocsObj as a cellGeom", {
    dt <- data.table::data.table(
        cell_ID = c("a", "b", "c"), sdimx = c(0, 1, 2), sdimy = c(0, 1, 2)
    )

    it("is a cellGeom", {
        sl <- createSpatLocsObj(dt, verbose = FALSE)
        expect_true(methods::is(sl, "cellGeom"))
    })

    it("holds a store in place of a data.table", {
        store <- structure(list(), class = "dataStore")
        sl <- new("spatLocsObj", name = "raw", spat_unit = "cell",
            coordinates = store)
        expect_true(validObject(sl))
        expect_identical(sl[], store)
        # copy() leaves a store alone
        expect_identical(copy(sl)[], store)
    })

    it("refuses coordinates that are neither a table nor a store", {
        expect_error(
            new("spatLocsObj", name = "raw", coordinates = list(1)),
            "data.table or a store"
        )
    })

    it("loads from objects saved before it was one", {
        sl <- GiottoData::loadSubObjectMini("spatLocsObj")
        expect_true(validObject(sl))
        expect_true(methods::is(sl, "cellGeom"))
    })
})
