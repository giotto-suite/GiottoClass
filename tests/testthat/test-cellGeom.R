describe("spatLocsObj as a cellGeom", {
    dt <- data.table::data.table(
        cell_ID = c("a", "b", "c"), x_index = c(0, 1, 2), y_index = c(0, 1, 2)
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
        sl <- methods::initialize(GiottoData::loadSubObjectMini("spatLocsObj"))
        expect_true(validObject(sl))
        expect_true(methods::is(sl, "cellGeom"))
    })
})

describe("spatial location columns before 0.9.1", {
    old_dt <- function() data.table::data.table(
        cell_ID = c("a", "b", "c"), sdimx = c(0, 1, 2), sdimy = c(0, 2, 1)
    )
    # a spatLocsObj as saved before the rename: validity is not run on load
    legacy <- function() {
        sl <- createSpatLocsObj(old_dt(), verbose = FALSE)
        sl@coordinates <- old_dt()
        sl
    }

    it("are renamed by initialize()", {
        sl <- methods::initialize(legacy())
        expect_named(sl[], c("cell_ID", "x_index", "y_index"))
        expect_true(validObject(sl))
    })

    it("are renamed by updateGiottoObject()", {
        g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
        su <- names(g@spatial_locs)[[1]]
        dt <- data.table::copy(g@spatial_locs[[su]][[1]][])
        data.table::setnames(dt, c("x_index", "y_index"), c("sdimx", "sdimy"))
        g@spatial_locs[[su]][[1]]@coordinates <- dt
        .gversion(g) <- numeric_version("0.9.0")

        g <- updateGiottoObject(g)
        expect_true(all(c("x_index", "y_index") %in%
            names(g@spatial_locs[[su]][[1]][])))
    })

    it("are renamed in a giottoMulti's children", {
        g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
        mg <- createGiottoMulti(list(a = g))
        child <- mg@objects$a
        su <- names(child@spatial_locs)[[1]]
        dt <- data.table::copy(child@spatial_locs[[su]][[1]][])
        data.table::setnames(dt, c("x_index", "y_index"), c("sdimx", "sdimy"))
        child@spatial_locs[[su]][[1]]@coordinates <- dt
        .gversion(child) <- numeric_version("0.9.0")
        mg@objects$a <- child

        mg <- methods::initialize(mg)
        expect_true(all(c("x_index", "y_index") %in%
            names(mg@objects$a@spatial_locs[[su]][[1]][])))
    })

    it("are renamed when set", {
        g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
        sl <- getSpatialLocations(g)
        dt <- data.table::copy(sl[])
        data.table::setnames(dt, c("x_index", "y_index"), c("sdimx", "sdimy"))
        sl@coordinates <- dt
        g <- setSpatialLocations(g, sl, verbose = FALSE)
        expect_true(all(c("x_index", "y_index") %in%
            names(getSpatialLocations(g)[])))
    })

    it("still select dimensions by their old names", {
        expect_identical(
            .net_dims(c("x_index", "y_index"), c("sdimx", "sdimy"), "all"),
            c("x_index", "y_index")
        )
    })

    it("leave the network edge table's column names alone", {
        sl <- methods::initialize(legacy())
        edges <- data.table::data.table(from = "a", to = "b")
        out <- .attach_edge_coords(edges, sl[])
        expect_true(all(c("sdimx_begin", "sdimy_begin", "sdimx_end",
            "sdimy_end") %in% names(out)))
    })
})

test_that("smoothGiottoPolygons() keeps the cells' stored points", {
    g <- GiottoData::loadSubObjectMini("giottoPolygon")[1:20]
    s <- suppressMessages(smoothGiottoPolygons(g))
    cols <- c("poly_ID", "x_index", "y_index")
    expect_identical(s[][, cols, with = FALSE], g[][, cols, with = FALSE])
    expect_false(identical(s[]$geom, g[]$geom))
})
