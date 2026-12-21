# Tests for giottoView + giottoSpace classes, the resolver engine, and
# the JIT view/space integration in getters.
#
# silence deprecated internal functions
rlang::local_options(lifecycle_verbosity = "quiet")
options("giotto.use_conda" = FALSE)

# There is no constructor: a view is created by recording a step onto a
# name. An EMPTY recipe therefore has no call that produces it, and is only
# interesting to tests asserting that an empty recipe resolves to identity.
# Build the plain `as.list()` form, which also exercises the setter's
# coercion and validator.
.empty_view <- function() {
    list(steps = list())
}

# fixture — visium mini with leiden clusters in metadata
.fixture_giotto <- function() {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    updateGiottoObject(g)
}

# fixture — two-sample giottoMulti with each child's cells under distinct
# local IDs (s2_* in the second child) so global IDs are unambiguous.
.fixture_gmulti <- function() {
    g1 <- .fixture_giotto()
    g2 <- .fixture_giotto()
    cm2 <- pDataDT(g2)
    new_ids <- paste0("s2_", cm2$cell_ID)
    g2@cell_metadata$cell$rna@metaDT$cell_ID <- new_ids
    sl <- g2@spatial_locs$cell$raw
    sl@coordinates$cell_ID <- new_ids
    g2@spatial_locs$cell$raw <- sl
    sv <- g2@spatial_info$cell@spatVector
    sv$poly_ID <- new_ids
    g2@spatial_info$cell@spatVector <- sv
    g2@spatial_info$cell@unique_ID_cache <- new_ids
    e <- g2@expression$cell$rna$raw
    colnames(e@exprMat) <- new_ids
    g2@expression$cell$rna$raw <- e
    g2@cell_ID$cell <- new_ids
    createGiottoMulti(list(a = g1, b = g2))
}


# samples a gmulti spatial read covers: a per-sample list's names, or the
# `sample::` prefixes of a folded (combinedSpace) read
.samples_of <- function(sl) {
    if (inherits(sl, "spatLocsObj")) {
        return(sort(unique(sub("::.*", "", sl[]$cell_ID))))
    }
    sort(names(sl))
}


# --- giottoView class ------------------------------------------------------

test_that("recording onto an unused name creates the view", {
    g <- giotto()
    expect_length(giottoViews(g), 0L)
    g <- subset(g, cluster == "A", view = "v")
    expect_identical(giottoViews(g), "v")
    v <- giottoView(g, "v")
    expect_s4_class(v, "giottoView")
    expect_length(v, 1L)
    expect_identical(names(v), "filter")
})

test_that("the containers are classes; the steps are plain lists", {
    # Q7 put the serialization guarantees on the STEPS, which is why the
    # container can be a class without giving them up.
    expect_s4_class(giottoView(
        subset(giotto(), x > 0, view = "v"), "v"), "giottoView")
    expect_s4_class(giottoSpace(
        spatShift(giotto(), dx = 1, space = "s"), "s"), "giottoSpace")
})

test_that("subset() records a filter step", {
    g <- subset(giotto(), cluster == "A", view = "v")
    steps <- giottoView(g, "v")@steps
    expect_length(steps, 1L)
    expect_identical(steps[[1L]]$type, "filter")
    expect_identical(steps[[1L]]$predicate, 'cluster == "A"')
})

test_that("subset() records the scope args spatValues will receive", {
    g <- subset(giotto(), x > 0, spat_unit = "cell", feat_type = "rna",
        view = "v")
    sa <- giottoView(g, "v")@steps[[1L]]$scope_args
    expect_identical(sa$spat_unit, "cell")
    expect_identical(sa$feat_type, "rna")
})

test_that("scope args are limited to what spatValues accepts", {
    # `spatValues()` pulls named values out of slots; it has no notion of
    # negation or of an id vector, so recording one would only fail later,
    # inside spatValues, far from this call.
    expect_error(subset(giotto(), x > 0, view = "v", nonsense = 1),
        "cannot record")
})

test_that("negate folds into the predicate rather than becoming a field", {
    # matches the eager path, which does `sub_s <- call(\"!\", sub_s)`
    g <- subset(giotto(), cluster == "A", negate = TRUE, view = "v")
    step <- giottoView(g, "v")@steps[[1L]]
    expect_identical(step$predicate, '!cluster == "A"')
    expect_null(step$negate)
    # `!` binds looser than `==` in R, so the deparsed form re-parses with
    # the negation still outside the comparison
    expect_identical(str2lang(step$predicate),
        quote(!cluster == "A"))
})

test_that("crop() records a crop step", {
    g <- crop(giotto(), c(0, 100, 0, 100), view = "v")
    steps <- giottoView(g, "v")@steps
    expect_length(steps, 1L)
    expect_identical(steps[[1L]]$type, "crop")
    # Q7: numeric extents are normalized to WKT at record time, so the
    # terra (xmin, xmax, ymin, ymax) convention is applied exactly once
    expect_type(steps[[1L]]$region, "character")
    expect_equal(terra::ext(terra::vect(steps[[1L]]$region))[],
        terra::ext(c(0, 100, 0, 100))[])
    expect_identical(steps[[1L]]$relation, "intersects")
})

test_that("crop() with custom relation records it", {
    g <- crop(giotto(), c(0, 100, 0, 100), relation = "within", view = "v")
    expect_identical(giottoView(g, "v")@steps[[1L]]$relation, "within")
})

test_that("crop() with polygon region works", {
    poly <- terra::vect(rbind(
        c(4000, -5000), c(5500, -5000),
        c(5500, -3500), c(4000, -3500),
        c(4000, -5000)
    ), type = "polygons")
    g <- crop(giotto(), poly, view = "v")
    step <- giottoView(g, "v")@steps[[1L]]
    expect_identical(step$type, "crop")
    # SpatVector polygon regions are normalized to WKT at ingest so the
    # recipe is serializable (no live C++ pointer). See methods-view.R
    # .normalize_crop_region.
    expect_type(step$region, "character")
})

test_that("resolve with polygon crop narrows by region", {
    g <- .fixture_giotto()
    # build a polygon equivalent to a known extent
    poly <- terra::vect(rbind(
        c(4000, -5000), c(5500, -5000),
        c(5500, -3500), c(4000, -3500),
        c(4000, -5000)
    ), type = "polygons")
    # expected: cells whose centroid is within the polygon's AABB
    sl <- getSpatialLocations(g, output = "data.table")
    expected <- sum(sl$x_index >= 4000 & sl$x_index <= 5500 &
                    sl$y_index >= -5000 & sl$y_index <= -3500)

    g <- crop(g, poly, view = "poly_crop")
    g2 <- resolveRecipe(g, view = "poly_crop")
    expect_equal(nrow(pDataDT(g2)), expected)
})

test_that("resolve with a crop clips giottoBinPoints", {
    m <- Matrix::sparseMatrix(i = c(1L, 1L, 2L, 1L), j = 1:4, x = c(3, 2, 5, 4),
                              dims = c(2L, 4L),
                              dimnames = list(c("g1", "g2"), paste0("b", 1:4)))
    sl <- createSpatLocsObj(data.table::data.table(
        cell_ID = paste0("b", 1:4), x_index = c(0.5, 1.5, 1, 3),
        y_index = c(1, 1, 0.5, 1)), verbose = FALSE)
    gbp <- createGiottoBinPoints(createExprObj(m), sl, feat_type = "rna")
    g <- setGiotto(giotto(), gbp, verbose = FALSE)

    g <- crop(g, c(0, 2, 0, 2), view = "v")
    g2 <- resolveRecipe(g, view = "v")
    bp <- getFeatureInfo(g2, return_giottoPoints = TRUE)
    expect_s4_class(bp, "giottoBinPoints")
    expect_equal(nrow(bp), nrow(crop(gbp, terra::ext(c(0, 2, 0, 2)))))
    expect_lt(nrow(bp), nrow(gbp))
})

test_that("subset(samples = ) records a samples step", {
    g <- subset(giotto(), samples = c("a", "b"), view = "v")
    steps <- giottoView(g, "v")@steps
    expect_length(steps, 1L)
    expect_identical(steps[[1L]]$type, "samples")
    expect_identical(steps[[1L]]$samples, c("a", "b"))
})

test_that("steps append in call order onto one name", {
    g <- giotto()
    g <- subset(g, x > 0, view = "v")
    g <- crop(g, c(0, 100, 0, 100), view = "v")
    g <- subset(g, samples = "a", view = "v")
    steps <- giottoView(g, "v")@steps
    expect_length(steps, 3L)
    expect_identical(vapply(steps, function(s) s$type, character(1L)),
        c("filter", "crop", "samples"))
})


# --- space recipes ---------------------------------------------------------

test_that("recording onto an unused name creates the space", {
    g <- spatShift(giotto(), dx = 10, space = "s")
    expect_identical(giottoSpaces(g), "s")
    s <- giottoSpace(g, "s")
    expect_s4_class(s, "giottoSpace")
    expect_identical(s@name, "s")
    # naming an unused space declares a PER-SAMPLE one. The kind decides
    # job size, and only the per-sample size round-trips: it writes one
    # artifact per child, the shape reading per child returns.
    expect_s4_class(s, "perSampleSpace")
    # a plain giotto has no child names, so the recipe mentions nobody and
    # the step is unscoped, which is how it reaches the one sample there is
    expect_identical(names(s), character())
    expect_length(s, 1L)
    expect_identical(s[[NA_character_]][[1L]]$op, "spatShift")
    expect_null(s@steps[[1L]]$samples)
})

test_that("transform generics record onto a named space", {
    M <- diag(c(1, 1, 1))
    g <- giotto()
    g <- spin(g, 30, space = "s")
    g <- affine(g, M, space = "s")
    g <- spatShift(g, dx = 10, space = "s")
    steps <- giottoSpace(g, "s")@steps
    expect_length(steps, 3L)
    expect_identical(vapply(steps, function(x) x$op, character(1L)),
        c("spin", "affine", "spatShift"))
})

test_that("spin/affine record (0,0) anchor by default", {
    g <- spin(giotto(), 45, space = "s")
    args <- giottoSpace(g, "s")[[1L]]$args
    expect_equal(args$x0, 0)
    expect_equal(args$y0, 0)
})

test_that("user-supplied anchor overrides default", {
    g <- spin(giotto(), 45, x0 = 100, y0 = 200, space = "s")
    args <- giottoSpace(g, "s")[[1L]]$args
    expect_equal(args$x0, 100)
    expect_equal(args$y0, 200)
})


# --- samples= is the gmulti-only replacement for `+` -----------------------

test_that("samples= keys transforms per child, replacing `+`", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spatShift(mg, dx = 8000, space = "atlas", samples = "b")
    s <- giottoSpace(mg, "atlas")
    expect_identical(names(s), c("a", "b"))
    expect_length(s[["a"]], 1L)
    expect_length(s[["b"]], 1L)
    expect_identical(s[["a"]][[1L]]$op, "spin")
    expect_identical(s[["b"]][[1L]]$op, "spatShift")
})

test_that("recording twice against one sample concatenates in order", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spatShift(mg, dx = 10, space = "atlas", samples = "a")
    steps <- giottoSpace(mg, "atlas")[["a"]]
    expect_length(steps, 2L)
    expect_identical(vapply(steps, function(x) x$op, character(1L)),
        c("spin", "spatShift"))
})

test_that("samples= accepts several children at once", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = c("a", "b"))
    s <- giottoSpace(mg, "atlas")
    # one step, scoped to both -- not one step per sample
    expect_length(s, 1L)
    expect_identical(s[[1L]]$samples, c("a", "b"))
    expect_length(s[["a"]], 1L)
    expect_length(s[["b"]], 1L)
})

test_that("a broadcast step reaches a sample named only afterwards", {
    # the reason scope is a property of the STEP rather than of a
    # per-sample list: appending to "every key recorded so far" can never
    # reach a key that appears later, so the same recipe would replay
    # differently depending on the order samples happened to be named
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas")
    mg <- spatShift(mg, dx = 8000, space = "atlas", samples = "b")
    mg <- spin(mg, 10, space = "atlas")
    s <- giottoSpace(mg, "atlas")
    expect_identical(vapply(s[["b"]], function(x) x$op, character(1L)),
        c("spin", "spatShift", "spin"))
    expect_identical(vapply(s[["a"]], function(x) x$op, character(1L)),
        c("spin", "spin"))
    # membership is a declaration, not an inference from who a broadcast
    # happened to touch: only "b" was ever named, so only "b" is declared
    expect_identical(names(s), "b")
})

test_that("scope is stated per call, not inherited from build order", {
    # This is the bug `+` had: `.space_record()` appended to every sample
    # keyed so far, so the meaning of a transform depended on how much of
    # the recipe had been merged before it. Recording `a` then `b` must
    # leave `a` with exactly its own step.
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spatShift(mg, dx = 10, space = "atlas", samples = "b")
    s <- giottoSpace(mg, "atlas")
    expect_length(s[["a"]], 1L)
    expect_identical(s[["a"]][[1L]]$op, "spin")
})

test_that("a gmulti transform requires a space, and samples= is gmulti-only", {
    mg <- .fixture_gmulti()
    expect_error(spatShift(mg, dx = 1), "requires `space =")
    # a plain giotto has no children to scope to
    expect_error(spatShift(giotto(), dx = 1, space = "s", samples = "a"),
        "unused argument")
})


# --- Accessors -------------------------------------------------------------

test_that("the setter copies a recipe between objects", {
    # The only remaining job of the setter now that recording creates
    # views: move one from object to object, or drop it.
    g1 <- subset(giotto(), cluster == "A", view = "tumor")
    g2 <- giotto()
    giottoView(g2, "tumor") <- giottoView(g1, "tumor")
    expect_identical(giottoViews(g2), "tumor")
    expect_identical(giottoView(g2, "tumor"), giottoView(g1, "tumor"))
})

test_that("giottoView(g, name) <- NULL removes", {
    g <- giotto()
    g <- subset(g, x > 0, view = "a")
    g <- subset(g, x > 0, view = "b")
    giottoView(g, "a") <- NULL
    expect_identical(giottoViews(g), "b")
})

test_that("the setter validates a hand-built recipe", {
    g <- giotto()
    expect_error({
        giottoView(g, "bad") <- list(steps = list(), typo = 1)
    }, "unknown field")
    expect_error({
        giottoView(g, "bad") <- list(steps = list(list(type = "nope")))
    }, "unknown type")
    expect_error({
        giottoSpace(g, "bad") <- list(s = list(steps = list()))
    }, "`kind` element")
    expect_error({
        giottoSpace(g, "bad") <- list(s = list(kind = "sideways"))
    }, "unknown kind")
})

test_that("giottoSpace accessor and lookup", {
    g <- spin(giotto(), 30, space = "atlas")
    expect_identical(giottoSpaces(g), "atlas")
    out <- giottoSpace(g, "atlas")
    expect_s4_class(out, "giottoSpace")
    expect_identical(out@name, "atlas")
})

test_that("missing slotted name errors clearly", {
    g <- giotto()
    expect_error(giottoView(g, "missing"), "no view named")
    expect_error(giottoSpace(g, "missing"), "not a registered space")
})

test_that("the getter owns the space-name check, so every caller gets it", {
    # folded into `giottoSpace()` because every caller that checks goes on
    # to fetch, so a consumer cannot do one without the other.
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")

    expect_error(giottoSpace(mg, "nope"), "not a registered space")
    # the writer that used to carry its own copy of this check now
    # inherits it from the getter
    expect_error(createSpatialNetwork(mg, space = "nope"),
        "not a registered space")

    # the native frame has no name to resolve -- `space = NULL` is it
    expect_error(giottoSpace(mg, ":default:"), "not a registered space")
    expect_identical(giottoSpace(mg, "atlas")@name, "atlas")
})


# --- Migration on updateGiottoObject --------------------------------------

test_that("updateGiottoObject() adds @view and @spaces for pre-0.7.0", {
    g <- giotto()
    g@versions$gclass <- "0.6.0"
    g <- updateGiottoObject(g)
    expect_true(methods::.hasSlot(g, "view"))
    expect_true(methods::.hasSlot(g, "spaces"))
    expect_null(g@view)
    expect_null(g@spaces)
})

test_that("save/load round-trip preserves @view and @spaces", {
    g <- giotto()
    g <- subset(g, x > 0, view = "demo")
    g <- spin(g, 45, space = "tilted")

    td <- tempfile("gv-")
    on.exit(unlink(file.path(dirname(td), basename(td)), recursive = TRUE),
        add = TRUE)

    saveGiotto(g, foldername = basename(td), dir = dirname(td),
        verbose = FALSE, overwrite = TRUE)
    g2 <- loadGiotto(file.path(dirname(td), basename(td)), verbose = FALSE)

    expect_identical(giottoViews(g2), "demo")
    expect_identical(giottoSpaces(g2), "tilted")
})


# --- Coordinator: dataTableCoordinator ---------------------------------------

test_that("dataTableCoordinator() constructs", {
    p <- dataTableCoordinator()
    expect_s4_class(p, "dataTableCoordinator")
    expect_s4_class(p, "viewCoordinator")
})

test_that(".default_view_coordinator returns dataTableCoordinator for in-memory", {
    g <- giotto()
    p <- GiottoClass:::.default_view_coordinator(g)
    expect_s4_class(p, "dataTableCoordinator")
})

test_that("defaultViewCoordinator() defaults to dataTableCoordinator for any source", {
    # ANY signature method
    p <- defaultViewCoordinator(NULL)  # NULL is technically ANY
    # NULL source path goes through .default_view_coordinator's null check
    # before reaching the generic; here we just verify the ANY method
    # returns dataTableCoordinator for an unknown source class
    expect_s4_class(defaultViewCoordinator(structure(list(),
        class = "_unknown_source_class_")), "dataTableCoordinator")
})

test_that("defaultViewCoordinator() S4 dispatch is registrable from downstream", {
    # Simulate GiottoDisk-style registration: define a fake source class
    # and add a method returning a different coordinator. After cleanup,
    # the method is removed so other tests aren't affected.
    setClass("_test_fake_source_", representation = "list",
        where = globalenv())
    on.exit(removeClass("_test_fake_source_", where = globalenv()),
        add = TRUE)

    fake_src <- new("_test_fake_source_")
    # default (no method registered) returns dataTableCoordinator
    expect_s4_class(defaultViewCoordinator(fake_src), "dataTableCoordinator")

    # register a method
    setMethod("defaultViewCoordinator",
        signature(source = "_test_fake_source_"),
        function(source, ...) {
            # use the existing dataTableCoordinator subclass as a stand-in
            new("dataTableCoordinator", misc = list(marker = "downstream"))
        },
        where = globalenv())
    on.exit(removeMethod("defaultViewCoordinator", "_test_fake_source_",
        where = globalenv()), add = TRUE)

    p <- defaultViewCoordinator(fake_src)
    expect_s4_class(p, "dataTableCoordinator")
    expect_identical(p@misc$marker, "downstream")
})


# --- resolveRecipe() end-to-end on visium mini ------------------------------

test_that("resolveRecipe() with empty view returns equivalent gobject", {
    g <- .fixture_giotto()
    giottoView(g, "empty") <- .empty_view()
    g2 <- resolveRecipe(g, view = "empty")
    expect_equal(nrow(pDataDT(g2)), nrow(pDataDT(g)))
    expect_equal(
        nrow(getSpatialLocations(g2, output = "data.table")),
        nrow(getSpatialLocations(g, output = "data.table"))
    )
})

test_that("resolveRecipe() narrows tabular slots by subset predicate", {
    g <- .fixture_giotto()
    n_total <- length(spatIDs(g))
    n_target <- sum(pDataDT(g)$leiden_clus == "1")

    g <- subset(g, leiden_clus == "1", view = "c1")
    g2 <- resolveRecipe(g, view = "c1")

    expect_lt(nrow(pDataDT(g2)), n_total)
    expect_equal(nrow(pDataDT(g2)), n_target)
    expect_equal(ncol(getExpression(g2, output = "matrix")), n_target)
})

test_that("resolveRecipe() narrows spatial slots via cell_ID cascade", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    g2 <- resolveRecipe(g, view = "c1")

    n_filter <- nrow(pDataDT(g2))
    expect_equal(
        nrow(getSpatialLocations(g2, output = "data.table")), n_filter)
    expect_equal(
        length(spatIDs(getPolygonInfo(g2, return_giottoPolygon = TRUE))),
        n_filter)
})

test_that("resolveRecipe() with %in% and env-resident value works (NSE)", {
    g <- .fixture_giotto()
    targets <- c("1", "2")
    g <- subset(g, leiden_clus %in% targets, view = "c12")
    g2 <- resolveRecipe(g, view = "c12")
    expected <- sum(pDataDT(g)$leiden_clus %in% targets)
    expect_equal(nrow(pDataDT(g2)), expected)
})

test_that("resolveRecipe() with expression-column predicate routes via spatValues", {
    g <- .fixture_giotto()
    # pick a gene known to be in the panel by literal name to avoid NSE
    gene <- "Gfap"
    skip_if_not(gene %in% rownames(getExpression(g, output = "matrix")),
        sprintf("gene %s not in panel", gene))

    expected <- sum(getExpression(g, output = "matrix")[gene, ] > 0)
    g <- subset(g, Gfap > 0, view = "gfap_pos")
    g2 <- resolveRecipe(g, view = "gfap_pos")
    expect_equal(nrow(pDataDT(g2)), expected)
})

test_that("resolveRecipe() with crop narrows via spatLocs extent", {
    g <- .fixture_giotto()
    sl <- getSpatialLocations(g, output = "data.table")
    ext <- c(4000, 5500, -5000, -3500)
    expected <- sum(sl$x_index >= ext[1L] & sl$x_index <= ext[2L] &
                    sl$y_index >= ext[3L] & sl$y_index <= ext[4L])

    g <- crop(g, ext, view = "ext_crop")
    g2 <- resolveRecipe(g, view = "ext_crop")
    expect_equal(nrow(pDataDT(g2)), expected)
    expect_equal(
        nrow(getSpatialLocations(g2, output = "data.table")), expected)
})

test_that("resolveRecipe() with space transforms spatial coords only", {
    g <- .fixture_giotto()
    g <- spin(g, 30, space = "tilted")
    giottoView(g, "empty") <- .empty_view()

    g2 <- resolveRecipe(g, view = "empty", space = "tilted")
    sl_native <- getSpatialLocations(g, output = "data.table")
    sl_tilted <- getSpatialLocations(g2, output = "data.table")

    expect_equal(nrow(sl_tilted), nrow(sl_native))
    expect_false(isTRUE(all.equal(sl_tilted$x_index, sl_native$x_index)))
    # tabular slots unchanged in row count
    expect_equal(nrow(pDataDT(g2)), nrow(pDataDT(g)))
})

test_that("resolveRecipe() with filter + space combines both", {
    g <- .fixture_giotto()
    g <- spin(g, 30, space = "tilted")
    g <- subset(g, leiden_clus %in% c("1", "2"), view = "c12")

    g2 <- resolveRecipe(g, view = "c12", space = "tilted")

    expected <- sum(pDataDT(g)$leiden_clus %in% c("1", "2"))
    sl_tilted <- getSpatialLocations(g2, output = "data.table")
    sl_native <- getSpatialLocations(g, output = "data.table")
    expect_equal(nrow(sl_tilted), expected)
    expect_false(isTRUE(all.equal(sl_tilted$x_index, sl_native$x_index[1:expected])))
})


# --- resolveRecipe() leaf contract ----------------------------------------------
# The point of one generic is that a leaf takes the context the container
# computed rather than the gobject it would have to recompute from. These
# tests pin that contract down, because it is the part a downstream
# coordinator has to implement against.

test_that("a leaf resolves on its own, with no gobject anywhere", {
    g <- .fixture_giotto()
    sub <- getCellMetadata(g, output = "cellMetaObj", copy_obj = TRUE)
    keep <- pDataDT(g)$cell_ID[1:5]

    out <- resolveRecipe(sub, dataTableCoordinator(), keep = structure(list2env(list(vector = keep)), class = "viewKeep"))

    expect_s4_class(out, "cellMetaObj")
    expect_setequal(out[]$cell_ID, keep)
})

test_that("a leaf given keep = NULL is a no-op", {
    g <- .fixture_giotto()
    sub <- getCellMetadata(g, output = "cellMetaObj", copy_obj = TRUE)
    expect_equal(nrow(resolveRecipe(sub, dataTableCoordinator())[]), nrow(sub[]))
})

test_that("leaves that do not narrow by cell never force `keep`", {
    # `keep` reaches a leaf as a promise. That is what lets the container
    # compute the surviving ID set once without paying for it on a walk that
    # touches only feature-keyed or geometric slots -- the property the old
    # per-leaf `.cache` lookup bought. An erroring promise is the only honest
    # way to assert it: if anything forces `keep`, this fails loudly.
    g <- .fixture_giotto()
    boom <- quote(stop("`keep` was forced on a non-cell-keyed leaf"))

    fm <- getFeatureMetadata(g, output = "featMetaObj", copy_obj = TRUE)
    expect_no_error(
        eval(bquote(resolveRecipe(fm, dataTableCoordinator(), keep = .(boom))))
    )

    gp <- tryCatch(getFeatureInfo(g, return_giottoPoints = TRUE),
        error = function(e) NULL)
    skip_if(is.null(gp), "fixture has no giottoPoints")
    expect_no_error(
        eval(bquote(resolveRecipe(gp, dataTableCoordinator(), keep = .(boom))))
    )
})

test_that("resolveRecipe() dispatches on x and coordinator only", {
    expect_identical(
        methods::getGeneric("resolveRecipe")@signature,
        c("x", "coordinator")
    )
})

test_that("a container accepts a coordinator without dispatching on it", {
    # container methods register against `ANY` -- passing one explicitly must
    # not send the call somewhere else.
    g <- .fixture_giotto()
    giottoView(g, "empty") <- .empty_view()
    out <- resolveRecipe(g, coordinator = dataTableCoordinator(), view = "empty")
    expect_s4_class(out, "giotto")
    expect_equal(nrow(pDataDT(out)), nrow(pDataDT(g)))
})


# --- deprecated aliases ---------------------------------------------------
# {GiottoDisk} registers 8 methods on `resolveSubobject` and tracks released
# GiottoClass, so both names have to keep working for one release.

test_that("materialize() still resolves", {
    # The deprecation warning itself is not asserted: lifecycle rate-limits
    # it per session, so whether it fires depends on test order.
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")

    old <- suppressWarnings(materialize(g, "c1"))
    expect_equal(nrow(pDataDT(old)), nrow(pDataDT(resolveRecipe(g, view = "c1"))))
})

test_that("a coordinator with only resolveSubobject methods still resolves", {
    # The compat path a downstream coordinator lands on for one release: the
    # walk must reach the old generic, and hand it the gobject and the
    # `.cache` those methods were written against.
    #
    # `contains = "dataTableCoordinator"` is deliberate and load-bearing --
    # it is how the real backed coordinator is declared, so that in-memory
    # subobjects inside a backed gobject fall through to the in-memory path.
    # It also means this pair ALREADY has a `resolveRecipe` method by inheritance,
    # so a fallback keyed on "is there a resolve method" silently sends backed
    # data through the leaf that materialises it. Declaring the fake with a
    # plain `viewCoordinator` parent would let that bug pass.
    setClass("_test_legacy_coord_", contains = "dataTableCoordinator",
        where = globalenv())
    on.exit(removeClass("_test_legacy_coord_", where = globalenv()),
        add = TRUE)

    seen <- new.env(parent = emptyenv())
    seen$n <- 0L
    setMethod("resolveSubobject",
        signature(subobj = "cellMetaObj",
            coordinator = "_test_legacy_coord_"),
        function(subobj, gobject, view, space, coordinator, ...) {
            seen$n <- seen$n + 1L
            seen$gobject <- gobject
            seen$cache <- list(...)$.cache
            subobj
        },
        where = globalenv())
    on.exit(removeMethod("resolveSubobject",
        signature(subobj = "cellMetaObj",
            coordinator = "_test_legacy_coord_"),
        where = globalenv()), add = TRUE)

    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    out <- resolveRecipe(g, coordinator = new("_test_legacy_coord_"),
        view = "c1", slots = "cell_metadata")

    # the inherited in-memory method exists for this pair and must not win
    expect_true(methods::hasMethod("resolveRecipe",
        c("cellMetaObj", "_test_legacy_coord_")))

    expect_gt(seen$n, 0L)
    expect_s4_class(seen$gobject, "giotto")
    expect_true(is.environment(seen$cache))
    # that method returned its input untouched, so nothing narrowed -- which
    # is the proof the call went there and not to the inherited in-memory leaf
    expect_equal(nrow(pDataDT(out)), nrow(pDataDT(g)))
})

test_that("resolveSubobject() still reaches the new leaf methods", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    sub <- getCellMetadata(g, output = "cellMetaObj", copy_obj = TRUE)

    out <- suppressWarnings(resolveSubobject(sub, g, giottoView(g, "c1"),
        NULL, dataTableCoordinator()))

    expect_s4_class(out, "cellMetaObj")
    expect_equal(nrow(out[]), sum(pDataDT(g)$leiden_clus == "1"))
})



# --- JIT getter integration -----------------------------------------------

test_that("getCellMetadata respects view = name", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    n_base <- nrow(getCellMetadata(g, output = "data.table"))
    n_view <- nrow(getCellMetadata(g, view = "x", output = "data.table"))
    expect_lt(n_view, n_base)
    expect_equal(n_view, sum(pDataDT(g)$leiden_clus == "1"))
})

test_that("getCellMetadata rejects ad-hoc view objects (character-only contract)", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "2", view = "tmp")
    v <- giottoView(g, "tmp")
    expect_error(
        getCellMetadata(g, view = v, output = "data.table"),
        "Must be of type 'string'"
    )
})

test_that("getExpression view narrows columns", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    n_base <- ncol(getExpression(g, output = "matrix"))
    n_view <- ncol(getExpression(g, view = "x", output = "matrix"))
    expect_lt(n_view, n_base)
})

test_that("getSpatialLocations view + space combined", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    g <- spin(g, 30, space = "tilted")

    sl_base <- getSpatialLocations(g, output = "data.table")
    sl_v <- getSpatialLocations(g, view = "x", output = "data.table")
    sl_s <- getSpatialLocations(g, space = "tilted", output = "data.table")
    sl_vs <- getSpatialLocations(g, view = "x", space = "tilted",
        output = "data.table")

    expect_equal(nrow(sl_v), sum(pDataDT(g)$leiden_clus == "1"))
    expect_false(isTRUE(all.equal(sl_s$x_index, sl_base$x_index)))
    expect_equal(nrow(sl_vs), nrow(sl_v))
    # rotated x for the view+space combo differs from the unrotated view
    expect_false(isTRUE(all.equal(sl_vs$x_index, sl_v$x_index)))
})

test_that("getPolygonInfo view narrows; both output forms agree", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    gp_full <- getPolygonInfo(g, view = "x", return_giottoPolygon = TRUE)
    sv_full <- getPolygonInfo(g, view = "x")  # SpatVector default
    expect_equal(length(spatIDs(gp_full)), nrow(sv_full))
})

test_that("getFeatureMetadata view is no-op (feat-keyed)", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    n_base <- nrow(getFeatureMetadata(g, output = "data.table"))
    n_view <- nrow(getFeatureMetadata(g, view = "x", output = "data.table"))
    expect_equal(n_view, n_base)
})

test_that("getter without view/space returns unchanged baseline", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    expect_equal(
        nrow(getCellMetadata(g, output = "data.table")),
        length(spatIDs(g))
    )
})


# --- Resolver cache --------------------------------------------------------

test_that("the resolver cache computes the op's keep once", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "tmp")
    v <- giottoView(g, "tmp")
    cache <- GiottoClass:::.new_resolver_cache(g, v, dataTableCoordinator())

    a <- cache$keep
    expect_s3_class(a, "viewKeep")
    expect_type(a$vector, "character")
    expect_equal(length(a$vector), sum(pDataDT(g)$leiden_clus == "1"))
    expect_identical(cache$keep, a)
})

test_that("resolveKeep() returns NULL when the view narrows nothing", {
    g <- .fixture_giotto()
    expect_null(resolveKeep(dataTableCoordinator(), g, NULL))
    giottoView(g, "empty") <- .empty_view()
    expect_null(resolveKeep(dataTableCoordinator(), g,
        giottoView(g, "empty")))
})


# --- spatValues with view = ----------------------------------------------

test_that("spatValues view = name narrows returned rows", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "tumor")
    sv <- spatValues(g, feats = "leiden_clus", view = "tumor")
    expect_equal(nrow(sv), sum(pDataDT(g)$leiden_clus == "1"))
    expect_true(all(sv$leiden_clus == "1"))
})

test_that("spatValues view = rejects ad-hoc giottoView (character-only contract)", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus %in% c("2", "3"), view = "tmp")
    v <- giottoView(g, "tmp")
    expect_error(
        spatValues(g, feats = "leiden_clus", view = v),
        "Must be of type 'string'"
    )
})

test_that("spatValues view = NULL is identity (matches raw)", {
    g <- .fixture_giotto()
    raw <- spatValues(g, feats = "leiden_clus")
    same <- spatValues(g, feats = "leiden_clus", view = NULL)
    expect_identical(raw, same)
})

test_that("spatValues empty view recipe (slotted) returns same as raw", {
    g <- .fixture_giotto()
    giottoView(g, "empty") <- .empty_view()
    raw <- spatValues(g, feats = "leiden_clus")
    via_empty <- spatValues(g, feats = "leiden_clus", view = "empty")
    expect_equal(nrow(via_empty), nrow(raw))
})

test_that("spatValues view = ... matches getCellMetadata view = ... narrowing", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    sv <- spatValues(g, feats = "leiden_clus", view = "x")
    cm <- getCellMetadata(g, view = "x", output = "data.table")
    # both paths produce the same cell_ID set
    expect_setequal(sv$cell_ID, cm$cell_ID)
})

test_that("spatValues view = ... is consistent with resolve -> spatValues raw", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    direct <- spatValues(g, feats = "leiden_clus", view = "c1")
    g_m <- resolveRecipe(g, view = "c1")
    via_resolve <- spatValues(g_m, feats = "leiden_clus")
    # direct narrowing should match the resolved-then-raw path
    expect_setequal(direct$cell_ID, via_resolve$cell_ID)
})

test_that("spatValues view that filters to zero cells returns empty data.table", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "_nonexistent_cluster_", view = "none")
    sv <- spatValues(g, feats = "leiden_clus", view = "none")
    expect_equal(nrow(sv), 0L)
    expect_true("cell_ID" %in% colnames(sv))
})

test_that("spatValues view = composed predicate AND-narrows correctly", {
    g <- .fixture_giotto()
    # two subset steps chained — both should apply (intersection semantics)
    g <- subset(g, leiden_clus %in% c("1", "2"), view = "composed")
    g <- subset(g, total_expr > median(total_expr), view = "composed")
    sv <- spatValues(g, feats = "leiden_clus", view = "composed")
    cm <- pDataDT(g)
    n_expected <- sum(
        cm$leiden_clus %in% c("1", "2") &
            cm$total_expr > median(cm$total_expr))
    expect_equal(nrow(sv), n_expected)
})

test_that("spatValues view = on giottoMulti narrows joint output", {
    mg <- .fixture_gmulti()
    sv_raw <- spatValues(mg, feats = "leiden_clus")
    mg <- subset(mg, leiden_clus == "1", view = "c1")
    sv_v <- spatValues(mg, feats = "leiden_clus", view = "c1")
    expect_lt(nrow(sv_v), nrow(sv_raw))
    expect_true(all(sv_v$leiden_clus == "1"))
    # global cell_ID format still present
    expect_true(any(grepl("^a::", sv_v$cell_ID)) ||
                any(grepl("^b::", sv_v$cell_ID)))
})

test_that("spatValues view re-entry guard prevents recursion", {
    # Set the option as if we're mid-resolution; an outer spatValues
    # call with view should drop the view arg rather than recurse.
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "x")
    options(giotto.spatValues_view_active = TRUE)
    on.exit(options(giotto.spatValues_view_active = FALSE), add = TRUE)
    sv_v <- spatValues(g, feats = "leiden_clus", view = "x")
    sv_raw <- spatValues(g, feats = "leiden_clus")
    # with guard active, view= is dropped; result matches raw
    expect_equal(nrow(sv_v), nrow(sv_raw))
})

test_that("spatValues space = reads spatial locations in that frame", {
    g <- .fixture_giotto()
    g <- rescale(g, fx = 2, fy = 2, x0 = 0, y0 = 0, space = "scaled2x")
    sl <- getSpatialLocations(g, space = "scaled2x", output = "data.table")
    native <- spatValues(g, feats = c("x_index", "y_index"))
    direct <- spatValues(g, feats = c("x_index", "y_index"), space = "scaled2x")
    expect_equal(direct$x_index, sl$x_index)
    expect_equal(direct$x_index, 2 * native$x_index)
    key <- svkey(feats = c("x_index", "y_index"), slot = "spatial_locs")
    expect_equal(spatValues(g, svkey = key, space = "scaled2x"), direct)
    listed <- spatValues(g, svkey = list(key,
        svkey(feats = "leiden_clus")), space = "scaled2x")
    expect_equal(listed$y_index, sl$y_index)
    # a label is not a coordinate
    expect_identical(spatValues(g, feats = "leiden_clus", space = "scaled2x"),
        spatValues(g, feats = "leiden_clus"))
})

test_that("spatValues space = on a giottoMulti applies each sample's frame", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spin(mg, 45, space = "atlas", samples = "b")
    sl <- rbind(getSpatialLocations(mg, space = "atlas", samples = "a"),
        getSpatialLocations(mg, space = "atlas", samples = "b"))[]
    sv <- spatValues(mg, feats = c("x_index", "y_index"), space = "atlas")
    expect_equal(sv$x_index[match(sl$cell_ID, sv$cell_ID)], sl$x_index)
})

test_that("spatValues view and space together narrow and transform", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    g <- rescale(g, fx = 2, fy = 2, x0 = 0, y0 = 0, space = "scaled2x")
    sl <- getSpatialLocations(g, view = "c1", space = "scaled2x",
        output = "data.table")
    sv <- spatValues(g, feats = "x_index", view = "c1", space = "scaled2x")
    expect_equal(sv$cell_ID, sl$cell_ID)
    expect_equal(sv$x_index, sl$x_index)
})

test_that("a read of several items resolves its view once per scope", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    n <- 0L
    orig <- .surviving_cell_ids
    local_mocked_bindings(.surviving_cell_ids = function(...) {
        n <<- n + 1L
        orig(...)
    })
    keys <- list(svkey(feats = "Gfap", expression_values = "raw"),
        svkey(feats = "Gfap", expression_values = "normalized"),
        svkey(feats = "nr_feats", slot = "cell_metadata"))
    sv <- spatValues(g, svkey = keys, view = "c1")
    expect_identical(n, 1L)
    expect_true(all(sv$cell_ID %in% pDataDT(g)[leiden_clus == "1", cell_ID]))

    n <- 0L
    got <- getGiotto(g, key = list(
        gkey(slot = "expression", name = "raw"),
        gkey(slot = "expression", name = "normalized"),
        gkey(slot = "cell_metadata")), view = "c1")
    expect_identical(n, 1L)
    expect_identical(got[[2L]][],
        getExpression(g, values = "normalized", view = "c1",
            output = "exprObj")[])
})


# --- gmulti dispatch ------------------------------------------------------

test_that("giottoView accessors work on giottoMulti via gAny", {
    mg <- .fixture_gmulti()
    g <- giotto()
    g <- subset(g, leiden_clus == "1", view = "tmp")
    v <- giottoView(g, "tmp")
    giottoView(mg, "tumor") <- v
    expect_identical(giottoViews(mg), "tumor")
    out <- giottoView(mg, "tumor")
    expect_s4_class(out, "giottoView")
})

test_that("giottoSpace accessors work on giottoMulti via gAny", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spin(mg, 45, space = "atlas", samples = "b")
    expect_identical(giottoSpaces(mg), "atlas")
    out <- giottoSpace(mg, "atlas")
    expect_identical(names(out), c("a", "b"))
    expect_length(out, 2L)
})

test_that("`[` scopes a space to a named child", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spin(mg, 45, space = "atlas", samples = "b")
    s <- giottoSpace(mg, "atlas")

    sa <- s["a"]
    expect_s4_class(sa, "giottoSpace")
    expect_identical(names(sa), "a")
    expect_length(s[["a"]], 1L)
    expect_equal(s[["a"]][[1L]]$op, "spin")
    expect_equal(s[["a"]][[1L]]$args$angle, 30)
    expect_equal(s[["b"]][[1L]]$args$angle, 45)
})

test_that("an unscoped step answers for every sample, named or not", {
    s <- giottoSpace(spin(giotto(), 15, space = "s"), "s")
    expect_equal(s[["any_sample_name"]][[1L]]$args$angle, 15)
    # and NA -- no sample identity at all -- resolves the same way
    expect_equal(s[[NA_character_]][[1L]]$args$angle, 15)
})

test_that("`[j]` resolves for j and drops the scopes it has spent", {
    # the {GiottoDisk} resolver seam: it scopes with `space[samp]` and
    # then reads back with `[[NA_character_]]`, by which point the
    # handle no longer knows which sample it holds. Dropping the scopes is
    # what makes that second read correct rather than empty.
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas")
    mg <- spatShift(mg, dx = 10, space = "atlas", samples = "b")
    s <- giottoSpace(mg, "atlas")

    expect_identical(vapply(s["b"][[NA_character_]],
        function(x) x$op, character(1L)), c("spin", "spatShift"))
    expect_identical(vapply(s["a"][[NA_character_]],
        function(x) x$op, character(1L)), "spin")
    expect_identical(names(s["b"]), "b")

    # with nothing scoped, every step survives narrowing -- rescoped to
    # the sample asked for, rather than dropped or stripped
    flat <- giottoSpace(spin(giotto(), 15, space = "s"), "s")
    expect_length(flat["a"], length(flat))
    expect_identical(flat["a"]@steps[[1L]]$op, "spin")
    expect_identical(flat["a"]@steps[[1L]]$samples, "a")
    expect_identical(flat["anything"]@steps[[1L]]$samples, "anything")
    # ... and narrowing to nobody is refused
    expect_error(flat[NA_character_], "cannot narrow to NA")
})

test_that("recording onto an unused name declares a per-sample space", {
    # `samples =` does NOT decide the kind -- scoping says which samples
    # move, not whether they interact -- so neither call gets a combined one
    mg <- .fixture_gmulti()
    expect_s4_class(giottoSpace(spatShift(mg, dx = 5, space = "p"), "p"),
        "perSampleSpace")
    expect_s4_class(giottoSpace(spin(mg, 5, space = "q", samples = "a"), "q"),
        "perSampleSpace")
    # membership starts empty and grows by key. Seeding it from the
    # object's children would make it a restatement of names(@objects),
    # and then neither the slot nor its growth would say anything.
    expect_identical(names(giottoSpace(
        spatShift(mg, dx = 5, space = "p"), "p")), character())
    grown <- spin(mg, 5, space = "q", samples = "a")
    expect_identical(names(giottoSpace(grown, "q")), "a")
    grown <- spatShift(grown, dx = 1, space = "q", samples = "b")
    expect_identical(names(giottoSpace(grown, "q")), c("a", "b"))
})

test_that("a perSampleSpace is declaration-only, then per-sample editable", {
    # the one kind `space = "<name>"` will not create, because it is the
    # rarer intent. Once declared it takes scoped steps like any other:
    # two sections each rotated upright is per-sample, since nothing about
    # that puts them in a shared coordinate system.
    mg <- .fixture_gmulti()
    giottoSpace(mg, "upright") <- perSampleSpace()
    mg <- spin(mg, 30, space = "upright", samples = "a")
    mg <- spin(mg, 45, space = "upright", samples = "b")
    mg <- spatShift(mg, dx = 1, space = "upright")

    sp <- giottoSpace(mg, "upright")
    expect_s4_class(sp, "perSampleSpace")
    expect_equal(sp[["a"]][[1L]]$args$angle, 30)
    expect_equal(sp[["b"]][[1L]]$args$angle, 45)
    # the broadcast step reaches both
    expect_length(sp[["a"]], 2L)
    expect_length(sp[["b"]], 2L)
})

test_that("names() reports the samples the recipe mentions", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = c("a", "b"))
    expect_identical(names(giottoSpace(mg, "atlas")), c("a", "b"))

    # a perSampleSpace mentions only what is scoped. That list is not its
    # COVERAGE -- an unscoped step reaches samples named nowhere -- which
    # is why a consumer sizing a job reads the object, not the space.
    giottoSpace(mg, "each") <- perSampleSpace()
    expect_identical(names(giottoSpace(mg, "each")), character())
    mg <- spin(mg, 10, space = "each", samples = "a")
    mg <- spatShift(mg, dx = 1, space = "each")
    expect_identical(names(giottoSpace(mg, "each")), "a")
    expect_length(giottoSpace(mg, "each")[["b"]], 1L)   # b still covered
})

test_that("membership can be declared for a member that never moves", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "atlas") <- combinedSpace(c("a", "b"))
    mg <- spatShift(mg, dx = 9000, space = "atlas", samples = "b")
    expect_identical(names(giottoSpace(mg, "atlas")), c("a", "b"))
    expect_identical(giottoSpace(mg, "atlas")[["a"]], list())
})

test_that("a step cannot scope to a non-member, by construction", {
    # membership is DERIVED from the steps, so naming a sample in one makes
    # it a member. There is no second slot to fall out of step with the
    # recipe, which is why this needs no validity check.
    sp <- combinedSpace("a", name = "x")
    sp <- spin(sp, 1, samples = "zzz")
    expect_true(validObject(sp))
    expect_identical(names(sp), c("a", "zzz"))
})

test_that("a membership step declares without transforming", {
    sp <- combinedSpace(c("a", "b"), name = "atlas")
    expect_identical(names(sp), c("a", "b"))
    # it is not applied: `[[` hands back things the resolver will do.call()
    expect_identical(sp[["a"]], list())
    expect_identical(sp[["b"]], list())
    expect_identical(vapply(sp@steps, function(s) s$type,
        character(1L)), "member")

    # and it survives narrowing, so a scoped handle still knows its member
    sp <- spatShift(sp, dx = 9000, samples = "b")
    expect_identical(names(sp["b"]), "b")
    expect_identical(names(sp["a"]), "a")
    expect_length(sp["a"][[NA_character_]], 0L)
    expect_length(sp["b"][[NA_character_]], 1L)
})

test_that("`+` refuses a merge that would have no job size", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "atlas") <- combinedSpace(name = "atlas")
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    giottoSpace(mg, "each") <- perSampleSpace()
    expect_error(giottoSpace(mg, "atlas") + giottoSpace(mg, "each"),
        "cannot compose a")
    # Two spaces that are not the same space DO compose -- the result just
    # has no name, because it has no single destination. Same KIND, or the
    # mixed-kind check above fires first and this asserts nothing.
    giottoSpace(mg, "other") <- combinedSpace(name = "other")
    mg <- spin(mg, 10, space = "other", samples = "b")
    both <- giottoSpace(mg, "atlas") + giottoSpace(mg, "other")
    expect_s4_class(both, "combinedSpace")
    expect_true(is.na(objName(both)))
    expect_length(both,
        length(giottoSpace(mg, "atlas")) + length(giottoSpace(mg, "other")))
})

test_that("a composed recipe is always unnamed", {
    # One rule, no exceptions: `+` builds, it does not place. Carrying an
    # operand's name through would make setGiotto(x, a + b) overwrite `a`,
    # silently, from an operator that reads as constructive.
    nm <- function(x, n) { objName(x) <- n; x }
    a <- nm(spin(perSampleSpace(), 30, samples = "a"), "atlas")
    b <- nm(spin(perSampleSpace(), 10, samples = "b"), "tumor")
    u <- spin(perSampleSpace(), 5, samples = "c")

    for (r in list(a + b, a + u, u + a, u + u, a + nm(u, "atlas"))) {
        expect_true(is.na(objName(r)))
    }
    # steps still concatenate, and order still matters
    expect_length(a + b, length(a) + length(b))
    expect_false(identical(as.list(a + b), as.list(b + a)))

    v1 <- .new_view(name = "v1")
    v2 <- .new_view(name = "v2")
    expect_true(is.na(objName(v1 + v2)))
    expect_true(is.na(objName(v1 + .new_view())))

    # the operands are untouched -- `+` does not reach back
    expect_identical(objName(a), "atlas")
    expect_identical(objName(v1), "v1")

    # an unnamed result is refused by the setter rather than given a key,
    # so a composed recipe cannot overwrite anything by accident
    expect_error(setGiotto(giotto(), v1 + v2), "has no name")
    expect_error(setGiotto(.fixture_gmulti(), a + b), "has no name")

    # naming it at the point of placement is the way through
    mg <- .fixture_gmulti()
    giottoSpace(mg, "combined") <- a + b
    expect_identical(objName(giottoSpace(mg, "combined")), "combined")
})

test_that("there is no name for the native frame", {
    # A sentinel name would be a second spelling of a value R already has,
    # which every consumer would then have to know meant the same thing.
    # And a transform cannot be applied to the native frame anyway -- the
    # result would not be native -- so the name could only ever have stood
    # for an empty recipe.
    g <- giotto()
    expect_length(giottoSpaces(g), 0L)
    expect_error(giottoSpace(g, ":default:"), "not a registered space")

    # `space = NULL` is the native frame, and on a plain giotto a transform
    # with no space is eager rather than recorded
    expect_s4_class(spin(g, 30), "giotto")
    expect_length(giottoSpaces(spin(g, 30)), 0L)
})

test_that("resolving for a sample with nothing scoped to it is empty", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 15, space = "atlas", samples = "a")
    s <- giottoSpace(mg, "atlas")
    expect_identical(s[["b"]], list())
    # ... and NA resolves to the sole mentioned sample, which is the rule
    # the `sp["a"][[NA_character_]]` seam relies on
    expect_length(s[[NA_character_]], 1L)
})

test_that("resolve on giottoMulti narrows children via a sample step", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, samples = "a", view = "only_a")
    out <- resolveRecipe(mg, view = "only_a")
    expect_identical(names(out@objects), "a")
})

test_that("spatial getters honour a view's sample step", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, samples = "a", view = "only_a")
    expect_identical(.samples_of(getSpatialLocations(mg, view = "only_a")),
        "a")
    expect_true(all(startsWith(
        terra::values(getPolygonInfo(mg, view = "only_a"))$poly_ID, "a::")))
})

test_that("a sample step and a filter record in one call, samples first", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == "1", samples = "b", view = "b1")
    expect_identical(
        vapply(giottoView(mg, "b1")@steps, function(s) s$type, ""),
        c("samples", "filter"))
    sl <- getSpatialLocations(mg, view = "b1")
    expect_identical(.samples_of(sl), "b")
    expect_lt(nrow(sl[]), length(spatIDs(mg, samples = "b")))
})

test_that("getter samples = must sit inside the view's sample step", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, samples = "a", view = "only_a")
    expect_identical(
        .samples_of(getSpatialLocations(mg, view = "only_a", samples = "a")),
        "a")
    expect_error(getSpatialLocations(mg, view = "only_a", samples = "b"),
        "excluded by the view's sample step")
})

test_that("sample steps intersect, expand groups, and reject unknowns", {
    mg <- .fixture_gmulti()
    gmultiGroup(mg, "both") <- c("a", "b")
    mg <- subset(mg, samples = "both", view = "v")
    # a view keeping both samples still leaves one to name (adr/0014)
    expect_error(getSpatialLocations(mg, view = "v"), "Samples: a, b")
    expect_identical(
        .samples_of(getSpatialLocations(mg, view = "v", samples = "a")), "a")
    mg <- subset(mg, samples = "b", view = "v")
    expect_identical(.samples_of(getSpatialLocations(mg, view = "v")), "b")
    mg <- subset(mg, samples = "nope", view = "bad")
    expect_error(getSpatialLocations(mg, view = "bad"), "unknown sample")
})

test_that("tabular getters on a multi honour a view's filter", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == "1", view = "c1")
    keep <- sum(vapply(c("a", "b"), function(s) {
        nrow(getSpatialLocations(mg, view = "c1", samples = s)[])
    }, integer(1L)))
    cm <- getCellMetadata(mg, output = "data.table", view = "c1")
    expect_equal(nrow(cm), sum(keep))
    expect_true(all(cm$leiden_clus == "1"))
    expect_equal(ncol(getExpression(mg, output = "matrix", view = "c1")),
        sum(keep))
})

test_that("tabular getters on a multi honour a view's sample step", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == "1", samples = "b", view = "b1")
    cm <- getCellMetadata(mg, output = "data.table", view = "b1")
    expect_identical(unique(cm$list_ID), "b")
    expect_true(all(cm$leiden_clus == "1"))
    expect_equal(ncol(getExpression(mg, output = "matrix", view = "b1")),
        nrow(cm))
    expect_error(getCellMetadata(mg, view = "b1", samples = "a"),
        "excluded by the view's sample step")
})

test_that("getFeatureMetadata on a multi accepts a view without narrowing", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, samples = "a", view = "only_a")
    expect_identical(
        getFeatureMetadata(mg, output = "data.table", view = "only_a"),
        getFeatureMetadata(mg, output = "data.table"))
    expect_error(getFeatureMetadata(mg, view = "nope"), "no view named")
})

test_that("joint slots read through gAny honour a view's sample step", {
    mg <- .fixture_gmulti()
    mg <- setExpression(mg, getExpression(mg))
    ids <- spatIDs(mg)
    d <- createDimObj(
        coordinates = matrix(seq_len(length(ids) * 2), ncol = 2,
            dimnames = list(ids, c("Dim.1", "Dim.2"))),
        name = "pca", spat_unit = "cell", feat_type = "rna", method = "pca")
    mg <- setDimReduction(mg, d)
    mg <- subset(mg, samples = "a", view = "only_a")
    got <- rownames(getDimReduction(mg, output = "matrix", view = "only_a"))
    expect_setequal(got, spatIDs(mg, samples = "a"))
})

test_that("eager subset(samples = ) slices the multi", {
    mg <- .fixture_gmulti()
    expect_named(subset(mg, samples = "b")@objects, "b")
    ids <- spatIDs(mg, samples = "b")[1:2]
    expect_setequal(spatIDs(subset(mg, samples = "b", cells = ids)), ids)
    expect_error(subset(.fixture_giotto(), samples = "a"),
        "narrows the children of a giottoMulti")
    expect_error(subset(mg, view = "v"), "`subset` or `samples` is required")
})

test_that("resolve on giottoMulti applies view per-child", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == "1", view = "c1")
    out <- resolveRecipe(mg, view = "c1")
    expect_named(out@objects, c("a", "b"))
    # each child has been narrowed
    n_a <- nrow(pDataDT(out@objects$a))
    n_b <- nrow(pDataDT(out@objects$b))
    expect_lt(n_a, length(spatIDs(mg@objects$a)))
    expect_lt(n_b, length(spatIDs(mg@objects$b)))
})

test_that("resolve on giottoMulti scopes space per-child", {
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spin(mg, 45, space = "atlas", samples = "b")
    giottoView(mg, "empty") <- .empty_view()
    out <- resolveRecipe(mg, view = "empty", space = "atlas")

    sl_a_native <- getSpatialLocations(mg@objects$a, output = "data.table")
    sl_b_native <- getSpatialLocations(mg@objects$b, output = "data.table")
    sl_a_post <- getSpatialLocations(out@objects$a, output = "data.table")
    sl_b_post <- getSpatialLocations(out@objects$b, output = "data.table")

    # both children transformed — but by different angles
    expect_false(isTRUE(all.equal(sl_a_post$x_index, sl_a_native$x_index)))
    expect_false(isTRUE(all.equal(sl_b_post$x_index, sl_b_native$x_index)))
    # different angles → ratios of transformed-to-native should differ
    # (we don't compute the exact rotation expectation here, just that
    # the two children's transforms are not identical)
    expect_false(isTRUE(all.equal(
        sl_a_post$x_index - sl_a_native$x_index,
        sl_b_post$x_index - sl_b_native$x_index)))
})

test_that("spatValues on giottoMulti finds features in joint cell_metadata", {
    mg <- .fixture_gmulti()
    sv <- spatValues(mg, feats = "leiden_clus")
    expect_equal(nrow(sv), sum(lengths(lapply(mg@objects, spatIDs))))
    expect_true(all(c("cell_ID", "leiden_clus") %in% colnames(sv)))
    # global cell_IDs use the sample::local_id format
    expect_true(any(grepl("^a::", sv$cell_ID)))
    expect_true(any(grepl("^b::", sv$cell_ID)))
})

test_that("spatValues on giottoMulti finds features in joint expression", {
    mg <- .fixture_gmulti()
    gene <- rownames(getExpression(mg, output = "matrix"))[1L]
    sv <- spatValues(mg, feats = gene)
    expect_equal(nrow(sv), sum(lengths(lapply(mg@objects, spatIDs))))
    expect_true(gene %in% colnames(sv))
})

test_that("resolve on giottoMulti narrows joint shared slots", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == "1", view = "c1")
    n_total <- nrow(pDataDT(mg))
    n_target <- sum(pDataDT(mg)$leiden_clus == "1")

    out <- resolveRecipe(mg, view = "c1")

    # joint cell_metadata narrowed
    expect_equal(nrow(pDataDT(out)), n_target)
    expect_lt(nrow(pDataDT(out)), n_total)
    # joint expression narrowed in column count
    expect_equal(ncol(getExpression(out, output = "matrix")), n_target)
})

# A multi's view is evaluated once, against the multi, and each child gets its
# share: a child alone cannot see the joint columns or the multi's subset.
.n_cells_resolved <- function(out) {
    vapply(out@objects, function(g) {
        nrow(getSpatialLocations(g, output = "data.table"))
    }, integer(1L))
}

test_that("resolve on giottoMulti narrows children by a joint-only column", {
    mg <- .fixture_gmulti()
    ids <- spatIDs(mg)
    mg <- addCellMetadata(mg, by_column = TRUE, column_cell_ID = "cell_ID",
        new_metadata = data.frame(cell_ID = ids,
            grp = rep(1:2, length.out = length(ids))))
    # the column lives only at the multi level
    expect_false("grp" %in% names(pDataDT(mg@objects$a)))
    mg <- subset(mg, grp == 1, view = "g1")
    out <- resolveRecipe(mg, view = "g1")
    keep <- ids[rep(1:2, length.out = length(ids)) == 1]
    expect_equal(sum(.n_cells_resolved(out)), length(keep))
    expect_equal(nrow(pDataDT(out)), length(keep))
})

test_that("resolve on giottoMulti carries the frozen subset to the children", {
    mg <- .fixture_gmulti()
    first <- head(spatIDs(mg, samples = "a"), 10L)
    mg <- suppressMessages(subset(mg, cells = first))
    # a view that only picks samples still sees the subset
    mg <- subset(mg, samples = c("a", "b"), view = "both")
    out <- resolveRecipe(mg, view = "both")
    expect_equal(unname(.n_cells_resolved(out)), c(10L, 0L))
    # and so does a resolve with no view at all
    out <- resolveRecipe(mg)
    expect_equal(unname(.n_cells_resolved(out)), c(10L, 0L))
})

test_that("resolveKeep takes a child's share of a multi's set, in local IDs", {
    co <- dataTableCoordinator()
    from <- resolveKeep(co, NULL, NULL,
        bound = c("a::c1", "a::c2", "b::c1", "ab::c9"))
    share <- resolveKeep(co, NULL, NULL, from = from, sample = "a")
    expect_identical(share$vector, c("c1", "c2"))
    # bound alone, with nothing in the view, is the set
    expect_identical(from$vector, c("a::c1", "a::c2", "b::c1", "ab::c9"))
})

test_that("a multi's set gives each child its share through the cell map", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == 1, view = "v")
    co <- dataTableCoordinator()
    from <- resolveKeep(co, mg, giottoView(mg, "v"))
    expect_false(is.null(from$.cells))
    for (s in names(mg)) {
        p <- paste0(s, "::")
        want <- substring(from$vector[startsWith(from$vector, p)],
            nchar(p) + 1L)
        expect_identical(resolveKeep(co, mg[[s]], NULL, from = from,
            sample = s)$vector, want)
    }
    # split once, for every child
    expect_setequal(names(from$.by_sample), names(mg))
    # the whole set hands each child its own IDs
    all <- resolveKeep(co, mg, NULL, bound = spatIDs(mg))
    expect_identical(resolveKeep(co, mg[["a"]], NULL, from = all,
        sample = "a")$vector, spatIDs(mg, samples = "a", local = TRUE))
})

test_that("resolve via slotted view name dispatches on multi", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, samples = "a", view = "x")
    out <- resolveRecipe(mg, view = "x")
    expect_identical(names(out@objects), "a")
})


# Q7 — recipes are plain data and survive serialization ####
#
# The whole reason steps are tagged lists rather than S4: a recipe has to
# survive saveRDS and reach a parallel worker. Before Q7 that claim was
# false — viewFilter carried an environment and viewCrop could hold a
# terra pointer.

test_that("steps and recipes are plain tagged lists, not S4", {
    g <- giotto()
    g <- subset(g, cluster == "A", view = "v")
    g <- crop(g, c(0, 10, 0, 10), view = "v")
    g <- subset(g, samples = "a", view = "v")
    v <- giottoView(g, "v")
    # Q7 put the guarantees on the STEPS: no closure, no external
    # pointer. The container is a class; that changes nothing here.
    for (s in v@steps) {
        expect_type(s, "list")
        expect_false(isS4(s))
        expect_true(is.character(s$type))
    }
    expect_identical(
        vapply(v@steps, function(s) s$type, character(1L)),
        c("filter", "crop", "samples"))

    s <- giottoSpace(spin(giotto(), 30, space = "s"), "s")
    step <- s[[NA_character_]][[1L]]
    expect_type(step, "list")
    expect_false(isS4(step))
    expect_identical(step$type, "transform")
})

test_that("a filter step carries no environment; the predicate is a string", {
    target <- "A"
    g <- giotto()
    g <- subset(g, cluster == target, view = "tmp")
    v <- giottoView(g, "tmp")
    step <- v@steps[[1L]]
    expect_null(step$env)
    expect_type(step$predicate, "character")
    # the VALUE of target was substituted in at record time, so the recipe
    # does not change when the binding does
    expect_identical(step$predicate, 'cluster == "A"')
    target <- "B"
    expect_identical(v@steps[[1L]]$predicate, 'cluster == "A"')
})

test_that("a view recipe round-trips through saveRDS and still resolves", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == 1, view = "tmp")
    v <- giottoView(g, "tmp")
    f <- tempfile(fileext = ".rds")
    on.exit(unlink(f), add = TRUE)
    saveRDS(v, f)
    v2 <- readRDS(f)
    expect_identical(v@steps, v2@steps)

    # and the deserialized recipe resolves to the same cells
    giottoView(g, "a") <- v
    giottoView(g, "b") <- v2
    expect_identical(
        pDataDT(resolveRecipe(g, view = "a"))$cell_ID,
        pDataDT(resolveRecipe(g, view = "b"))$cell_ID)
})

test_that("a space recipe round-trips through saveRDS and still resolves", {
    g <- .fixture_giotto()
    s <- giottoSpace(spatShift(giotto(), dx = 100, space = "s"), "s")
    f <- tempfile(fileext = ".rds")
    on.exit(unlink(f), add = TRUE)
    saveRDS(s, f)
    s2 <- readRDS(f)
    expect_identical(s[[1L]], s2[[1L]])

    giottoSpace(g, "s2") <- s2
    sl <- getSpatialLocations(g, output = "data.table")
    sl_shift <- getSpatialLocations(g, space = "s2", output = "data.table")
    expect_equal(sl_shift$x_index, sl$x_index + 100)
})

test_that("a recorded crop region is WKT, and terra objects do not leak in", {
    poly <- terra::vect(rbind(
        c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0)
    ), type = "polygons")
    g <- giotto()
    g <- crop(g, poly, view = "tmp")
    v <- giottoView(g, "tmp")
    region <- v@steps[[1L]]$region
    expect_type(region, "character")
    expect_match(region, "^POLYGON")
    # serializable: a SpatVector would not survive this
    f <- tempfile(fileext = ".rds")
    on.exit(unlink(f), add = TRUE)
    saveRDS(v, f)
    expect_identical(readRDS(f)@steps[[1L]]$region, region)
})

test_that("WKT round-trip does not shift a crop boundary", {
    # PLAN Q7 flagged emitted-WKT precision as unverified. Check that a
    # numeric extent survives numeric -> WKT -> SpatVector -> extent.
    exts <- list(
        c(0, 100, 0, 100),
        c(-5000.5, -3499.25, 1234.125, 5678.0625),
        c(1e-8, 2e-8, 3e-8, 4e-8),
        c(1e7, 1e7 + 0.001, -1e7, -1e7 + 0.001)
    )
    for (e in exts) {
        wkt <- GiottoClass:::.normalize_crop_region(e)
        got <- terra::ext(terra::vect(wkt))[]
        expect_equal(unname(got), e, tolerance = 0,
            info = paste("extent:", paste(e, collapse = ", ")))
    }
})

test_that("crop accepts WKT directly as the canonical entry", {
    wkt <- "POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0))"
    g <- giotto()
    g <- crop(g, wkt, view = "tmp")
    v <- giottoView(g, "tmp")
    expect_identical(v@steps[[1L]]$region, wkt)
    expect_error(crop(giotto(), view = "v", "not wkt at all"), "not valid WKT")
})

test_that("multi-feature crop regions are unioned into one geometry", {
    p1 <- terra::vect(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)),
        type = "polygons")
    p2 <- terra::vect(rbind(c(5, 5), c(6, 5), c(6, 6), c(5, 6), c(5, 5)),
        type = "polygons")
    both <- rbind(p1, p2)
    expect_equal(nrow(both), 2)
    g <- giotto()
    g <- crop(g, both, view = "tmp")
    v <- giottoView(g, "tmp")
    expect_length(v@steps[[1L]]$region, 1L)
    # the union's extent spans both parts
    expect_equal(unname(terra::ext(terra::vect(v@steps[[1L]]$region))[]),
        c(0, 6, 0, 6))
})

test_that("the inline cap rejects an oversized query set", {
    withr::local_options(list(giotto.view_crop_inline_max = 2L))
    wkts <- rep("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))", 3L)
    expect_error(crop(giotto(), view = "v", wkts), "inline cap")
})

test_that("transform args are whitelisted to serializable types", {
    # a terra object as a transform arg is exactly what breaks saveRDS
    sv <- terra::vect(rbind(c(0, 0), c(1, 1)), type = "points")
    expect_error(spatShift(giotto(), space = "s", dx = sv), "cannot be recorded")
    # atomic vectors, numeric matrices and affine2d are accepted
    expect_no_error(spatShift(giotto(), space = "s", dx = 1, dy = 2))
    expect_no_error(affine(giotto(), space = "s", matrix(c(1, 0, 0, 1), nrow = 2)))
    expect_no_error(flip(giotto(), space = "s", direction = "vertical"))
})

test_that("an unknown step type is rejected at record and validate time", {
    expect_error(GiottoClass:::.validate_view_step(list(type = "nope")),
        "unknown type")
    expect_error(GiottoClass:::.validate_space_step(
        list(type = "transform", op = "teleport", args = list())),
        "unknown transform")
    # a malformed hand-built recipe is caught by the recipe validator,
    # which the setter runs now that there is no class validity function
    v <- list(steps = list(list(type = "filter",
        predicate = "cluster ==", scope_args = list())))
    expect_error(GiottoClass:::.validate_view(v), "does not parse")
    gg <- giotto()
    expect_error({ giottoView(gg, "bad") <- v }, "does not parse")
})

.relate_regions <- list(
    rect = terra::vect(terra::ext(c(0, 10, 0, 10))),
    tri = terra::vect(rbind(c(0, 0), c(10, 0), c(5, 10), c(0, 0)),
        type = "polygons"),
    empty = terra::vect(terra::ext(c(100, 110, 100, 110))),
    all = terra::vect(terra::ext(c(-100, 100, -100, 100)))
)

.relate_pts <- function() {
    as.points(createSpatLocsObj(data.table::data.table(
        cell_ID = c("a", "b", "c", "d"),
        x_index = c(1, 9, 5, 50), y_index = c(1, 9, 1, 50))))
}

test_that("a rectangular region takes the AABB path; a polygon does not", {
    expect_true(GiottoClass:::.region_is_rect(.relate_regions$rect))
    expect_false(GiottoClass:::.region_is_rect(.relate_regions$tri))
    # both shapes go through the same primitive and must agree with terra
    pts <- .relate_pts()
    for (nm in names(.relate_regions)) {
        region <- .relate_regions[[nm]]
        expect_setequal(
            spatRelate(pts, region, relation = "intersects")$cell_ID,
            pts$cell_ID[terra::is.related(pts, region, "intersects")]
        )
    }
})

test_that("disjoint is the exact complement of intersects", {
    pts <- .relate_pts()
    all_ids <- pts$cell_ID
    for (nm in names(.relate_regions)) {
        region <- .relate_regions[[nm]]
        hit <- spatRelate(pts, region, relation = "intersects")$cell_ID
        miss <- spatRelate(pts, region, relation = "disjoint")$cell_ID
        expect_setequal(c(hit, miss), all_ids)
        expect_length(intersect(hit, miss), 0L)
        # and it is what terra would have said
        expect_setequal(miss,
            all_ids[terra::is.related(pts, region, "disjoint")])
    }
})

test_that("other predicates agree with terra on both region shapes", {
    pts <- .relate_pts()
    # left: the sf/sedona spelling a recipe records. right: terra's.
    rels <- c(within = "within", touches = "touches", covered_by = "coveredby")
    for (rel in names(rels)) {
        for (nm in c("rect", "tri")) {
            region <- .relate_regions[[nm]]
            expect_setequal(
                spatRelate(pts, region, relation = rel)$cell_ID,
                pts$cell_ID[terra::is.related(pts, region, rels[[rel]])]
            )
        }
    }
})


# crop: the geometry choice is declared, not inferred ####
#
# `geom` says what represents a cell when the predicate runs — its centroid
# or its polygon. Declared on the step so a saved recipe states which
# question it asks, and so the backed resolvers can route on the same field
# instead of on target storage kind.

.box_at_centre <- function(g, half = 1500) {
    sl <- getSpatialLocations(g, output = "data.table")
    c(mean(range(sl$x_index)) - half, mean(range(sl$x_index)) + half,
      mean(range(sl$y_index)) - half, mean(range(sl$y_index)) + half)
}

test_that("geom defaults to centroid and is recorded on the step", {
    g <- giotto()
    g <- crop(g, c(0, 10, 0, 10), view = "tmp")
    v <- giottoView(g, "tmp")
    expect_identical(v@steps[[1L]]$geom, "centroid")
    v2 <- giottoView(crop(giotto(), c(0, 10, 0, 10), geom = "poly",
        view = "v"), "v")
    expect_identical(v2@steps[[1L]]$geom, "poly")
})

test_that("the centroid-capable relations record geom = centroid", {
    # measured against terra, not assumed: a point either falls in the
    # region or not (intersects/disjoint), is strictly interior (within),
    # or is on the boundary (touches). All four are well defined.
    for (r in c("intersects", "disjoint", "within", "touches")) {
        g <- crop(giotto(), c(0, 10, 0, 10), relation = r, view = "tmp")
        v <- giottoView(g, "tmp")
        expect_identical(v@steps[[1L]]$geom, "centroid", info = r)
    }
})

test_that("the poly-only relations warn and record geom = poly", {
    # these are always FALSE against a point, so asking for them on a
    # centroid is an empty result rather than an approximation
    for (r in c("contains", "covers", "overlaps", "crosses")) {
        expect_warning(
            v <- giottoView(crop(giotto(), c(0, 10, 0, 10),
                relation = r, view = "v"), "v"),
            "always FALSE", info = r)
        expect_identical(v@steps[[1L]]$geom, "poly", info = r)
    }
    # declaring poly explicitly is silent
    expect_no_warning(
        crop(giotto(), view = "v", c(0, 10, 0, 10), relation = "contains",
            geom = "poly"))
})

test_that("an unavailable relation or geom is rejected", {
    expect_error(crop(giotto(), view = "v", c(0, 10, 0, 10),
        relation = "nonsense"), "not available")
    expect_error(crop(giotto(), view = "v", c(0, 10, 0, 10), geom = "blah"))
})

test_that("crop(g, view = ) inherits the vocabulary and the promotion", {
    g <- .fixture_giotto()
    expect_error(crop(g, c(0, 10, 0, 10), relation = "nonsense",
        view = "v"), "not available")
    # nothing recorded on the failed call
    expect_false("v" %in% giottoViews(g))

    expect_warning(g2 <- crop(g, c(0, 10, 0, 10), relation = "contains",
        view = "v"), "always FALSE")
    expect_identical(giottoView(g2, "v")@steps[[1L]]$geom, "poly")
})

test_that("intersects and disjoint partition the cell set", {
    # also the guard on the disjoint no-AABB fix: survivors lie OUTSIDE
    # the region, so a bbox pre-filter would drop exactly them. This test
    # fails against the pre-fix code.
    g <- .fixture_giotto()
    box <- .box_at_centre(g)
    g <- crop(g, box, relation = "intersects", view = "i")
    g <- crop(g, box, relation = "disjoint", view = "d")
    n_i <- length(pDataDT(resolveRecipe(g, view = "i"))$cell_ID)
    n_d <- length(pDataDT(resolveRecipe(g, view = "d"))$cell_ID)
    expect_identical(n_i + n_d, nrow(getSpatialLocations(g,
        output = "data.table")))
    expect_gt(n_i, 0L)
    expect_gt(n_d, 0L)
})

test_that("geom changes the answer at a fixed relation", {
    # the point of the parameter: same question, two representations.
    # `within` on a centroid asks "is the centroid inside"; on the polygon
    # it asks "is the whole cell inside", which is strictly stricter.
    g <- .fixture_giotto()
    box <- .box_at_centre(g)
    g <- crop(g, box, relation = "within", geom = "centroid", view = "w_c")
    g <- crop(g, box, relation = "within", geom = "poly", view = "w_p")
    cells_c <- pDataDT(resolveRecipe(g, view = "w_c"))$cell_ID
    cells_p <- pDataDT(resolveRecipe(g, view = "w_p"))$cell_ID
    expect_lt(length(cells_p), length(cells_c))
    expect_true(all(cells_p %in% cells_c))
})

test_that("geom = poly with no polygon source errors, naming the remedy", {
    m <- matrix(0, nrow = 2, ncol = 3,
        dimnames = list(c("f1", "f2"), c("c1", "c2", "c3")))
    g <- createGiottoObject(expression = m, verbose = FALSE,
        spatial_locs = data.frame(cell_ID = c("c1", "c2", "c3"),
            x_index = 1:3, y_index = 1:3))
    expect_null(g@spatial_info)

    g <- crop(g, c(0, 10, 0, 10), geom = "poly", view = "p")
    expect_error(resolveRecipe(g, view = "p"), "no polygon source")
    expect_error(resolveRecipe(g, view = "p"), "geom = \"centroid\"")

    # the centroid arm resolves on the same object
    g <- crop(g, c(0, 10, 0, 10), view = "c")
    expect_length(pDataDT(resolveRecipe(g, view = "c"))$cell_ID, 3L)
})

test_that("one recipe narrows every cell-keyed slot identically", {
    # design_view_space.Rmd: one usage layer per predicate
    g <- .fixture_giotto()
    box <- .box_at_centre(g)
    g <- crop(g, box, relation = "within", geom = "poly", view = "w")

    from_meta <- sort(getCellMetadata(g, view = "w",
        output = "data.table")$cell_ID)
    from_expr <- sort(colnames(getExpression(g, view = "w",
        output = "matrix")))
    from_locs <- sort(getSpatialLocations(g, view = "w",
        output = "data.table")$cell_ID)
    expect_identical(from_meta, from_expr)
    expect_identical(from_meta, from_locs)
})

test_that("the resolver cache is memoization only, never routing", {
    g <- .fixture_giotto()
    box <- .box_at_centre(g)
    g <- crop(g, box, relation = "within", geom = "poly", view = "tmp")
    v <- giottoView(g, "tmp")
    co <- dataTableCoordinator()

    no_cache <- resolveKeep(co, g, v)
    cache <- GiottoClass:::.new_resolver_cache(g, v, co)
    expect_identical(no_cache, cache$keep)
})

test_that("a hand-poked incoherent step fails validity", {
    g <- giotto()
    g <- crop(g, c(0, 10, 0, 10), view = "tmp")
    v <- giottoView(g, "tmp")
    # a recipe is a plain list, so nothing stops a field being poked; the
    # validator is what catches it, on demand or at the setter
    v@steps[[1L]]$relation <- "contains"
    expect_error(GiottoClass:::.validate_view(v), "cannot be evaluated")
    expect_error({ giottoView(g, "poked") <- v }, "cannot be evaluated")
})

test_that("geom survives the saveRDS round-trip", {
    v <- giottoView(crop(giotto(), c(0, 10, 0, 10), relation = "within",
        geom = "poly", view = "v"), "v")
    f <- tempfile(fileext = ".rds")
    on.exit(unlink(f), add = TRUE)
    saveRDS(v, f)
    expect_identical(readRDS(f)@steps, v@steps)
})

test_that("samples = NULL broadcasts over the keys already recorded", {
    # Replaces A8's `+`-vs-pipe non-commutativity rule. That rule existed
    # because `+` merged key sets and a later pipe hit whatever had been
    # merged so far, so the same expression meant different things
    # depending on build order. An omitted `samples` is now a property of
    # the step itself, so it reaches every sample regardless of order.
    mg <- .fixture_gmulti()
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spin(mg, 45, space = "atlas", samples = "b")
    mg <- spatShift(mg, dx = 100, space = "atlas")   # no samples = broadcast
    s <- giottoSpace(mg, "atlas")
    expect_length(s[["a"]], 2L)
    expect_length(s[["b"]], 2L)
    expect_identical(s[["a"]][[2L]]$op, "spatShift")
    expect_identical(s[["b"]][[2L]]$op, "spatShift")
})

test_that("a mistyped sample name is rejected at record time", {
    # `.space_record()` creates whatever key it is handed, so an unchecked
    # typo would record a chain no child ever resolves against.
    mg <- .fixture_gmulti()
    expect_error(spin(mg, 30, space = "atlas", samples = "typo"),
        "unknown sample")
})


# --- the handle API: access, append, export --------------------------------
#
# Q7's guarantees live on the STEPS, so the containers are free to be
# classes. What the classes buy is a surface for the three things a recipe
# has to support: reading it, adding to it, and getting the plain form back
# out. These test that surface rather than the storage shape.

.demo_view <- function() {
    g <- giotto()
    g <- subset(g, cluster == "A", view = "v")
    g <- crop(g, c(0, 10, 0, 10), relation = "within", view = "v")
    g <- subset(g, samples = c("a", "b"), view = "v")
    giottoView(g, "v")
}

.demo_space <- function() {
    mg <- .fixture_gmulti()
    # a cross-sample layout is declared, not recorded into being
    giottoSpace(mg, "atlas") <- combinedSpace(name = "atlas")
    mg <- spin(mg, 30, space = "atlas", samples = "a")
    mg <- spatShift(mg, dx = 100, space = "atlas", samples = "b")
    giottoSpace(mg, "atlas")
}

test_that("giottoView `[` preserves the class and stays appendable", {
    v <- .demo_view()
    expect_length(v, 3L)
    expect_identical(names(v), c("filter", "crop", "samples"))

    expect_s4_class(v[2L], "giottoView")
    expect_identical(names(v[2L]), "crop")
    expect_identical(names(v[-2L]), c("filter", "samples"))
    expect_identical(names(v[c(1L, 3L)]), c("filter", "samples"))
    # class-preserving means a subset can still be built on
    expect_length(crop(v[1L], c(0, 5, 0, 5)), 2L)
})

test_that("giottoView `[[` extracts the step; `[i, j]` one attribute", {
    v <- .demo_view()
    step <- v[[2L]]
    expect_type(step, "list")
    expect_false(isS4(step))
    expect_identical(step$type, "crop")
    expect_identical(v[2L, "relation"], "within")
    expect_identical(v[1L, "type"], "filter")
})

test_that("giottoView `[[<-` edits and drops steps, and validates", {
    v <- .demo_view()
    v[[2L]] <- NULL
    expect_identical(names(v), c("filter", "samples"))

    v2 <- .demo_view()
    step <- v2[[2L]]
    step$relation <- "intersects"
    v2[[2L]] <- step
    expect_identical(v2[2L, "relation"], "intersects")
    # a hand-poked step that cannot answer its own relation is rejected
    bad <- v2[[2L]]
    bad$relation <- "contains"
    bad$geom <- "centroid"
    expect_error({ v2[[2L]] <- bad }, "cannot be evaluated")
})

test_that("giottoSpace `[` / `[[` index by sample, or by step position", {
    sp <- .demo_space()
    expect_identical(names(sp), c("a", "b"))   # samples, not the space name
    expect_identical(sp@name, "atlas")
    expect_length(sp, 2L)                      # step count

    # character -> sample: the ordered step list that applies to it
    expect_identical(sp[["a"]][[1L]]$op, "spin")
    expect_identical(sp[["b"]][[1L]]$op, "spatShift")
    expect_identical(sp[["nobody"]], list())

    # numeric -> step position, raw and scopes intact
    expect_identical(sp[[1L]]$op, "spin")
    expect_identical(sp[[1L]]$samples, "a")
    expect_length(sp[2L], 1L)
    expect_identical(sp[2L]@steps[[1L]]$op, "spatShift")

    # `[` narrows and stays appendable
    scoped <- sp["a"]
    expect_s4_class(scoped, "giottoSpace")
    expect_identical(names(scoped), "a")
    expect_length(spin(scoped, 45)[["a"]], 2L)

    # a second index is the old frame-then-sample form
    expect_error(sp[["atlas", "a"]], "indexed on one axis")
    expect_error(sp["atlas", "a"], "indexed on one axis")
})

test_that("`giottoSpace(g)` with no name gives the whole collection", {
    g <- spin(giotto(), 30, space = "one")
    g <- spatShift(g, dx = 5, space = "two")
    all_sp <- giottoSpace(g)
    # a handle holds one frame, so a collection is a list of handles
    expect_type(all_sp, "list")
    expect_setequal(names(all_sp), c("one", "two"))
    expect_s4_class(all_sp[["one"]], "giottoSpace")
    expect_identical(all_sp[["one"]]@name, "one")
})

test_that("`+` concatenates view steps and merges space frames", {
    v1 <- .demo_view()[1L]
    v2 <- .demo_view()[2L]
    expect_identical(names(v1 + v2), c("filter", "crop"))

    # merging two whole recipes keeps every scope, so each sample still
    # replays only what was recorded for it
    merged <- .demo_space() + .demo_space()
    expect_identical(names(merged), c("a", "b"))
    expect_length(merged, 4L)
    expect_length(merged[["a"]], 2L)
    expect_length(merged[["b"]], 2L)
})

test_that("narrowing rescopes, so split-then-merge reconstructs", {
    # `[i]` narrows without erasing: a surviving step is rescoped to `i`
    # rather than stripped of its scope. Erasing instead -- which is what
    # this did before -- made every step apply to everyone, so merging two
    # narrowings handed each sample the other's transforms.
    sp <- .demo_space()
    merged <- sp["a"] + sp["b"]
    expect_identical(names(merged), c("a", "b"))
    expect_length(merged[["a"]], 1L)
    expect_identical(merged[["a"]][[1L]]$op, "spin")
    expect_length(merged[["b"]], 1L)
    expect_identical(merged[["b"]][[1L]]$op, "spatShift")

    # a narrowed handle still reads back through the two-call seam, which
    # is what the erasure was there to serve
    expect_identical(sp["b"][[NA_character_]][[1L]]$op, "spatShift")

    # merging the same scope twice concatenates rather than overwrites
    twice <- sp["a"] + sp["a"]
    expect_length(twice[["a"]], 2L)
})

test_that("a crop step records the frame its region was read in", {
    g <- spatShift(giotto(), dx = 1, space = "atlas")
    g <- crop(g, c(0, 10, 0, 10), view = "v", space = "atlas")
    g <- crop(g, c(0, 5, 0, 5), view = "v")
    expect_identical(giottoView(g, "v")[1L, "space"], "atlas")
    expect_true(is.na(giottoView(g, "v")[2L, "space"]))
})

test_that("`+` composes views naming different frames", {
    # the frame is per step, so concatenation cannot reinterpret either
    # side and there is nothing to reconcile
    g <- spatShift(giotto(), dx = 1, space = "one")
    g <- spatShift(g, dx = 2, space = "two")
    g <- crop(g, c(0, 10, 0, 10), view = "v", space = "one")
    g <- crop(g, c(0, 10, 0, 10), view = "w", space = "two")
    both <- giottoView(g, "v") + giottoView(g, "w")
    expect_length(both, 2L)
    expect_identical(unlist(both[, "space"]), c("one", "two"))
})

test_that("builder verbs on a recipe record what the gobject route records", {
    # the point of moving the verbs onto the classes is that there is one
    # construction path, so the two surfaces must produce identical objects
    g <- crop(giotto(), c(0, 10, 0, 10), relation = "within", view = "v")
    direct <- crop(new("giottoView"), c(0, 10, 0, 10), relation = "within")
    expect_identical(giottoView(g, "v")@steps, direct@steps)

    g2 <- subset(giotto(), samples = c("a", "b"), view = "v")
    expect_identical(giottoView(g2, "v")@steps,
        subset(new("giottoView"), samples = c("a", "b"))@steps)

    g3 <- spin(giotto(), 30, space = "s")
    direct_sp <- spin(perSampleSpace(name = "s"), 30)
    expect_identical(giottoSpace(g3, "s"), direct_sp)
})

test_that("a recipe carries its own name, so setGiotto() can place it", {
    # `nameData` is the same slot every other named subobject uses, which is
    # what puts recipes in the `as.list()` / `setGiotto()` loop rather than
    # beside it.
    v <- .demo_view()
    expect_true(is(v, "nameData"))
    expect_identical(objName(v), "v")

    g <- giotto()
    g <- setGiotto(g, v)
    expect_identical(giottoViews(g), "v")
    expect_identical(giottoView(g, "v"), v)

    sp <- spin(perSampleSpace("flat"), 30)
    mg <- .fixture_gmulti()
    mg <- setGiotto(mg, sp)
    expect_identical(giottoSpaces(mg), "flat")
    expect_identical(giottoSpace(mg, "flat"), sp)
})

test_that("setGiotto() refuses a recipe that does not say where it goes", {
    # inventing a key would put a frame somewhere nothing resolves against
    g <- giotto()
    expect_error(setGiotto(g, .new_view()), "has no name")
    expect_error(setGiotto(g, perSampleSpace()), "has no name")

    # naming it is the way through
    v <- .new_view()
    objName(v) <- "named"
    expect_identical(giottoViews(setGiotto(g, v)), "named")
})

test_that("as.list() is the export seam and round-trips losslessly", {
    v <- .demo_view()
    lv <- as.list(v)
    expect_type(lv, "list")
    # name-keyed, like the space form and like `@view` itself -- this is
    # what carries a recipe's destination through `setGiotto()`
    expect_named(lv, "v")
    expect_named(lv$v, "steps")

    g <- giotto()
    giottoView(g, "from_obj") <- v
    giottoView(g, "from_list") <- lv
    # the CONTENT round-trips; the name is the key it was placed under, so
    # the same recipe slotted twice differs by name and nothing else
    expect_identical(giottoView(g, "from_obj")@steps,
        giottoView(g, "from_list")@steps)
    expect_identical(objName(giottoView(g, "from_obj")), "from_obj")
    expect_identical(objName(giottoView(g, "from_list")), "from_list")

    # the flat hand-written form is still accepted, and arrives unnamed
    flat <- .as_giotto_view(list(steps = v@steps))
    expect_identical(flat@steps, v@steps)
    expect_true(is.na(objName(flat)))

    sp <- .demo_space()
    lsp <- as.list(sp)
    expect_named(lsp, "atlas")
    expect_named(lsp$atlas, c("kind", "steps"))
    mg <- .fixture_gmulti()
    giottoSpace(mg, "atlas") <- lsp
    expect_identical(giottoSpace(mg, "atlas"), sp)

    # the kind is NAMED in the export rather than inferred: both kinds hold
    # the same slots now, so there is no shape left to infer it from
    ps <- perSampleSpace("flat")
    ps <- spin(ps, 30)
    giottoSpace(mg, "flat") <- as.list(ps)
    expect_s4_class(giottoSpace(mg, "flat"), "perSampleSpace")
    expect_identical(giottoSpace(mg, "flat"), ps)
})

test_that("the recipe classes carry no closure and no external pointer", {
    # Q7's guarantee, restated against the class container: a recipe has to
    # survive saveRDS and reach a worker, and that is a property of the
    # steps, which the class only holds.
    .no_live_refs <- function(x) {
        if (is.function(x)) return(FALSE)
        if (inherits(x, "externalptr") ||
            identical(typeof(x), "externalptr")) return(FALSE)
        if (is.environment(x)) return(FALSE)
        if (is.list(x)) return(all(vapply(x, .no_live_refs, logical(1L))))
        TRUE
    }
    expect_true(.no_live_refs(.demo_view()@steps))
    expect_true(.no_live_refs(.demo_space()@steps))
})

test_that("validObject rejects a hand-poked recipe", {
    v <- .demo_view()
    v@steps[[1L]]$predicate <- "cluster =="
    expect_error(validObject(v), "does not parse")

    sp <- .demo_space()
    sp@steps[[1L]]$op <- "teleport"
    expect_error(validObject(sp), "unknown transform")
})

test_that("show() prints without error for both recipes", {
    expect_output(show(.demo_view()), "giottoView")
    expect_output(show(.demo_space()), "combinedSpace")
    expect_output(show(spin(perSampleSpace("s"), 30)), "perSampleSpace")
    # a member step has no `op`, so the summary line must not read one
    expect_output(show(combinedSpace(c("a", "b"), name = "atlas")),
        "member\\{a,b\\}")
})


test_that("crop steps in different frames resolve in their own frames", {
    # The frame is per step, so one view can crop in an alternate frame and
    # then in the native one. Under a view-level field this was an error.
    g <- .fixture_giotto()
    sl <- getSpatialLocations(g, output = "data.table")
    box <- c(mean(range(sl$x_index)) - 1500, mean(range(sl$x_index)) + 1500,
             mean(range(sl$y_index)) - 1500, mean(range(sl$y_index)) + 1500)
    dx <- 3000
    g <- spatShift(g, dx = dx, space = "shifted")

    # same box, read once in the shifted frame and once natively
    g <- crop(g, box + c(dx, dx, 0, 0), view = "mixed", space = "shifted")
    g <- crop(g, box, view = "mixed")
    v <- giottoView(g, "mixed")
    expect_identical(unlist(v[, "space"]), c("shifted", NA_character_))

    # each step is evaluated in the frame it names, so the two select the
    # same cells and the intersection equals either one alone.
    #
    # `slots =` keeps this on the cell axis: `.apply_crops_geometrically()`
    # clips points and images with the recorded region and no reference to
    # any frame, so a non-native-frame crop reaching them mismatches. That
    # gap predates the frame moving onto the step -- it fires for any view
    # bound to a non-identity space -- and closing it needs the
    # region-reprojection machinery GiottoClass does not have yet.
    g <- crop(g, box, view = "native_only")
    keyed <- c("cell_metadata", "spatial_locs", "expression")
    expect_setequal(
        pDataDT(resolveRecipe(g, view = "mixed", slots = keyed))$cell_ID,
        pDataDT(resolveRecipe(g, view = "native_only", slots = keyed))$cell_ID)
})

# `space =` on giottoMulti getters ####

test_that("space= on a gmulti getter resolves against the multi, not children", {
    mg <- .fixture_gmulti()
    mg <- spatShift(mg, dx = 100, space = "atlas", samples = "b")

    # the space is registered on the parent; children's @spaces are empty.
    # Forwarding the NAME made each child resolve it against its own slot
    # and fail with "'atlas' is not a registered space".
    read <- function(s, ...) getSpatialLocations(mg, samples = s, ...)[]
    expect_identical(read("b", space = "atlas")$x_index, read("b")$x_index + 100)
    # the step was scoped to `b`, so `a` is untouched
    expect_identical(read("a", space = "atlas")$x_index, read("a")$x_index)
})

test_that("a combinedSpace folds its members into one object", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    mg <- spatShift(mg, dx = 100, space = "shared", samples = "b")
    out <- getSpatialLocations(mg, space = "shared")
    expect_s4_class(out, "spatLocsObj")
    expect_setequal(out[]$cell_ID, spatIDs(mg))
    native_b <- getSpatialLocations(mg, samples = "b")[]
    in_b <- match(native_b$cell_ID, out[]$cell_ID)
    expect_equal(out[]$x_index[in_b], native_b$x_index + 100)
    expect_s3_class(getSpatialLocations(mg, space = "shared",
        output = "data.table"), "data.table")
    # samples = narrows the members
    expect_identical(
        .samples_of(getSpatialLocations(mg, space = "shared", samples = "a")),
        "a")
})

test_that("polygons fold in a combinedSpace; images are read one at a time", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    mg <- spatShift(mg, dx = 100, space = "shared", samples = "b")
    gp <- getPolygonInfo(mg, space = "shared", return_giottoPolygon = TRUE)
    expect_s4_class(gp, "giottoPolygon")
    expect_setequal(unique(sub("::.*", "", spatIDs(gp))), c("a", "b"))
    expect_identical(length(spatIDs(gp)), sum(vapply(c("a", "b"),
        function(s) length(spatIDs(getPolygonInfo(mg, samples = s,
            return_giottoPolygon = TRUE))), integer(1L))))
    # rasters do not fold, so a shared frame still reads one sample
    expect_error(getGiottoImage(mg), "one sample at a time.*Samples")
    expect_error(getGiottoImage(mg, space = "shared"), "one sample at a time")
    expect_s4_class(getGiottoImage(mg, samples = "b", space = "shared"),
        "giottoLargeImage")
    imgs <- getGiottoImage(mg, space = "shared", per_sample = TRUE)
    expect_named(imgs, c("a", "b"))
    # per_sample keeps a combinedSpace's members apart
    expect_named(getPolygonInfo(mg, space = "shared", per_sample = TRUE),
        c("a", "b"))
})

test_that("spatValues reads every sample's locations into one table", {
    mg <- .fixture_gmulti()
    sv <- spatValues(mg, feats = c("x_index", "y_index"))
    expect_setequal(sv$cell_ID, spatIDs(mg))
    expect_identical(sv[startsWith(cell_ID, "b::")]$x_index,
        getSpatialLocations(mg, samples = "b")[]$x_index)
})

test_that("a combinedSpace reads only its members and rejects others", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "only_a") <- combinedSpace("a")
    mg <- spatShift(mg, dx = 1, space = "only_a", samples = "a")
    expect_identical(.samples_of(getSpatialLocations(mg, space = "only_a")),
        "a")
    expect_error(getSpatialLocations(mg, space = "only_a", samples = "b"),
        "not members of combinedSpace")
})

test_that("a combinedSpace and a view keep the members the view keeps", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    mg <- spatShift(mg, dx = 100, space = "shared", samples = "b")
    mg <- subset(mg, samples = "b", view = "only_b")
    out <- getSpatialLocations(mg, space = "shared", view = "only_b")
    expect_identical(.samples_of(out), "b")
})

test_that("a gmulti getter takes only a space the object owns", {
    mg <- .fixture_gmulti()
    mg <- spatShift(mg, dx = 100, space = "atlas", samples = "b")

    # A handle is how the parent talks to its children, not how a caller
    # talks to the parent. Reading through a detached frame would produce
    # content whose frame name resolves against nothing on this object.
    expect_error(getSpatialLocations(mg, space = giottoSpace(mg, "atlas")),
        "must be the name of a space registered on this object")
})

# a view is evaluated at the gmulti level only ####

test_that("a view resolves once at the parent, in global IDs", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == 1, view = "v")

    co <- GiottoClass:::.default_view_coordinator(mg)
    keep <- resolveKeep(co, mg, giottoView(mg, "v"))$vector
    # filters read joint metadata and crops read fused coordinates, both
    # keyed by sample::id -- so one evaluation answers for every child
    expect_true(all(grepl("::", keep)))
    expect_gt(length(unique(sub("::.*", "", keep))), 1L)
})

test_that("gmulti getters honour a view, narrowing children by that set", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == 1, view = "v")
    co <- GiottoClass:::.default_view_coordinator(mg)
    keep <- resolveKeep(co, mg, giottoView(mg, "v"))$vector

    # forwarding the NAME made each child resolve it against its own empty
    # @view and fail with "no view named 'v'"
    out <- lapply(c(a = "a", b = "b"), function(s) {
        getSpatialLocations(mg, view = "v", samples = s)
    })
    # the parent speaks globals, and so does what it returns
    expect_setequal(unlist(lapply(out, function(x) x[]$cell_ID)), keep)
    # and it narrows: unfiltered is strictly larger
    expect_gt(nrow(getSpatialLocations(mg, samples = "a")[]), nrow(out$a[]))

    # cell-keyed polygons take the same set
    polys <- lapply(c("a", "b"), function(s) {
        getPolygonInfo(mg, view = "v", samples = s)
    })
    expect_identical(sum(vapply(polys, nrow, numeric(1L))),
        as.numeric(length(keep)))
})

test_that("multi polygons come back namespaced in every output form", {
    mg <- .fixture_gmulti()
    for (s in c("a", "b")) {
        sv <- getPolygonInfo(mg, samples = s)
        expect_true(all(startsWith(terra::values(sv)$poly_ID,
            paste0(s, "::"))))
    }
    gps <- getPolygonInfo(mg, samples = "b", return_giottoPolygon = TRUE)
    expect_true(all(startsWith(spatIDs(gps), "b::")))
    expect_error(getPolygonInfo(mg), "one sample at a time")
    # the children keep their own IDs
    expect_false(any(grepl("::", spatIDs(mg@objects$a[["spatial_info"]][[1]]))))
})

test_that("a loose giotto still resolves its own view", {
    # parent-only evaluation is a giottoMulti rule; a standalone object is
    # its own scope and is unaffected
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == 1, view = "gv")
    expect_gt(nrow(getSpatialLocations(g)[]),
        nrow(getSpatialLocations(g, view = "gv")[]))
})

test_that("a gmulti getter takes only a view the object owns", {
    mg <- .fixture_gmulti()
    mg <- subset(mg, leiden_clus == 1, view = "v")
    # same ownership rule as spaces: handles are the internal channel
    expect_error(getSpatialLocations(mg, view = giottoView(mg, "v")),
        "must be the name of a view registered on this object")
})

# combinedSpace membership is closed ####

test_that("a broadcast step on a combinedSpace expands to its members", {
    cs <- combinedSpace(c("a", "b"), name = "atlas")
    cs <- spin(cs, 30)

    # the member names are written INTO the step, so the recipe states its
    # own scope rather than leaving it to be inferred from record order
    expect_identical(cs[[length(cs)]]$samples, c("a", "b"))
    expect_identical(
        GiottoClass:::.as_giotto_space(as.list(cs), name = "atlas")[["a"]],
        cs[["a"]])
})

test_that("a broadcast step does not reach a non-member", {
    # Left unscoped, `[[` handed the step to any name at all, so a sample
    # outside the layout was transformed as if it were in it -- against the
    # documented closed membership of a combinedSpace.
    cs <- combinedSpace(c("a", "b"), name = "atlas")
    cs <- spin(cs, 30)
    cs <- spatShift(cs, dx = 5, samples = "a")

    expect_length(cs[["a"]], 2L)
    expect_length(cs[["b"]], 1L)
    expect_length(cs[["c"]], 0L)
})

test_that("a perSampleSpace broadcast still reaches an unnamed sample", {
    # open membership by design: this is the difference between the kinds,
    # not an oversight shared with combinedSpace
    ps <- perSampleSpace(name = "upright")
    ps <- spin(ps, 30)
    expect_null(ps[[1L]]$samples)
    expect_length(ps[["anyone"]], 1L)
})

test_that("an unscoped step on a memberless combinedSpace is refused", {
    # it would be recorded reaching nobody -- a dead step that looks live
    expect_error(spin(combinedSpace(name = "atlas"), 30),
        "cannot take an unscoped step")
    # both remedies work
    expect_s4_class(spin(combinedSpace(name = "atlas"), 30, samples = "a"),
        "combinedSpace")
    expect_s4_class(spin(combinedSpace(c("a", "b"), name = "atlas"), 30),
        "combinedSpace")
})


# --- combine* forward view/space ------------------------------------------
# These functions are the data-fetch layer GiottoVisuals plots through, so a
# view or space they swallow is a plot silently drawn on the wrong cells or
# in the wrong frame -- no error to notice.

test_that("space applies with no view supplied", {
    # `view` and `space` are independent knobs. The pre-0.7.2 `materialize()`
    # dispatched on view = "character", so naming a frame alone used to fail
    # on dispatch rather than return the frame; `resolveRecipe()` takes `view` as a
    # named argument defaulting to NULL, which is what that always was.
    g <- .fixture_giotto()
    giottoSpace(g, "scaled") <- spin(perSampleSpace("scaled"), 30)

    plain <- suppressWarnings(combineMetadata(g, verbose = FALSE))
    framed <- suppressWarnings(
        combineMetadata(g, space = "scaled", verbose = FALSE))

    expect_identical(nrow(framed), nrow(plain))
    expect_false(isTRUE(all.equal(framed$x_index, plain$x_index)))
})

test_that("combineCellData(space=) reaches every sample of a gmulti", {
    # the frame is registered on the PARENT only -- a child cannot resolve
    # the name, so this passes only if the parent resolved it first
    mg <- .fixture_gmulti()
    giottoSpace(mg, "scaled") <- spin(perSampleSpace("scaled"), 30)

    plain <- suppressWarnings(combineCellData(mg, per_sample = TRUE))
    framed <- suppressWarnings(combineCellData(mg, space = "scaled",
        per_sample = TRUE))

    expect_named(framed, c("a", "b"))
    for (nm in c("a", "b")) {
        x <- framed[[nm]][[1L]]
        y <- plain[[nm]][[1L]]
        expect_identical(nrow(x), nrow(y))
        # centroids and polygon vertices both moved
        expect_false(isTRUE(all.equal(x$x_index, y$x_index)))
        expect_false(isTRUE(all.equal(x$x, y$x)))
    }
})

test_that("combineCellData(view=) narrows every sample at the parent", {
    mg <- .fixture_gmulti()
    plain <- suppressWarnings(combineCellData(mg, per_sample = TRUE))
    mg <- subset(mg, leiden_clus == 1, view = "sub")
    viewed <- suppressWarnings(combineCellData(mg, view = "sub",
        per_sample = TRUE))

    for (nm in c("a", "b")) {
        n_view <- length(unique(viewed[[nm]][[1L]]$cell_ID))
        n_all <- length(unique(plain[[nm]][[1L]]$cell_ID))
        expect_lt(n_view, n_all)
        expect_gt(n_view, 0L)
    }
    # both children resolve against the same joint metadata, so they narrow
    # to the same count -- a per-child resolution could not guarantee this
    expect_identical(
        length(unique(viewed$a[[1L]]$cell_ID)),
        length(unique(viewed$b[[1L]]$cell_ID))
    )
})

test_that("combineCellData on a multi reads one frame, in global IDs", {
    mg <- .fixture_gmulti()
    expect_error(suppressWarnings(combineCellData(mg)),
        "polygons are read one sample at a time")
    a <- suppressWarnings(combineCellData(mg, samples = "a"))[[1L]]
    expect_true(all(startsWith(a$cell_ID, "a::")))
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    both <- suppressWarnings(combineCellData(mg, space = "shared"))[[1L]]
    expect_setequal(unique(sub("::.*", "", both$cell_ID)), c("a", "b"))
    expect_identical(nrow(both), 2L * nrow(a))
})

test_that("combineMetadata(space=) reaches every sample of a gmulti", {
    mg <- .fixture_gmulti()
    giottoSpace(mg, "scaled") <- spin(perSampleSpace("scaled"), 30)

    plain <- suppressWarnings(combineMetadata(mg, verbose = FALSE,
        per_sample = TRUE))
    framed <- suppressWarnings(combineMetadata(mg, space = "scaled",
        verbose = FALSE, per_sample = TRUE))

    expect_named(framed, c("a", "b"))
    for (nm in c("a", "b")) {
        expect_identical(nrow(framed[[nm]]), nrow(plain[[nm]]))
        expect_false(isTRUE(
            all.equal(framed[[nm]]$x_index, plain[[nm]]$x_index)))
    }
})


# --- combineFeatureOverlapData reads any points carrier --------------------

test_that("combineFeatureOverlapData returns the as.data.table point shape", {
    # This site used to call .spatvector_to_dt() directly, which is only the
    # in-memory half of as.data.table() -- so it was the one place in the
    # combine family that a backed points store could not be read through.
    # Pinning the column set here because the swap changes it: terra's geom
    # bookkeeping (geom / part / hole) is gone, and what remains is what the
    # sibling `combineFeatureData()` already returned.
    g <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    g <- updateGiottoObject(g)
    sel <- list(rna = c("Mlc1", "Gfap"))

    ov <- suppressWarnings(
        combineFeatureOverlapData(g, poly_info = "aggregate", sel_feats = sel))
    fd <- suppressWarnings(
        combineFeatureData(g, spat_unit = "aggregate", sel_feats = sel))

    expect_true(all(c("feat_ID", "feat_ID_uniq", "x", "y") %in% names(ov$rna)))
    # the terra-only geometry bookkeeping is no longer emitted
    expect_false(any(c("geom", "part", "hole") %in% names(ov$rna)))
    # and the two branches spatInSituPlotPoints() chooses between now agree
    # on the point columns they share
    shared <- intersect(names(ov$rna), names(fd$rna))
    expect_true(all(c("feat_ID", "feat_ID_uniq", "x", "y") %in% shared))

    # the overlap filter still narrows to overlapped points only
    expect_gt(nrow(ov$rna), 0L)
    expect_true(all(ov$rna$feat_ID %in% sel$rna))
})

# --- One scope per resolve op ----------------------------------------------
# A resolve op computes ONE surviving cell set, in one spat_unit's ID
# vocabulary. These pin that down on an object whose two spat_units share no
# cell_IDs -- the shape a cells + nuclei (or cells + bins) object has, and the
# one a same-vocabulary fixture like the vizgen mini cannot catch: a set from
# one unit narrows the other to nothing, silently.

# fixture — the visium mini plus a `nucleus` unit at the same coordinates
# under disjoint IDs (`nuc_*`), with a `nuc_size` column only it carries
.fixture_two_units <- function() {
    g <- .fixture_giotto()
    ex <- getExpression(g, values = "raw", output = "matrix")
    colnames(ex) <- paste0("nuc_", colnames(ex))
    g <- setExpression(g, createExprObj(ex, name = "raw",
        spat_unit = "nucleus", feat_type = "rna"), verbose = FALSE)
    sl <- getSpatialLocations(g, output = "data.table")
    sl[, cell_ID := paste0("nuc_", cell_ID)]
    g <- setSpatialLocations(g, createSpatLocsObj(sl, name = "raw",
        spat_unit = "nucleus"), verbose = FALSE)
    cm <- data.table::data.table(cell_ID = sl$cell_ID,
        nuc_size = seq_len(nrow(sl)))
    setCellMetadata(g, createCellMetaObj(cm, spat_unit = "nucleus",
        feat_type = "rna"), verbose = FALSE)
}

.n_locs <- function(g, spat_unit) {
    nrow(getSpatialLocations(g, spat_unit = spat_unit,
        output = "data.table"))
}

test_that("resolve narrows the requested spat_unit and leaves the rest", {
    g <- .fixture_two_units()
    g <- crop(g, .box_at_centre(g), view = "roi")
    n_all <- .n_locs(g, "cell")

    out <- resolveRecipe(g, view = "roi", spat_unit = "cell")
    n_cell <- .n_locs(out, "cell")
    expect_gt(n_cell, 0L)
    expect_lt(n_cell, n_all)
    expect_identical(.n_locs(out, "nucleus"), n_all)
})

test_that("resolve computes the surviving set in the requested unit's IDs", {
    g <- .fixture_two_units()
    g <- crop(g, .box_at_centre(g), view = "roi")
    n_cell <- .n_locs(resolveRecipe(g, view = "roi"), "cell")

    out <- resolveRecipe(g, view = "roi", spat_unit = "nucleus")
    nuc <- getSpatialLocations(out, spat_unit = "nucleus",
        output = "data.table")
    # same coordinates, so the same count -- but read in nucleus IDs
    expect_identical(nrow(nuc), n_cell)
    expect_true(all(startsWith(nuc$cell_ID, "nuc_")))
    expect_identical(.n_locs(out, "cell"), .n_locs(g, "cell"))
})

test_that("a getter resolves in the spat_unit of the subobject it reads", {
    g <- .fixture_two_units()
    g <- crop(g, .box_at_centre(g), view = "roi")
    n_cell <- nrow(getSpatialLocations(g, spat_unit = "cell", view = "roi",
        output = "data.table"))
    expect_gt(n_cell, 0L)
    expect_identical(nrow(getSpatialLocations(g, spat_unit = "nucleus",
        view = "roi", output = "data.table")), n_cell)
})

test_that("a filter step reads the resolve op's spat_unit", {
    g <- .fixture_two_units()
    # `nuc_size` exists only on the nucleus unit's metadata
    g <- subset(g, nuc_size <= 10, view = "small")
    out <- resolveRecipe(g, view = "small", spat_unit = "nucleus")
    expect_identical(.n_locs(out, "nucleus"), 10L)
})

test_that("a filter step recorded on another spat_unit is an error", {
    g <- .fixture_two_units()
    g <- subset(g, leiden_clus == "1", spat_unit = "cell", view = "c1")
    expect_error(resolveRecipe(g, view = "c1", spat_unit = "nucleus"),
        "filter step reads spat_unit 'cell'")
})

test_that("an extending coordinator's keep reaches the in-memory leaves", {
    # A coordinator's `resolveKeep()` fills in the forms of the coordinators
    # it extends. This one computes nothing itself: it takes the in-memory
    # set from its parent and adds a form of its own, the way a backed
    # coordinator with no fast path for a step would. Its in-memory
    # subobjects then fall through to the dataTableCoordinator leaves, which
    # must find their `vector` form.
    setClass("_test_child_coord_", contains = "dataTableCoordinator",
        where = globalenv())
    on.exit(removeClass("_test_child_coord_", where = globalenv()),
        add = TRUE)
    seen <- new.env(parent = emptyenv())
    setMethod("resolveKeep", signature(coordinator = "_test_child_coord_"),
        function(coordinator, gobject, view, ...) {
            k <- callNextMethod()
            if (is.null(k)) return(NULL)
            k$child <- rev(k$vector)
            seen$keep <- k
            k
        },
        where = globalenv())
    # runs before the removeClass above: a method outliving its class warns
    on.exit(removeMethod("resolveKeep", "_test_child_coord_",
        where = globalenv()), add = TRUE, after = FALSE)

    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == "1", view = "c1")
    out <- resolveRecipe(g, coordinator = new("_test_child_coord_"), view = "c1")

    expect_setequal(names(seen$keep), c("vector", "child"))
    expect_equal(nrow(pDataDT(out)), sum(pDataDT(g)$leiden_clus == "1"))
})

test_that("project_region() moves a region between frames", {
    g <- spatShift(giotto(), dx = 100, dy = 0, space = "shifted")
    sp <- giottoSpace(g, "shifted")
    wkt <- "POLYGON ((0 0, 10 0, 10 10, 0 10, 0 0))"
    # both native: returned as given
    expect_identical(project_region(wkt), wkt)
    # native -> shifted, and back
    there <- project_region(wkt, to_space = sp)
    expect_equal(as.vector(terra::ext(there)), c(100, 110, 0, 10),
        ignore_attr = TRUE)
    back <- project_region(there, from_space = sp)
    expect_equal(as.vector(terra::ext(back)), c(0, 10, 0, 10),
        ignore_attr = TRUE)
})

test_that("a geometric crop clips in the frame its step was drawn in", {
    # The crop is drawn in "shifted", 100 units right of native. Points are
    # returned native, so the region has to come back 100 units before it
    # clips: the point at x = 5 survives, the one at x = 105 does not.
    g <- spatShift(giotto(), dx = 100, dy = 0, space = "shifted")
    g <- crop(g, c(100, 110, 0, 10), space = "shifted", view = "v")
    gp <- createGiottoPoints(data.frame(x = c(5, 105), y = c(4, 6),
        feat_ID = c("a", "b")))

    out <- resolveRecipe(gp, dataTableCoordinator(), view = giottoView(g, "v"),
        spaces = g@spaces)
    expect_identical(out$feat_ID, "a")

    expect_error(resolveRecipe(gp, dataTableCoordinator(),
        view = giottoView(g, "v"), spaces = list()),
        "drawn in space 'shifted'")
})


test_that("network getters take a view", {
    g <- .fixture_giotto()
    g <- subset(g, leiden_clus == 1, view = "c1")
    keep <- spatIDs(resolveRecipe(g, view = "c1"))
    sn <- getSpatialNetwork(g, view = "c1", output = "networkDT")
    expect_lt(nrow(sn), nrow(getSpatialNetwork(g, output = "networkDT")))
    expect_true(all(c(sn$from, sn$to) %in% keep))
    nn <- getNearestNetwork(g, view = "c1", output = "data.table")
    expect_true(all(c(nn$from, nn$to) %in% keep))
    expect_identical(
        data.table::as.data.table(getGiotto(g, slot = "nn_network",
            view = "c1")), nn)
})
