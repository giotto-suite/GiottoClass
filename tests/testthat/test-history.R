# recordGiottoStep(): one recording function, in call mode or with explicit
# values, and one step per operation.

g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)

.last_step <- function(x) {
    h <- x@parameters
    attr(h[[length(h)]], "step")
}
.n_steps <- function(x) length(x@parameters)

test_that("with only the object, a step records the calling function", {
    my_step <- function(gobject, k = 3) recordGiottoStep(gobject)
    s <- .last_step(my_step(g, k = 5))
    expect_identical(s$fn, "my_step")
    expect_identical(s$params$k, "5")
    expect_identical(names(tail(my_step(g)@parameters, 1L)),
        paste0(.n_steps(g), "_my_step"))
})

test_that("internal helpers and S4 dispatch frames are passed over", {
    .helper <- function(gobject) recordGiottoStep(gobject, description = "_x")
    outer_fn <- function(gobject, a = 1) .helper(gobject)
    expect_identical(.last_step(outer_fn(g, a = 2))$fn, "outer_fn")
    # an S4 method whose formals differ from its generic's runs in `.local`
    setGeneric("histProbe", function(x, ...) standardGeneric("histProbe"))
    on.exit(removeGeneric("histProbe"), add = TRUE)
    setMethod("histProbe", "giotto", function(x, extra = 1, ...) {
        recordGiottoStep(x)
    })
    s <- .last_step(histProbe(g, extra = 7))
    expect_identical(s$fn, "histProbe")
    expect_identical(s$params$extra, "7")
})

test_that("explicit values are recorded as given", {
    s <- .last_step(recordGiottoStep(g, fn = "createNetwork",
        params = list(param = "kNNNetworkParam", k = 8L)))
    expect_identical(s$fn, "createNetwork")
    expect_identical(s$params$k, 8L)
    s <- .last_step(recordGiottoStep(g, fn = "manual edit",
        status = "unattributed"))
    expect_identical(s$status, "unattributed")
})

test_that("recording off skips ok steps but not failures", {
    rlang::local_options(giotto.update_param = FALSE)
    expect_identical(.n_steps(recordGiottoStep(g, fn = "x")), .n_steps(g))
    expect_identical(.n_steps(recordGiottoStep(g, fn = "x",
        status = "error", error = "boom")), .n_steps(g) + 1L)
})

test_that("update_giotto_params() keeps its frame count", {
    rlang::local_options(lifecycle_verbosity = "quiet")
    inner <- function(gobject) update_giotto_params(gobject, toplevel = 3)
    outer_call <- function(gobject, z = 1) inner(gobject)
    expect_identical(.last_step(outer_call(g, z = 4))$fn, "outer_call")
    direct <- function(gobject) update_giotto_params(gobject)
    expect_identical(.last_step(direct(g))$fn, "direct")
    # 1 named update_giotto_params itself, which no caller meant
    one <- function(gobject) update_giotto_params(gobject, toplevel = 1)
    expect_identical(.last_step(one(g))$fn, "one")
    expect_identical(.n_steps(update_giotto_params(g, toplevel = -1)),
        .n_steps(g))
})

test_that("an operation records one step, named for what the user called", {
    cases <- list(
        createSpatialNetwork = function() createSpatialNetwork(g,
            method = "kNN", k = 5),
        createSpatialKNNnetwork = function() createSpatialKNNnetwork(g, k = 5),
        createNearestNetwork = function() createNearestNetwork(g,
            verbose = FALSE),
        createNetwork = function() createNetwork(g, kNNNetworkParam(k = 4)),
        processData = function() processData(g,
            spatialSmoothParam(smoothing = 0.5), key = "@expression/rna/raw/"),
        calculateLabelProportions = function() calculateLabelProportions(g,
            labels = "leiden_clus", group_method = "spatialnetwork",
            spatial_network_name = "Delaunay_network", output = "gobject"),
        subsetGiotto = function() subset(g, cells = head(spatIDs(g), 50))
    )
    for (fn in names(cases)) {
        out <- cases[[fn]]()
        expect_identical(.n_steps(out), .n_steps(g) + 1L, info = fn)
        expect_identical(.last_step(out)$fn, fn, info = fn)
    }
    # a verb records the settings its param ran with
    s <- .last_step(createNetwork(g, kNNNetworkParam(k = 4)))
    expect_identical(s$params$param, "kNNNetworkParam")
    expect_identical(s$params$k, 4L)
})

test_that("a multi build writing into each sample is one step", {
    mg <- createGiottoMulti(list(a = g, b = g))
    out <- createSpatialNetwork(mg, method = "kNN", k = 5)
    expect_identical(.n_steps(out), .n_steps(mg) + 1L)
    expect_identical(.last_step(out)$fn, "createSpatialNetwork")
})

test_that("objHistory() reads a multi's own steps", {
    mg <- createGiottoMulti(list(a = g, b = g))
    out <- createSpatialNetwork(mg, method = "kNN", k = 5)
    h <- objHistory(out)
    expect_s3_class(h, "ghistory")
    expect_identical(h[[length(h)]]$fn, "createSpatialNetwork")
    expect_length(objHistory(mg), 0L)
})
