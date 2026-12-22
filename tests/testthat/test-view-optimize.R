.cstep <- function(region, space = NA_character_, relation = "intersects",
    geom = "centroid") {
    GiottoClass:::.view_step_crop(GiottoClass:::.normalize_crop_region(region),
        relation = relation, geom = geom, space = space)
}
.opt <- function(steps, spaces = NULL) {
    GiottoClass:::.optimize_steps(steps, spaces)
}

test_that("native centroid crops fold into one step, boxes staying boxes", {
    out <- .opt(list(.cstep(c(0, 10, 0, 5)), .cstep(c(5, 20, 1, 3))))
    expect_length(out, 1L)
    expect_identical(out[[1L]]$region, c(5, 10, 1, 3))

    out <- .opt(list(.cstep(c(0, Inf, -Inf, 5)), .cstep(c(-Inf, 10, 2, Inf))))
    expect_identical(out[[1L]]$region, c(0, 10, 2, 5))

    # a box and a triangle fold to their overlap, as WKT
    tri <- "POLYGON ((0 0, 10 0, 5 8, 0 0))"
    out <- .opt(list(.cstep(c(0, 10, 0, 4)), .cstep(tri)))
    expect_length(out, 1L)
    expect_type(out[[1L]]$region, "character")
    expect_equal(unname(as.vector(terra::ext(terra::vect(out[[1L]]$region)))),
        c(0, 10, 0, 4))
})

test_that("crops that cannot fold are left as recorded", {
    # disjoint: the steps themselves select nothing
    disjoint <- list(.cstep(c(0, 10, 0, 5)), .cstep(c(20, 30, 0, 5)))
    expect_identical(.opt(disjoint), disjoint)
    # different relations, and polygon crops
    mixed <- list(.cstep(c(0, 10, 0, 5)),
        .cstep(c(5, 20, 1, 3), relation = "within"))
    expect_length(.opt(mixed), 2L)
    poly <- list(.cstep(c(0, 10, 0, 5), geom = "poly"),
        .cstep(c(5, 20, 1, 3), geom = "poly"))
    expect_identical(.opt(poly), poly)
})

test_that("a crop moves into the native frame through its space", {
    skip_if_not_installed("GiottoData")
    g <- suppressMessages(GiottoData::loadGiottoMini("vizgen",
        verbose = FALSE))
    g <- spin(g, 30, x0 = 0, y0 = 0, space = "rot")
    g <- rescale(g, fx = 2, fy = 0.5, x0 = 0, y0 = 0, space = "aniso")
    # axis-preserving: still a box, with open sides kept
    out <- .opt(list(.cstep(c(0, 100, -Inf, 50), space = "aniso")), g@spaces)
    expect_true(is.na(out[[1L]]$space))
    expect_equal(out[[1L]]$region, c(0, 50, -Inf, 100))
    # rotated: a parallelogram
    out <- .opt(list(.cstep(c(0, 100, 0, 50), space = "rot")), g@spaces)
    expect_type(out[[1L]]$region, "character")
    expect_identical(nrow(terra::geom(terra::vect(out[[1L]]$region))), 5L)
})

test_that("optimized views keep the cells the recorded steps keep", {
    skip_if_not_installed("GiottoData")
    g <- suppressMessages(GiottoData::loadGiottoMini("vizgen",
        verbose = FALSE))
    g <- spin(g, 30, x0 = 0, y0 = 0, space = "rot")
    g <- rescale(g, fx = 2, fy = 0.5, x0 = 0, y0 = 0, space = "aniso")
    su <- "aggregate"
    window <- function(space, q) {
        xy <- spatValues(g, c("x_index", "y_index"), space = space,
            spat_unit = su, verbose = FALSE)
        unname(c(stats::quantile(xy$x_index, q[1:2]),
            stats::quantile(xy$y_index, q[3:4])))
    }
    # the recorded steps, run one at a time
    unoptimized <- function(steps) {
        car <- GiottoClass:::.crop_carriers(g, spat_unit = su)
        Reduce(intersect, lapply(steps, function(s) {
            GiottoClass:::.cells_in_crop_step(g, s, car)
        }))
    }
    w_rot <- window("rot", c(.3, .7, .3, .7))
    w_aniso <- window("aniso", c(.2, .6, .4, .9))
    steps <- list(.cstep(w_rot, space = "rot"),
        .cstep(w_aniso, space = "aniso"))
    expect_length(.opt(steps, g@spaces), 1L)

    g <- crop(g, w_rot, view = "v", space = "rot")
    g <- crop(g, w_aniso, view = "v", space = "aniso")
    got <- spatValues(g, "x_index", spat_unit = su, view = "v",
        verbose = FALSE)$cell_ID
    expect_gt(length(got), 0L)
    expect_setequal(got, unoptimized(steps))
    # the recorded view is untouched
    expect_length(giottoView(g, "v")@steps, 2L)
})

test_that("um_per_unit defaults to 1 and survives old instructions", {
    expect_identical(createGiottoInstructions()$um_per_unit, 1)
    g <- giotto()
    old <- g@instructions
    old$um_per_unit <- NULL
    instructions(g) <- old
    expect_identical(instructions(g, "um_per_unit"), 1)
    instructions(g, "um_per_unit") <- 0.12
    expect_identical(instructions(g, "um_per_unit"), 0.12)
})
