test_that("affine2d stores its construction convention and accepts overrides", {
    m <- matrix(c(2, 3, 0, 5, 7, 0, 10, 11, 1), nrow = 3L)
    xy <- matrix(c(1, 2, 3, 4), ncol = 2L)
    points <- terra::vect(xy, type = "points")
    coordinates <- function(x) unname(terra::crds(x, df = FALSE))

    post <- affine(m)
    pre <- affine(m, pre_multiply = TRUE)
    expect_true(pre@pre_multiply)
    expect_false(post@pre_multiply)
    expect_equal(coordinates(affine(points, pre)), coordinates(
        affine(points, m, pre_multiply = TRUE)
    ))
    expect_equal(coordinates(affine(points, pre, pre_multiply = FALSE)),
                 coordinates(affine(points, post)))
    expect_equal(coordinates(affine(points, post, pre_multiply = TRUE)),
                 coordinates(affine(points, pre)))

    transform <- matrix(c(1, 2, -1, 4), nrow = 2L)
    first <- affine(points, pre)
    for (order in c(FALSE, TRUE)) {
        combined <- affine(pre, transform, pre_multiply = order)
        expect_equal(coordinates(affine(points, combined)),
                     coordinates(affine(first, transform, pre_multiply = order)))
    }
    expect_equal(coordinates(affine(points, affine(pre, transform))),
                 coordinates(affine(first, transform, pre_multiply = TRUE)))

    legacy <- post
    attr(legacy, "pre_multiply") <- NULL
    expect_equal(coordinates(affine(points, legacy)),
                 coordinates(affine(points, post)))
})
