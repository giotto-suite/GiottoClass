test_that("Python path discovery distinguishes explicit and optional requests", {
    testthat::local_mocked_bindings(
        py_active_env = function() NULL,
        .os_py_path = function(...) NULL,
        .sys_detect_py = function() NULL,
        .check_conda = function(error) {
            if (error) stop("conda is missing")
            FALSE
        },
        .full_miniconda_path = function(path) {
            if (file.exists(path)) path else NULL
        },
        .package = "GiottoClass"
    )
    old_options <- options(giotto.use_conda = TRUE, giotto.py_path = NULL)
    on.exit(options(old_options), add = TRUE)
    missing <- tempfile()
    expect_warning(
        expect_null(set_giotto_python_path(missing, initialize = FALSE)),
        "Unable to find a Python environment"
    )
    expect_silent(expect_null(set_giotto_python_path(verbose = FALSE, initialize = FALSE)))
    expect_error(GiottoClass:::.envname_to_pypath("fixture", must_exist = TRUE), "conda is missing")

    existing <- tempfile()
    file.create(existing)
    expect_identical(
        set_giotto_python_path(existing, verbose = FALSE, initialize = FALSE),
        existing
    )
})
