# Run on library loading


.onAttach <- function(libname, pkgname) {
    check_ver <- getOption("giotto.check_version", TRUE)
    if (isTRUE(check_ver)) {
        GiottoUtils::check_github_suite_ver("GiottoClass")
        options("giotto.check_version" = FALSE)
    }

    init_option("giotto.py_path", NULL)
    init_option("giotto.init", TRUE)
    init_option("giotto.check_valid", TRUE)
    init_option("giotto.plotengine3d", "plotly")
    init_option("giotto.update_param", TRUE)
    init_option("giotto.no_python_warn", FALSE)
    init_option("giotto.init_check_severity", "stop")
    init_option("giotto.overlap_point_method", "vector")
}

.onLoad <- function(libname, pkgname) {
    .bound_gdal_cache(getOption("giotto.gdal_cache_mb", 512))

    all_matrix <- c("matrix", "Matrix")
    update_matrix_sig <- FALSE

    # extensible classunions --------------------------------------------#
    # Only the package that defines a union may add another package's
    # classes to it, so this hook has to live with `allMatrix`.
    if (requireNamespace("DelayedArray", quietly = TRUE)) {
        getClass("DelayedArray")
        all_matrix <- c(all_matrix, "DelayedArray")
        update_matrix_sig <- TRUE
        # A DelayedArray subclass only dispatches on `allMatrix` if its
        # package was loaded when the union was last set, even though
        # `is()` says TRUE either way. `scale_flex()` produces
        # `ScaledMatrix` (what `expression_values = "scaled"` holds), so
        # load it here; otherwise scaled expression reaches no method.
        requireNamespace("ScaledMatrix", quietly = TRUE)
    }
    if (requireNamespace("BPCells", quietly = TRUE)) {
        getClass("IterableMatrix")
        all_matrix <- c(all_matrix, "IterableMatrix")
        update_matrix_sig <- TRUE
    }
    # signature update
    # Adding another package's class to the union warns once per class ("no
    # metadata object found to revise superClass information ... Making a
    # copy in package 'GiottoClass'"): its namespace is locked, so the
    # membership is recorded on a copy here. That is the mechanism, not a
    # fault, so only that warning is muffled.
    if (isTRUE(update_matrix_sig)) {
        withCallingHandlers(
            setClassUnion("allMatrix", members = all_matrix),
            warning = function(w) {
                if (grepl("no metadata object found to revise superClass",
                    conditionMessage(w), fixed = TRUE)) {
                    invokeRestart("muffleWarning")
                }
            }
        )
    }
}

# GDAL's block cache defaults to 5% of RAM per process and fills with every
# tile terra decodes: one value sample of a 2 GB, 33-channel COMET core
# peaked at 4.6 GB, 0.7 GB with the cache at 512 MB (same time). Bound it,
# unless the user set GDAL_CACHEMAX or options(giotto.gdal_cache_mb = NULL).
.bound_gdal_cache <- function(mb) {
    if (is.null(mb) || nzchar(Sys.getenv("GDAL_CACHEMAX"))) {
        return(invisible())
    }
    set <- try(terra::getGDALconfig("GDAL_CACHEMAX")[[1L]], silent = TRUE)
    if (!inherits(set, "try-error") && nzchar(set)) return(invisible())
    cur <- try(terra::gdalCache(), silent = TRUE)
    if (inherits(cur, "try-error") || !is.finite(cur) || cur <= mb) {
        return(invisible())
    }
    terra::gdalCache(mb)
    invisible()
}
