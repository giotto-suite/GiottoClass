# GDAL's block cache is bounded on load (giotto.gdal_cache_mb, default 512)

test_that(".bound_gdal_cache lowers, never raises, and respects NULL", {
    old <- terra::gdalCache()
    on.exit(terra::gdalCache(old), add = TRUE)
    terra::gdalCache(2000)
    GiottoClass:::.bound_gdal_cache(300)
    expect_equal(terra::gdalCache(), 300)
    GiottoClass:::.bound_gdal_cache(1000)
    expect_equal(terra::gdalCache(), 300)
    terra::gdalCache(2000)
    GiottoClass:::.bound_gdal_cache(NULL)
    expect_equal(terra::gdalCache(), 2000)
})
