# Helpers for testing functions and modules that download data without
# depending on the data sources being available.
#
# Every call to an external data source goes through one of the functions in
# R/download_functions.R (or check_url()) and local_mock_downloads() replaces
# them for the duration of a test. The mocks return rasters covering the
# extent of `shape`. For example:
#
#   test_that("cov_bioclim works", {
#     downloads <- local_mock_downloads(lie_shape)
#     result <- cov_bioclim(lie_shape, "LIE", "Mean temperature")
#     expect_match(downloads$urls, "LIE_wc2.1_30s_bio.tif")
#   })
#
# This also works in module tests because the asynchronous tasks run in this
# R process when the future plan is sequential. Mocks do not apply in other
# processes, so make sure the plan is sequential.
future::plan(future::sequential)

#' Create a raster covering the extent of a shape. The values are deterministic
#' because random numbers generated inside futures produce warnings
#' @param shape sf. The shape that the raster should cover
#' @param nlyr numeric. The number of layers
#' @param cells numeric. The number of rows and columns
fake_raster <- function(shape, nlyr = 1, cells = 200) {
  if (is.null(shape)) {
    stop("Pass a shape to local_mock_downloads() to mock downloading rasters")
  }
  bb <- sf::st_bbox(shape)
  dx <- (bb[["xmax"]] - bb[["xmin"]]) * 0.1
  dy <- (bb[["ymax"]] - bb[["ymin"]]) * 0.1
  ras <- terra::rast(nrows = cells, ncols = cells, nlyrs = nlyr,
                     xmin = bb[["xmin"]] - dx, xmax = bb[["xmax"]] + dx,
                     ymin = bb[["ymin"]] - dy, ymax = bb[["ymax"]] + dy,
                     crs = "EPSG:4326")
  terra::values(ras) <- seq_len(terra::ncell(ras) * nlyr) %% 100
  ras
}

#' Replace the functions that access external data sources for the rest of
#' the test
#' @param shape sf. The rasters returned cover the extent of this shape. Use a
#' different shape to the one passed to the function to check behaviour when
#' the data does not overlap. Only needed when rasters are requested
#' @param boundaries named list. sf objects returned by `get_boundaries()` for
#' the named country codes. Otherwise boundaries are read from
#' `data/boundaries_{country_code}_{admin_level}.geojson` and if the file does
#' not exist NULL is returned, as when the data is unavailable. These files are
#' simplified versions of the geoBoundaries (https://www.geoboundaries.org)
#' data, which is licensed under CC BY 4.0
#' @param internet logical. The value returned by `internet_available()`
#' @param source_online logical. The value returned by `check_url()`
#' @param env The environment that the mocks are restored on exit of
#' @returns An environment where `urls` records the urls of requested rasters,
#' `api_urls` the urls of API requests and `boundaries` the requested
#' boundaries in the form `country_code/admin_level`
local_mock_downloads <- function(shape = NULL, boundaries = list(), internet = TRUE,
                                 source_online = TRUE, env = parent.frame()) {
  requests <- new.env()
  requests$urls <- character()
  requests$api_urls <- character()
  requests$boundaries <- character()
  mock_shape <- shape

  testthat::local_mocked_bindings(
    internet_available = function() internet,
    check_url = function(url) source_online,
    read_remote_raster = function(url, lyrs = NULL, ...) {
      requests$urls <- c(requests$urls, as.character(url))
      fake_raster(mock_shape, nlyr = if (is.null(lyrs)) 1 else length(lyrs))
    },
    get_access_raster = function(dataset_id, shape) {
      requests$urls <- c(requests$urls, dataset_id)
      fake_raster(mock_shape)
    },
    get_worldpop_api = function(url) {
      requests$api_urls <- c(requests$api_urls, as.character(url))
      lapply(2000:2020, function(year) {
        list(popyear = as.character(year),
             files = glue::glue("https://data.worldpop.org/fake/population_{year}.tif"))
      })
    },
    get_boundaries = function(country_code, admin_level) {
      requests$boundaries <- c(requests$boundaries, paste0(country_code, "/", admin_level))
      if (country_code %in% names(boundaries)) {
        return(boundaries[[country_code]])
      }
      path <- testthat::test_path("data", glue::glue("boundaries_{country_code}_{admin_level}.geojson"))
      if (!file.exists(path)) {
        return(NULL)
      }
      sf::st_read(path, quiet = TRUE)
    },
    .package = "disagapp",
    .env = env
  )
  invisible(requests)
}

#' Skip tests that use the real data sources unless DISAGAPP_LIVE_TESTS is
#' "true" and the data source is online
#' @param url character. The url of the data source
skip_if_not_live <- function(url) {
  testthat::skip_if_not(identical(Sys.getenv("DISAGAPP_LIVE_TESTS"), "true"),
                        "Set DISAGAPP_LIVE_TESTS=true to run tests using live data sources")
  testthat::skip_on_cran()
  testthat::skip_if_not(check_url(url), glue::glue("{url} is offline"))
}
