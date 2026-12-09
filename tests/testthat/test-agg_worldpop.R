test_that("Check agg_worldpop function works as expected for single country", {
  downloads <- local_mock_downloads(lie_shape)
  result <- agg_worldpop(lie_shape, country_code[1], "Constrained", "100m", 2020)
  expect_is(result, "SpatRaster")
  expect_named(result, "Population")
  expect_equal(downloads$api_urls, "https://hub.worldpop.org/rest/data/pop/cic2020_100m?iso3=LIE")
  expect_equal(downloads$urls, "https://data.worldpop.org/fake/population_2020.tif")

  result <- agg_worldpop(lie_shape, country_code[1], "Constrained", "1km", 2020)
  expect_is(result, "SpatRaster")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "100m", 2000)
  expect_is(result, "SpatRaster")
  expect_match(downloads$api_urls[3], "wpgp\\?iso3=LIE")
  expect_match(downloads$urls[3], "population_2000.tif")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 2020)
  expect_is(result, "SpatRaster")
  expect_match(downloads$api_urls[4], "wpic1km\\?iso3=LIE")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 2020, async = TRUE)
  expect_is(result, "PackedSpatRaster")
})

test_that("Check agg_worldpop function works as expected for multiple countries", {
  downloads <- local_mock_downloads(lie_shape)
  result <- agg_worldpop(lie_shape, country_code, "Constrained", "1km", 2020)
  expect_is(result, "SpatRaster")
  expect_equal(downloads$api_urls, c("https://hub.worldpop.org/rest/data/pop/cic2020_100m?iso3=LIE",
                                     "https://hub.worldpop.org/rest/data/pop/cic2020_100m?iso3=CHE"))
})

test_that("Check agg_worldpop function returns errors", {
  local_mock_downloads(lie_shape)
  expect_error(agg_worldpop(lie_shape, country_code[1], "aaaa", "1km", 2012), "Method must be either \"Constrained\" or \"Unconstrained\"")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Constrained", "aaaa", 2020),"Resolution must be either \"100m\" or \"1km\"")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Constrained", "1km", 2012), "Constrained population data is only available for 2020")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 1999), "Unconstrained data is only available between 2000 and 2020")
  expect_error(agg_worldpop(lie_shape, "ZZZ", "Unconstrained", "1km", 2000), "ZZZ is not a valid IS03 country code.")
  expect_error(agg_worldpop(shape, "LIE", "Unconstrained", "1km", 2020), "The downloaded Worldpop data does not overlap with the response data")

  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(agg_worldpop(lie_shape, "LIE", "Unconstrained", "1km", 2020), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(agg_worldpop(lie_shape, "LIE", "Unconstrained", "1km", 2020), "Sorry the Worldpop data source is currently offline")
})

test_that("Check agg_worldpop function works with live data", {
  skip_if_not_live("https://hub.worldpop.org/rest/data/pop/")
  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 2020)
  expect_is(result, "SpatRaster")

  lie_che <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- agg_worldpop(lie_che, country_code, "Constrained", "1km", 2020)
  expect_gt(terra::ncell(result), 50000)
})

test_that("{testServer}: agg_worldpop module downloads an aggregation raster", {
  local_mock_downloads(lie_shape)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("agg_worldpop"), args = list(common = common), {
    # error when no country selected
    session$setInputs(method = "Unconstrained", year = 2020, resolution = "1km", log = TRUE, run = 1)
    expect_true(grepl("Please select a country", common$logger()))

    session$setInputs(country = "Liechtenstein", run = 2)
    expect_is(common$agg, "SpatRaster")
    expect_named(common$agg, "Population")
    expect_true(grepl("Worldpop data has been downloaded", common$logger()))
    expect_equal(common$selected_country, "Liechtenstein")
    expect_equal(common$meta$agg_worldpop$country, "LIE")
    expect_equal(common$meta$agg_worldpop$method, "Unconstrained")
    expect_equal(common$meta$agg_worldpop$year, 2020)
  })
})

test_that("{testServer}: agg_worldpop module reports errors from the data source", {
  local_mock_downloads(lie_shape, source_online = FALSE)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("agg_worldpop"), args = list(common = common), {
    session$setInputs(method = "Unconstrained", year = 2020, resolution = "1km",
                      log = TRUE, country = "Liechtenstein", run = 1)
    expect_true(grepl("Sorry the Worldpop data source is currently offline", common$logger()))
    expect_null(common$agg)
  })
})
