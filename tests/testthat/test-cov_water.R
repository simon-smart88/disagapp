test_that("Check cov_water function works as expected", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_water(lie_shape, "LIE")
  expect_is(result, "SpatRaster")
  expect_named(result, "Distance to inland water")
  expect_equal(downloads$urls, "https://data.worldpop.org/GIS/Covariates/Global_2015_2030/LIE/Inland_water/esa_worldcover/v1/Dist/lie_dist_inland_water_100m_esa_2021_v1.tif")

  result <- cov_water(lie_shape, "LIE", async = TRUE)
  expect_is(result, "PackedSpatRaster")
})

test_that("Check cov_water function works as expected for multiple countries", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_water(lie_shape, country_code)
  expect_is(result, "SpatRaster")
  expect_length(downloads$urls, 2)
  expect_match(downloads$urls[1], "/LIE/")
  expect_match(downloads$urls[2], "/CHE/")
})

test_that("Check cov_water function returns errors as expected", {
  local_mock_downloads(lie_shape)
  expect_error(cov_water(lie_shape, "ZZZ"), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_water(lie_shape, c("ZZZ", "LIE")), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_water(123, country_code[1]), "Shape must be an sf object")
  expect_error(cov_water(shape, "LIE"), "The downloaded distance to water data does not overlap with the response data")

  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(cov_water(lie_shape, "LIE"), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(cov_water(lie_shape, "LIE"), "Sorry the distance to water data source is currently offline")
})

test_that("Check cov_water function works with live data", {
  skip_if_not_live("https://data.worldpop.org/")
  result <- cov_water(lie_shape, "LIE")
  expect_is(result, "SpatRaster")

  lie_che <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- cov_water(lie_che, country_code)
  expect_gt(terra::ncell(result), 100000)
})

test_that("{testServer}: cov_water module downloads distance to water data", {
  local_mock_downloads(lie_shape)
  common <- test_common()
  shiny::testServer(module_server("cov_water"), args = list(common = common), {
    # error when no response data
    session$setInputs(country = "Liechtenstein", run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    common$shape <- lie_shape
    common$response_name <- "response"
    session$setInputs(run = 2)
    expect_is(common$covs, "list")
    expect_equal(length(common$covs), 1)
    expect_is(common$covs[["Distance to inland water"]], "SpatRaster")
    expect_true(grepl("Distance to water data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_water$country, "LIE")
  })
})

test_that("{testServer}: cov_water module reports errors from the data source", {
  # data does not overlap with the response data
  local_mock_downloads(shape)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_water"), args = list(common = common), {
    session$setInputs(country = "Liechtenstein", run = 1)
    expect_true(grepl("The downloaded distance to water data does not overlap", common$logger()))
    expect_length(common$covs, 0)
  })
})
