test_that("Check cov_nightlight function works as expected", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_nightlight(lie_shape, "LIE", 2022)
  expect_is(result, "SpatRaster")
  expect_named(result, "Nighttime light")
  expect_equal(downloads$urls, "https://data.worldpop.org/GIS/Covariates/Global_2015_2030/LIE/VIIRS/v1/fvf/lie_viirs_fvf_2022_100m_v1.tif")

  result <- cov_nightlight(lie_shape, "LIE", 2022, async = TRUE)
  expect_is(result, "PackedSpatRaster")
})

test_that("Check cov_nightlight function works as expected for multiple countries", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_nightlight(lie_shape, country_code, 2022)
  expect_is(result, "SpatRaster")
  expect_length(downloads$urls, 2)
  expect_match(downloads$urls[1], "/LIE/")
  expect_match(downloads$urls[2], "/CHE/")
})

test_that("Check cov_nightlight function returns errors as expected", {
  local_mock_downloads(lie_shape)
  expect_error(cov_nightlight(lie_shape, "ZZZ", 2022), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_nightlight(lie_shape, c("ZZZ", "LIE"), 2022), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_nightlight(lie_shape, "LIE", "chicken"), "Nighttime data is only available between 2015 and 2023")
  expect_error(cov_nightlight(lie_shape, "LIE", 2000), "Nighttime data is only available between 2015 and 2023")
  expect_error(cov_nightlight(123, country_code[1], 2022), "Shape must be an sf object")
  expect_error(cov_nightlight(shape, "LIE", 2022), "The downloaded nightlight data does not overlap with the response data")

  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(cov_nightlight(lie_shape, "LIE", 2022), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(cov_nightlight(lie_shape, "LIE", 2022), "Sorry the nighttime light data source is currently offline")
})

test_that("Check cov_nightlight function works with live data", {
  skip_if_not_live("https://data.worldpop.org/")
  result <- cov_nightlight(lie_shape, "LIE", 2022)
  expect_is(result, "SpatRaster")

  lie_che <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- cov_nightlight(lie_che, country_code, 2022)
  expect_gt(terra::ncell(result), 100000)
})

test_that("{testServer}: cov_nightlight module downloads nighttime light data", {
  local_mock_downloads(lie_shape)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_nightlight"), args = list(common = common), {
    # error when no country selected
    session$setInputs(year = "2022", log = TRUE, run = 1)
    expect_true(grepl("Please select a country", common$logger()))

    session$setInputs(country = "Liechtenstein", run = 2)
    expect_is(common$covs, "list")
    expect_is(common$covs[["Nighttime light"]], "SpatRaster")
    expect_true(grepl("Nighttime light data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_nightlight$country, "LIE")
    expect_equal(common$meta$cov_nightlight$year, 2022)
  })
})

test_that("{testServer}: cov_nightlight module reports errors from the data source", {
  local_mock_downloads(lie_shape, internet = FALSE)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_nightlight"), args = list(common = common), {
    session$setInputs(year = "2022", log = TRUE, country = "Liechtenstein", run = 1)
    expect_true(grepl("This module requires an internet connection", common$logger()))
    expect_length(common$covs, 0)
  })
})
