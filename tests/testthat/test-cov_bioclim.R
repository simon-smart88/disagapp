bioclim_variables <- c("Mean temperature", "Mean diurnal range")

test_that("Check cov_bioclim function works as expected for single country", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_bioclim(lie_shape, country_code[1], bioclim_variables)
  expect_is(result, "list")
  expect_equal(length(result), 2)
  expect_named(result, bioclim_variables)
  expect_is(result[[1]], "SpatRaster")
  expect_named(result[[1]], bioclim_variables[1])
  expect_equal(downloads$urls, "/vsicurl/https://geodata.ucdavis.edu/climate/worldclim/2_1/tiles/iso/LIE_wc2.1_30s_bio.tif")

  result <- cov_bioclim(lie_shape, country_code[1], bioclim_variables, async = TRUE)
  expect_is(result[[1]], "PackedSpatRaster")
})

test_that("Check cov_bioclim function works as expected for multiple countries", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_bioclim(lie_shape, country_code, bioclim_variables)
  expect_is(result, "list")
  expect_equal(length(result), 2)
  expect_length(downloads$urls, 2)
  expect_match(downloads$urls[1], "LIE_wc2.1_30s_bio.tif")
  expect_match(downloads$urls[2], "CHE_wc2.1_30s_bio.tif")
})

test_that("Check cov_bioclim function returns errors as expected", {
  local_mock_downloads(lie_shape)
  expect_error(cov_bioclim(shape, "ZZZ", bioclim_variables), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_bioclim(shape, c("ZZZ", "LIE"), bioclim_variables), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_bioclim(shape, "LIE", "chicken"), "chicken is not a valid bioclim variable")
  expect_error(cov_bioclim(123, country_code[1], bioclim_variables), "Shape must be an sf object")
  expect_error(cov_bioclim(shape, "LIE", bioclim_variables), "The downloaded bioclim data does not overlap with the response data")

  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(cov_bioclim(lie_shape, "LIE", bioclim_variables), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(cov_bioclim(lie_shape, "LIE", bioclim_variables), "Sorry the bioclim data source is currently offline")
})

test_that("Check cov_bioclim function works with live data", {
  skip_if_not_live("https://geodata.ucdavis.edu/climate/worldclim")
  lie <- resp_download(df, area_column, resp_column, country_code[1], admin_level)
  result <- cov_bioclim(lie, country_code[1], bioclim_variables)
  expect_is(result[[1]], "SpatRaster")
  n_cells <- terra::ncell(result[[1]])
  expect_gt(n_cells, 400)
  expect_lt(n_cells, 500)

  lie_che <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- cov_bioclim(lie_che, country_code, bioclim_variables)
  expect_gt(terra::ncell(result[[1]]), 100000)
})

test_that("{testServer}: cov_bioclim module downloads bioclim data", {
  local_mock_downloads(lie_shape)
  common <- test_common()
  shiny::testServer(module_server("cov_bioclim"), args = list(common = common), {
    # error when no response data
    session$setInputs(country = "Liechtenstein", run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    # error when no variables selected
    common$shape <- lie_shape
    common$response_name <- "response"
    session$setInputs(run = 2)
    expect_true(grepl("Please select the variables to download", common$logger()))

    session$setInputs(variables = bioclim_variables, run = 3)
    expect_is(common$covs, "list")
    expect_equal(length(common$covs), 2)
    expect_is(common$covs[[1]], "SpatRaster")
    expect_is(common$covs[[2]], "SpatRaster")
    expect_true(grepl("Bioclim data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_bioclim$country, "LIE")
    expect_equal(common$meta$cov_bioclim$plot_height, 800)
  })
})

test_that("{testServer}: cov_bioclim module reports errors from the data source", {
  # data does not overlap with the response data
  local_mock_downloads(shape)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_bioclim"), args = list(common = common), {
    session$setInputs(country = "Liechtenstein", variables = bioclim_variables, run = 1)
    expect_true(grepl("The downloaded bioclim data does not overlap", common$logger()))
    expect_length(common$covs, 0)
  })
})
