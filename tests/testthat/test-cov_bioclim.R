
online <- check_url("https://geodata.ucdavis.edu/climate/worldclim")

test_that("Check cov_bioclim function works as expected for single country", {
  skip_if_not(online)
  shape <- resp_download(df, area_column, resp_column, country_code[1], admin_level)

  result <- cov_bioclim(shape, country_code[1], c("Mean temperature", "Mean diurnal range"))
  expect_is(result, "list")
  expect_is(result[[1]], "SpatRaster")
  expect_equal(length(result), 2)
  n_cells <- terra::ncell(result[[1]])
  expect_gt(n_cells, 400)
  expect_lt(n_cells, 500)
})

test_that("Check cov_bioclim function works as expected for multiple countries", {
  skip_if_not(online)
  shape <- resp_download(mdf, area_column, resp_column, country_code, admin_level)

  result <- cov_bioclim(shape, country_code, c("Mean temperature", "Mean diurnal range"))
  expect_is(result, "list")
  expect_is(result[[1]], "SpatRaster")
  expect_equal(length(result), 2)
  n_cells <- terra::ncell(result[[1]])
  expect_gt(n_cells, 100000)
})

test_that("Check cov_bioclim function returns errors as expected", {
  expect_error(cov_bioclim(shape, "ZZZ", c("Mean temperature", "Mean diurnal range")), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_bioclim(shape, c("ZZZ", "LIE"), c("Mean temperature", "Mean diurnal range")), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_bioclim(shape, "LIE", "chicken"), "chicken is not a valid bioclim variable")
  expect_error(cov_bioclim(123, country_code[1], c("Mean temperature", "Mean diurnal range")), "Shape must be an sf object")
})

test_that("{testServer}: cov_bioclim module downloads bioclim data", {
  skip_if_not(online)
  skip_on_cran()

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

    session$setInputs(variables = c("Mean temperature", "Mean diurnal range"), run = 3)
    expect_is(common$covs, "list")
    expect_equal(length(common$covs), 2)
    expect_is(common$covs[[1]], "SpatRaster")
    expect_is(common$covs[[2]], "SpatRaster")
    expect_true(grepl("Bioclim data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_bioclim$country, "LIE")
    expect_equal(common$meta$cov_bioclim$plot_height, 800)
  })
})
