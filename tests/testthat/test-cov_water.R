online <- check_url("https://data.worldpop.org/")

test_that("Check cov_water function works as expected", {
  result <- cov_water(lie_shape, "LIE")
  expect_is(result, "SpatRaster")
})

test_that("Check cov_water function works as expected for multiple countries", {
  skip_if_not(online)
  shape <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- cov_water(shape, country_code)
  expect_is(result, "SpatRaster")
  n_cells <- terra::ncell(result)
  expect_gt(n_cells, 100000)
})

test_that("Check cov_nightlight function returns errors as expected", {
  expect_error(cov_water(lie_shape, "ZZZ"), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_water(lie_shape, c("ZZZ", "LIE")), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_water(123, country_code[1]), "Shape must be an sf object")
  expect_error(cov_water(shape, "LIE"), "The downloaded distance to water data does not overlap with the response data")
})

test_that("{testServer}: cov_water module downloads distance to water data", {
  skip_if_not(online)
  skip_on_cran()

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
