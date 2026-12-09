online <- check_url("https://data.worldpop.org/")

test_that("Check cov_nightlight function works as expected", {
  result <- cov_nightlight(lie_shape, "LIE", 2022)
  expect_is(result, "SpatRaster")
})

test_that("Check cov_nightlight function works as expected for multiple countries", {
  skip_if_not(online)
  shape <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  result <- cov_nightlight(shape, country_code, 2022)
  expect_is(result, "SpatRaster")
  n_cells <- terra::ncell(result)
  expect_gt(n_cells, 100000)
})

test_that("Check cov_nightlight function returns errors as expected", {
  expect_error(cov_nightlight(lie_shape, "ZZZ", 2022), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_nightlight(lie_shape, c("ZZZ", "LIE"), 2022), "ZZZ is not a valid IS03 country code. ")
  expect_error(cov_nightlight(lie_shape, "LIE", "chicken"), "Nighttime data is only available between 2015 and 2023")
  expect_error(cov_nightlight(lie_shape, "LIE", 2000), "Nighttime data is only available between 2015 and 2023")
  expect_error(cov_nightlight(123, country_code[1], 2022), "Shape must be an sf object")
  expect_error(cov_nightlight(shape, "LIE", 2022), "The downloaded nightlight data does not overlap with the response data")
})

test_that("{testServer}: cov_nightlight module downloads nighttime light data", {
  skip_if_not(online)
  skip_on_cran()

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
