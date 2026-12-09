online <- check_url("https://zenodo.org/records/3939038")

test_that("Check cov_landuse function works as expected", {
  skip_if_not(online)
  result <- cov_landuse(shape, 2019, c("Crops"))
  expect_is(result, "list")
  expect_is(result[[1]], "SpatRaster")
})

test_that("Check cov_landuse function returns errors", {
  expect_error(cov_landuse(123, 2019, c("Crops")), "shape must be an sf object")
  expect_error(cov_landuse(shape, 2019, c("banana")), "banana is not a valid land use type. ")
  expect_error(cov_landuse(shape, 2020, c("Crops")), "Land use data is only available between 2015 and 2019")
})

test_that("{testServer}: cov_landuse module downloads land use data", {
  skip_if_not(online)
  skip_on_cran()

  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_landuse"), args = list(common = common), {
    # error when no land uses selected
    session$setInputs(year = 2019, run = 1)
    expect_true(grepl("Please select the land use categories to download", common$logger()))

    session$setInputs(uses = c("Crops"), run = 2)
    expect_is(common$covs, "list")
    expect_equal(length(common$covs), 1)
    expect_is(common$covs[[1]], "SpatRaster")
    expect_true(grepl("Land use data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_landuse$uses, "Crops")
  })
})
