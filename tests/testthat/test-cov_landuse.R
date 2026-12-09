test_that("Check cov_landuse function works as expected", {
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_landuse(lie_shape, 2019, c("Crops", "Tree"))
  expect_is(result, "list")
  expect_named(result, c("Crops land use", "Tree land use"))
  expect_is(result[[1]], "SpatRaster")
  expect_named(result[[1]], "Crops land use")
  expect_equal(downloads$urls, c(
    "/vsicurl/https://zenodo.org/records/3939050/files/PROBAV_LC100_global_v3.0.1_2019-nrt_Crops-CoverFraction-layer_EPSG-4326.tif",
    "/vsicurl/https://zenodo.org/records/3939050/files/PROBAV_LC100_global_v3.0.1_2019-nrt_Tree-CoverFraction-layer_EPSG-4326.tif"
  ))

  result <- cov_landuse(lie_shape, 2019, "Crops", async = TRUE)
  expect_is(result[[1]], "PackedSpatRaster")
})

test_that("Check cov_landuse function returns errors", {
  local_mock_downloads(lie_shape)
  expect_error(cov_landuse(123, 2019, c("Crops")), "shape must be an sf object")
  expect_error(cov_landuse(shape, 2019, c("banana")), "banana is not a valid land use type. ")
  expect_error(cov_landuse(shape, 2020, c("Crops")), "Land use data is only available between 2015 and 2019")

  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(cov_landuse(lie_shape, 2019, c("Crops")), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(cov_landuse(lie_shape, 2019, c("Crops")), "Sorry the land use data source is currently offline")
})

test_that("Check cov_landuse function works with live data", {
  skip_if_not_live("https://zenodo.org/records/3939038")
  result <- cov_landuse(shape, 2019, c("Crops"))
  expect_is(result, "list")
  expect_is(result[[1]], "SpatRaster")
})

test_that("{testServer}: cov_landuse module downloads land use data", {
  local_mock_downloads(lie_shape)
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

test_that("{testServer}: cov_landuse module reports errors from the data source", {
  local_mock_downloads(lie_shape, source_online = FALSE)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_landuse"), args = list(common = common), {
    session$setInputs(year = 2019, uses = c("Crops"), run = 1)
    expect_true(grepl("Sorry the land use data source is currently offline", common$logger()))
    expect_length(common$covs, 0)
  })
})
