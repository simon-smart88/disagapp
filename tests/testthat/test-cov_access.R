access_layer <- "Travel Time to Cities (2015)"

test_that("Check cov_access function works as expected", {
  skip_if_not_installed("malariaAtlas")
  downloads <- local_mock_downloads(lie_shape)
  result <- cov_access(lie_shape, access_layer)
  expect_is(result, "SpatRaster")
  expect_equal(downloads$urls, "Accessibility__201501_Global_Travel_Time_to_Cities")

  result <- cov_access(lie_shape, access_layer, async = TRUE)
  expect_is(result, "PackedSpatRaster")
})

test_that("Check cov_access function returns errors as expected", {
  skip_if_not_installed("malariaAtlas")
  local_mock_downloads(lie_shape)
  expect_error(cov_access(123, access_layer), "Shape must be an sf object")
  expect_error(cov_access(shape, 123), "layer must be a character string")
  expect_error(cov_access(shape, "layer"), "layer is not a valid accessibility layer")
})

test_that("Check cov_access function returns errors when offline", {
  skip_if_not_installed("malariaAtlas")
  local_mock_downloads(lie_shape, internet = FALSE)
  expect_error(cov_access(lie_shape, access_layer), "This function requires an internet connection")

  local_mock_downloads(lie_shape, source_online = FALSE)
  expect_error(cov_access(lie_shape, access_layer), "Sorry the accessibility data source is currently offline")
  expect_equal(cov_access(lie_shape, access_layer, async = TRUE), "Sorry the accessibility data source is currently offline")
})

test_that("Check cov_access function works with live data", {
  skip_if_not_live("https://data.malariaatlas.org/")
  # malariaAtlas turns off s2 for the whole session, which breaks st_area() in
  # other tests when lwgeom is not installed, so restore it afterwards
  s2 <- sf::sf_use_s2()
  withr::defer(suppressMessages(sf::sf_use_s2(s2)))
  result <- cov_access(lie_shape, access_layer)
  expect_is(result, "SpatRaster")
})

test_that("{testServer}: cov_access module downloads accessibility data", {
  skip_if_not_installed("malariaAtlas")
  local_mock_downloads(lie_shape)
  common <- test_common()
  shiny::testServer(module_server("cov_access"), args = list(common = common), {
    # error when no response data
    session$setInputs(layer = access_layer, run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    common$shape <- lie_shape
    common$response_name <- "response"
    session$setInputs(run = 2)
    expect_is(common$covs, "list")
    expect_is(common$covs[[access_layer]], "SpatRaster")
    expect_true(grepl("Accessibility data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_access$layer, access_layer)
  })
})

test_that("{testServer}: cov_access module reports errors from the data source", {
  skip_if_not_installed("malariaAtlas")
  local_mock_downloads(lie_shape, source_online = FALSE)
  common <- test_common(shape = lie_shape, response_name = "response")
  shiny::testServer(module_server("cov_access"), args = list(common = common), {
    session$setInputs(layer = access_layer, run = 1)
    expect_true(grepl("Sorry the accessibility data source is currently offline", common$logger()))
    expect_length(common$covs, 0)
  })
})
