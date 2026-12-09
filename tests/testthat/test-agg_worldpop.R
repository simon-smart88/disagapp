online <- check_url("https://data.worldpop.org/")

lie_che_shape <- resp_download(mdf, area_column, resp_column, country_code, admin_level)

test_that("Check agg_worldpop function works as expected for single country", {
  skip_if_not(online)
  result <- agg_worldpop(lie_shape, country_code[1], "Constrained", "100m", 2020)
  expect_is(result, "SpatRaster")

  result <- agg_worldpop(lie_shape, country_code[1], "Constrained", "1km", 2020)
  expect_is(result, "SpatRaster")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "100m", 2000)
  expect_is(result, "SpatRaster")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 2000)
  expect_is(result, "SpatRaster")

  result <- agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 2020)
  expect_is(result, "SpatRaster")
})


test_that("Check agg_worldpop function works as expected for multiple countries", {
  skip_if_not(online)
  result <- agg_worldpop(lie_che_shape, country_code, "Constrained", "1km", 2020)
  expect_is(result, "SpatRaster")
  n_cells <- terra::ncell(result)
  expect_gt(n_cells, 50000)
})


test_that("Check agg_worldpop function returns errors", {
  expect_error(agg_worldpop(lie_shape, country_code[1], "aaaa", "1km", 2012), "Method must be either \"Constrained\" or \"Unconstrained\"")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Constrained", "aaaa", 2020),"Resolution must be either \"100m\" or \"1km\"")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Constrained", "1km", 2012), "Constrained population data is only available for 2020")
  expect_error(agg_worldpop(lie_shape, country_code[1], "Unconstrained", "1km", 1999), "Unconstrained data is only available between 2000 and 2020")
  expect_error(agg_worldpop(lie_shape, "ZZZ", "Unconstrained", "1km", 2000), "ZZZ is not a valid IS03 country code.")
})

test_that("{testServer}: agg_worldpop module downloads an aggregation raster", {
  skip_if_not(online)
  skip_on_cran()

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
