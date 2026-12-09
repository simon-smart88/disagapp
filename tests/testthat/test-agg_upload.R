
test_that("Check agg_upload function works as expected", {
  mdg_shape <- resp_shape(shpdf)
  result <- agg_upload(mdg_shape, aggdf$datapath, "name")
  expect_is(result, "SpatRaster")
  expect_named(result, "name")
})

test_that("Check agg_upload errors when a multi-layered SpatRaster is uploaded", {
  multilayer <- terra::rast(list.files(system.file("extdata", "covariates", package="disagapp"), full.names = TRUE))
  tmp <- tempfile(fileext = ".tif")
  terra::writeRaster(multilayer, tmp)
  mdf <- data.frame(datapath = tmp, name = "multilayer.tif")
  expect_error(agg_upload(shape, mdf$datapath, "name"), "The uploaded file contains multiple layers")
})


test_that("{testServer}: agg_upload module loads an aggregation raster", {
  common <- test_common(shape = resp_shape(shpdf), response_name = "inc")
  shiny::testServer(module_server("agg_upload"), args = list(common = common), {
    # error when no file uploaded
    session$setInputs(name = "Population", log = TRUE, run = 1)
    expect_true(grepl("Please select a raster file", common$logger()))
    expect_null(common$agg)

    session$setInputs(agg = aggdf, run = 2)
    expect_is(common$agg, "SpatRaster")
    expect_named(common$agg, "Population")
    expect_equal(common$meta$agg_upload$path, aggdf$name)
    expect_true(common$meta$agg_upload$log)
    expect_is(output$plot, "list")
    expect_equal(session$returned$save(), list(name = "Population", log = TRUE, example = NULL))
  })
})
