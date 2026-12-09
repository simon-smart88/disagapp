
test_that("Check agg_uniform function works as expected", {
  cov <- terra::rast(covdf$datapath[1])
  result <- agg_uniform(cov)
  expect_is(result, "SpatRaster")
})

test_that("{testServer}: agg_uniform module creates an aggregation raster", {
  common <- test_common()
  shiny::testServer(module_server("agg_uniform"), args = list(common = common), {
    # error when no covariates loaded
    session$setInputs(run = 1)
    expect_true(grepl("Please load covariate data first", common$logger()))
    expect_null(common$agg)

    common$covs <- cov_upload(resp_shape(shpdf), covdf)
    session$setInputs(run = 2)
    expect_is(common$agg, "SpatRaster")
    expect_true(common$meta$agg_uniform$used)
  })
})
