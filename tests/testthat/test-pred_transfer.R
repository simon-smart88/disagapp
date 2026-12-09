# The model in helper_data.R is transferred to a "new country" which the mocked
# get_boundaries() returns as the same synthetic polygons used to fit it
transfer_shape <- sf::st_set_crs(spdf, 4326)

# covariates are uploaded as they were when fitting the model
transfer_cov_dir <- tempfile()
dir.create(transfer_cov_dir)
for (layer in names(cov_stack)) {
  terra::writeRaster(cov_stack[[layer]], file.path(transfer_cov_dir, paste0(layer, ".tif")))
}
transfer_covdf <- data.frame(datapath = list.files(transfer_cov_dir, full.names = TRUE),
                             name = list.files(transfer_cov_dir))

transfer_meta <- list(cov_upload = list(used = TRUE),
                      agg_uniform = list(used = TRUE),
                      prep_summary = list(resample_target = "layer1"),
                      prep_final = list(resolution = "High resolution"))

test_that("Check pred_transfer function works as expected", {
  skip_on_ci()
  downloads <- local_mock_downloads(boundaries = list(MDG = transfer_shape))
  result <- pred_transfer("MDG", test_fit, transfer_meta, covdf = transfer_covdf)
  expect_equal(downloads$boundaries, "MDG/ADM1")
  expect_is(result$prediction, "SpatRaster")
  expect_is(result$cases, "SpatRaster")
  expect_is(result$agg, "SpatRaster")
  expect_is(result$covariates, "SpatRaster")
  expect_named(result$covariates, c("layer1", "layer2"))

  async_fit <- test_fit
  async_fit$data$covariate_rasters <- terra::wrap(async_fit$data$covariate_rasters)
  result <- pred_transfer("MDG", async_fit, transfer_meta, covdf = transfer_covdf, async = TRUE)
  expect_is(result$prediction, "PackedSpatRaster")
  expect_is(result$cases, "PackedSpatRaster")
})

test_that("Check pred_transfer function returns errors when the boundaries cannot be downloaded", {
  local_mock_downloads()
  expect_error(pred_transfer("ZZZ", test_fit, transfer_meta, covdf = transfer_covdf),
               "The boundaries of the selected country could not be downloaded")
})

test_that("{testServer}: pred_transfer module transfers the model", {
  skip_on_ci()
  local_mock_downloads(boundaries = list(MDG = transfer_shape))
  common <- test_common()
  shiny::testServer(module_server("pred_transfer"), args = list(common = common), {
    # error when no model fitted
    session$setInputs(country = "Madagascar", run = 1)
    expect_true(grepl("Please fit a model first", common$logger()))

    common$fit <- test_fit
    common$meta <- transfer_meta

    # error when covariates were uploaded but not for the new area
    session$setInputs(run = 2)
    expect_true(grepl("Please upload covariates", common$logger()))

    session$setInputs(cov = transfer_covdf, run = 3)
    expect_true(grepl("The model has been transferred to the new area", common$logger()))
    expect_is(common$transfer$prediction, "SpatRaster")
    expect_is(common$transfer$cases, "SpatRaster")
    expect_is(common$transfer$covariates, "SpatRaster")
    expect_is(common$fit$data$covariate_rasters, "SpatRaster")
    expect_equal(common$meta$pred_transfer$country, "MDG")
    expect_equal(common$meta$pred_transfer$cov, transfer_covdf$name)
    expect_true(common$meta$pred_transfer$hires)
    expect_equal(session$returned$save(), list(country = "Madagascar"))
  })
})

test_that("{testServer}: pred_transfer module reports errors from the data source", {
  local_mock_downloads()
  common <- test_common(fit = test_fit, meta = transfer_meta)
  shiny::testServer(module_server("pred_transfer"), args = list(common = common), {
    session$setInputs(country = "Madagascar", cov = transfer_covdf, run = 1)
    expect_true(grepl("The boundaries of the selected country could not be downloaded", common$logger()))
    expect_null(common$transfer)
  })
})
