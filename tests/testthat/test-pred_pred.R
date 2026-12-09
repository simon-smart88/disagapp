test_that("Check pred_pred function works as expected", {

  skip_on_ci()

  prediction <- pred_pred(fit = test_fit,
                          aggregation = r,
                          cases = FALSE,
                          predict_iid = FALSE,
                          uncertain = FALSE,
                          async = FALSE)

  expect_is(prediction, "list")
  expect_length(prediction, 4)
  expect_is(prediction$`prediction (rate)`, "SpatRaster")
  expect_null(prediction$iid)
  expect_is(prediction$field, "SpatRaster")
  expect_is(prediction$covariates, "SpatRaster")

  prediction <- pred_pred(fit = test_fit,
                          aggregation = r,
                          cases = TRUE,
                          predict_iid = TRUE,
                          uncertain = TRUE,
                          N = 100,
                          CI = 0.95,
                          async = FALSE)

  expect_is(prediction, "list")
  expect_length(prediction, 7)
  expect_is(prediction$`prediction (rate)`, "SpatRaster")
  expect_is(prediction$`prediction (cases)`, "SpatRaster")
  expect_is(prediction$field, "SpatRaster")
  expect_is(prediction$iid, "SpatRaster")
  expect_is(prediction$uncertainty_lower, "SpatRaster")
  expect_is(prediction$uncertainty_upper, "SpatRaster")
  expect_is(prediction$covariates, "SpatRaster")

  prediction <- pred_pred(fit = test_fit,
                          aggregation = r,
                          cases = TRUE,
                          predict_iid = TRUE,
                          uncertain = TRUE,
                          N = 100,
                          CI = 0.95,
                          async = TRUE)

  expect_is(prediction, "list")
  expect_length(prediction, 7)
  expect_is(prediction$`prediction (rate)`, "PackedSpatRaster")
  expect_is(prediction$`prediction (cases)`, "PackedSpatRaster")
  expect_is(prediction$field, "PackedSpatRaster")
  expect_is(prediction$iid, "PackedSpatRaster")
  expect_is(prediction$uncertainty_lower, "PackedSpatRaster")
  expect_is(prediction$uncertainty_upper, "PackedSpatRaster")
  expect_is(prediction$covariates, "PackedSpatRaster")

})

test_that("{testServer}: pred_pred module produces predictions", {
  skip_on_ci()
  skip_on_cran()

  common <- test_common()
  shiny::testServer(module_server("pred_pred"), args = list(common = common), {
    # error when no model fitted
    session$setInputs(cases = TRUE, uncertain = TRUE, uncertain_n = 100,
                      uncertain_ci = 0.95, run = 1)
    expect_true(grepl("Please fit a model first", common$logger()))
    expect_null(common$pred)

    common$shape <- spdf
    common$prep <- test_data
    common$agg_prep <- r
    common$covs_prep <- cov_stack
    common$fit <- test_fit
    common$meta$fit_fit$iid <- TRUE
    session$setInputs(iid = TRUE, run = 2)

    expect_true(grepl("Model predictions are available", common$logger()))
    expect_is(common$pred$`prediction (rate)`, "SpatRaster")
    expect_is(common$pred$`prediction (cases)`, "SpatRaster")
    expect_is(common$pred$field, "SpatRaster")
    expect_is(common$pred$iid, "SpatRaster")
    expect_is(common$pred$uncertainty_lower, "SpatRaster")
    expect_is(common$pred$uncertainty_upper, "SpatRaster")
    expect_is(common$pred$covariates, "SpatRaster")
    # inputs are unwrapped again after the task is invoked
    expect_is(common$fit$data$covariate_rasters, "SpatRaster")
    expect_is(common$agg_prep, "SpatRaster")
    expect_true(common$meta$pred_pred$iid)
    expect_true(common$meta$pred_pred$uncertain)

    # predictions can be downloaded
    td <- tempfile()
    dir.create(td)
    zip::unzip(output$download, exdir = td)
    expect_length(list.files(td), 7)
  })
})
