test_that("Check fit_fit function works as expected", {

  skip_on_ci()

  result <- fit_fit(data = test_data,
                    priors = NULL,
                    family = "poisson",
                    link = "log",
                    iterations = 100,
                    field = TRUE,
                    iid = TRUE,
                    async = FALSE)

  expect_is(result, "disag_model")
  expect_is(result$data$covariate_rasters, "SpatRaster")

  test_data$covariate_rasters <- terra::wrap(test_data$covariate_rasters)

  result <- fit_fit(data = test_data,
                    priors = NULL,
                    family = "poisson",
                    link = "log",
                    iterations = 100,
                    field = TRUE,
                    iid = TRUE,
                    async = TRUE)

  expect_is(result, "disag_model")
  expect_is(result$data$covariate_rasters, "PackedSpatRaster")

})

test_that("{testServer}: fit_fit module fits a model", {
  skip_on_ci()
  skip_on_cran()

  common <- test_common()
  shiny::testServer(module_server("fit_fit"), args = list(common = common), {
    # error when data not prepared
    session$setInputs(family = "poisson", link = "log", iterations = 100,
                      field = TRUE, iid = TRUE, priors = FALSE, run = 1)
    expect_true(grepl("Please prepare the data first", common$logger()))
    expect_null(common$fit)

    common$shape <- spdf
    common$prep <- test_data
    common$agg_prep <- abs(r)
    common$covs_prep <- cov_stack
    common$meta$prep_final$used <- TRUE
    session$setInputs(run = 2)
    expect_is(common$fit, "disag_model")
    expect_is(common$fit$data$covariate_rasters, "SpatRaster")
    expect_is(common$prep$covariate_rasters, "SpatRaster")
    expect_true(grepl("Model fitting has completed", common$logger()))
    expect_equal(common$meta$fit_fit$family, "poisson")
    expect_equal(common$meta$fit_fit$iterations, 100)
    expect_true(common$meta$fit_fit$iid)
    expect_is(output$model_plot, "json")
  })
})
