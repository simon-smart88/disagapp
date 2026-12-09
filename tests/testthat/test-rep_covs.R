test_that("{testServer}: rep_covs module downloads covariates", {
  common <- test_common()
  shiny::testServer(module_server("rep_covs"), args = list(common = common), {
    # error when no covariates loaded
    session$setInputs(dummy = 1)
    expect_true(grepl("Please load some covariates first", common$logger()))

    common$shape <- resp_shape(shpdf)
    common$covs <- cov_upload(common$shape, covdf)
    gargoyle::trigger("cov_upload")
    session$flushReact()

    td <- tempfile()
    dir.create(td)
    zip::unzip(output$download, exdir = td)
    expect_length(list.files(td), 4)
    expect_true(common$meta$rep_covs$pre_prep)
  })
})
