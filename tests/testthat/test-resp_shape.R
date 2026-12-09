
test_that("Check resp_shape function works as expected", {
  result <- resp_shape(shpdf)
  expect_is(result, "sf")
  expect_equal(nrow(result), 109)
})

test_that("{testServer}: resp_shape module loads response data into common", {
  common <- test_common()
  shiny::testServer(module_server("resp_shape"), args = list(common = common), {
    # error when no file uploaded
    session$setInputs(run = 1)
    expect_true(grepl("Please upload a shapefile", common$logger()))
    expect_null(common$shape)

    # error when no response variable selected
    session$setInputs(shape = shpdf, resp_var = "", run = 2)
    expect_true(grepl("Please select a response variable", common$logger()))
    expect_null(common$shape)

    session$setInputs(resp_var = "inc", run = 3)
    expect_is(common$shape, "sf")
    expect_equal(nrow(common$shape), 109)
    expect_equal(common$response_name, "inc")
    expect_true(common$meta$resp_shape$used)
    expect_equal(common$meta$resp_shape$response, "inc")
    expect_equal(common$meta$resp_shape$path, shpdf$name)
    expect_equal(gargoyle::watch("resp_shape"), 1)
    expect_equal(session$returned$save(), list(resp_var = "inc"))

    # error when data exists and reset switch not toggled
    session$setInputs(reset = FALSE, run = 4)
    expect_true(grepl("Uploading new response data will delete all the existing data", common$logger()))
  })
})
