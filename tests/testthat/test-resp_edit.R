test_that("Check resp_edit function works as expected", {
  mad_shape <- resp_shape(shpdf)
  poly <- matrix(c(40, 40, 55, 55, 40, -10, -20, -20, -10, -10), ncol = 2)
  colnames(poly) <- c("longitude", "latitude")
  result <- resp_edit(mad_shape, poly, "outside")
  expect_is(result, "sf")
  expect_lt(nrow(result), 50)
  result <- resp_edit(mad_shape, poly, "inside")
  expect_is(result, "sf")
  expect_gt(nrow(result), 60)
})

test_that("{testServer}: resp_edit module edits the response data", {
  common <- test_common()
  shiny::testServer(module_server("resp_edit"), args = list(common = common), {
    # error when no response data
    session$setInputs(type = "outside", run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    poly <- matrix(c(40, 40, 55, 55, 40, -10, -20, -20, -10, -10), ncol = 2)
    colnames(poly) <- c("longitude", "latitude")
    common$shape <- resp_shape(shpdf)
    common$response_name <- "inc"
    common$poly <- poly

    session$setInputs(run = 2)
    expect_is(common$shape, "sf")
    expect_lt(nrow(common$shape), 50)
    expect_equal(common$meta$resp_edit$type, "outside")
    expect_equal(common$meta$resp_edit$poly, poly)
    expect_equal(session$returned$save(), list(type = "outside"))
  })
})
