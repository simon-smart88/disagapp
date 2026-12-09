mad_shape <- resp_shape(shpdf)
mad_shape_size <- as.numeric(object.size(mad_shape))

test_that("Check resp_simplify function works as expected", {
  result <- resp_simplify(mad_shape, 1000)
  expect_is(result, "sf")
  expect_equal(nrow(result), 109)
  simple_size <- as.numeric(object.size(result))
  expect_lt(simple_size, mad_shape_size)
})

test_that("{testServer}: resp_simplify module simplifies the response data", {
  common <- test_common()
  shiny::testServer(module_server("resp_simplify"), args = list(common = common), {
    # error when no response data
    session$setInputs(distance = 1000, run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    common$shape <- mad_shape
    common$response_name <- "inc"
    session$setInputs(run = 2)
    expect_is(common$shape, "sf")
    expect_equal(nrow(common$shape), 109)
    simple_size <- as.numeric(object.size(common$shape))
    expect_lt(simple_size, mad_shape_size)
    expect_equal(common$meta$resp_simplify$distance, 1000)
    expect_is(output$current_size, "character")
    expect_equal(session$returned$save(), list(distance = 1000))
  })
})
