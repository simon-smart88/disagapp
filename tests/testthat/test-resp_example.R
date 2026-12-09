
test_that("Check resp_example function works as expected", {
  result <- resp_example("mad")
  expect_is(result, "sf")
  expect_equal(nrow(result), 109)
})

test_that("{testServer}: resp_example module loads response data into common", {
  common <- test_common()
  shiny::testServer(module_server("resp_example"), args = list(common = common), {
    session$setInputs(dataset = "mad", run = 1)
    expect_is(common$shape, "sf")
    expect_equal(nrow(common$shape), 109)
    expect_equal(common$response_name, "inc")
    expect_equal(common$meta$resp_example$dataset, "mad")
    expect_equal(session$returned$save(), list(dataset = "mad"))
  })
})
