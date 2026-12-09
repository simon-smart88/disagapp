cdf_path <- file.path("data", "cdf.csv")
cdf <- read.csv(cdf_path)

cdf_area_column <- "area"
cdf_resp_column <- "response"
shape_area_column <- "Name_2"

test_that("Check resp_combine function works as expected", {
  result <- resp_combine(cdf, cdf_area_column, cdf_resp_column, shape, shape_area_column)
  expect_is(result, "sf")
  expect_equal(nrow(result), 5)
})

test_that("{testServer}: resp_combine module loads response data into common", {
  common <- test_common()
  shiny::testServer(module_server("resp_combine"), args = list(common = common), {
    # errors when files not uploaded
    session$setInputs(run = 1)
    expect_true(grepl("Please upload a shapefile", common$logger()))
    session$setInputs(shape = shpdf_small, run = 2)
    expect_true(grepl("Please upload a spreadsheet", common$logger()))

    session$setInputs(spread = data.frame(datapath = cdf_path, name = basename(cdf_path)),
                      spread_response_column = cdf_resp_column,
                      spread_area_column = cdf_area_column,
                      shape_area_column = "",
                      run = 3)
    expect_true(grepl("Please select the shapefile area column", common$logger()))
    expect_null(common$shape)

    session$setInputs(shape_area_column = shape_area_column, run = 4)
    expect_is(common$shape, "sf")
    expect_equal(nrow(common$shape), 5)
    expect_equal(common$response_name, cdf_resp_column)
    expect_equal(common$meta$resp_combine$shape_area, shape_area_column)
    expect_equal(common$meta$resp_combine$spread_path, basename(cdf_path))
    expect_equal(common$meta$resp_combine$shape_path, "mdg.shp")
  })
})
