test_that("Check resp_download function works as expected for single country", {
  downloads <- local_mock_downloads()
  result <- resp_download(df, area_column, resp_column, country_code[1], admin_level)
  expect_is(result, "sf")
  expect_equal(nrow(result), 11)
  expect_equal(downloads$boundaries, "LIE/ADM1")
})

test_that("Check resp_download function works as expected for multiple countries", {
  downloads <- local_mock_downloads()
  result <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  expect_is(result, "sf")
  expect_equal(nrow(result), 37)
  expect_equal(downloads$boundaries, c("LIE/ADM1", "CHE/ADM1"))
})

test_that("Check resp_download returns errors when the boundaries cannot be downloaded", {
  # no fixture for ADM2 so the mock returns NULL, as when the level is unavailable
  local_mock_downloads()
  expect_error(resp_download(df, area_column, resp_column, "LIE", "ADM2"),
               "The requested boundaries could not be downloaded, the requested admin level may be unavailable")

  local_mock_downloads(source_online = FALSE)
  expect_error(resp_download(df, area_column, resp_column, "LIE", "ADM1"),
               "Sorry the boundary data source is currently offline")
})

test_that("Check resp_download function works with live data", {
  skip_if_not_live("https://www.geoboundaries.org/api")
  result <- resp_download(mdf, area_column, resp_column, country_code, admin_level)
  expect_is(result, "sf")
  expect_equal(nrow(result), 37)
})

test_that("Check resp_download returns errors with faulty inputs", {
  local_mock_downloads()
  expect_error(resp_download(df, 1, resp_column, "LIE", "ADM1"), "area_column must be a character string")
  expect_error(resp_download(df, area_column, 1, "LIE", "ADM1"), "resp_column must be a character string")
  expect_error(resp_download(df, area_column, resp_column, 1, "ADM1"), "country_code must be a character string")
  expect_error(resp_download(df, area_column, resp_column, "LIE", 1), "admin_level must be a character string")
  expect_error(resp_download(df, "a", resp_column, "LIE", "ADM1"), "df does not contain the column\\(s\\): a")
  expect_error(resp_download(df, area_column, "a", "LIE", "ADM1"), "df does not contain the column\\(s\\): a")
  expect_error(resp_download(df, area_column, resp_column, "LIE", "a"), "admin_level must be either ADM1 or ADM2")
  expect_error(resp_download(df, area_column, resp_column, "ZZZ", "ADM1"), "ZZZ is not a valid IS03 country code")
})

test_that("Check resp_download reports errors when data cannot be merged", {
  local_mock_downloads()
  tdf <- df
  tdf$area[11] <- "aaa"
  messages <- capture_messages(expect_warning(resp_download(tdf, area_column, resp_column, country_code[1], admin_level), "*"))
  expect_equal(messages[1], "Area data for Vaduz could not be matched with response data\n")
  expect_equal(messages[2], "Response data for aaa could not be matched with an area\n")

  tdf <- tdf[tdf$response < 11,]
  messages <- capture_messages(expect_warning(resp_download(tdf, area_column, resp_column, country_code[1], admin_level), "*"))
  expect_equal(messages[1], "Area data for Vaduz could not be matched with response data\n")

  tdf <- rbind(df, data.frame("area" = "aaa", response = 1))
  messages <- capture_messages(expect_warning(resp_download(tdf, area_column, resp_column, country_code[1], admin_level), "*"))
  expect_equal(messages[1], "Response data for aaa could not be matched with an area\n")
})

test_that("{testServer}: resp_download module loads response data into common", {
  local_mock_downloads()
  common <- test_common()
  shiny::testServer(module_server("resp_download"), args = list(common = common), {
    # error when no file uploaded
    session$setInputs(run = 1)
    expect_true(grepl("Please upload a spreadsheet", common$logger()))

    # error when no country selected
    session$setInputs(spread = data.frame(datapath = df_path, name = basename(df_path)), run = 2)
    expect_true(grepl("Please select a country", common$logger()))

    session$setInputs(response_column = resp_column,
                      area_column = area_column,
                      country = "Liechtenstein",
                      admin = "ADM1",
                      run = 3)
    expect_is(common$shape, "sf")
    expect_equal(nrow(common$shape), 11)
    expect_equal(common$response_name, resp_column)
    expect_equal(common$selected_country, "Liechtenstein")
    expect_equal(common$meta$resp_download$country, "LIE")
    expect_equal(common$meta$resp_download$admin_level, "ADM1")
    expect_equal(common$meta$resp_download$datapath, basename(df_path))
    expect_equal(session$returned$save(), list(country = "Liechtenstein",
                                               admin = "ADM1",
                                               area_column = area_column,
                                               response_column = resp_column))
  })
})

test_that("{testServer}: resp_download module reports errors from the data source", {
  local_mock_downloads(internet = FALSE)
  common <- test_common()
  shiny::testServer(module_server("resp_download"), args = list(common = common), {
    session$setInputs(spread = data.frame(datapath = df_path, name = basename(df_path)),
                      response_column = resp_column, area_column = area_column,
                      country = "Liechtenstein", admin = "ADM1", run = 1)
    expect_true(grepl("This module requires an internet connection", common$logger()))
    expect_null(common$shape)
  })
})
