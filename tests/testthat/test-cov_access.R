online <- check_url("https://data.malariaatlas.org/")

# malariaAtlas turns off s2 for the whole session, which breaks st_area() in
# other tests when lwgeom is not installed, so restore it after each test
local_s2 <- function(env = parent.frame()) {
  s2 <- sf::sf_use_s2()
  withr::defer(suppressMessages(sf::sf_use_s2(s2)), envir = env)
}

test_that("Check cov_access function works as expected", {
  skip_if_not(online)
  local_s2()
  result <- cov_access(lie_shape, "Travel Time to Cities (2015)")
  expect_is(result, "SpatRaster")
})

test_that("Check cov_access function returns errors as expected", {
  expect_error(cov_access(123, "Travel Time to Cities (2015)"), "Shape must be an sf object")
  expect_error(cov_access(shape, 123), "layer must be a character string")
  expect_error(cov_access(shape, "layer"), "layer is not a valid accessibility layer")
})

test_that("{testServer}: cov_access module downloads accessibility data", {
  skip_if_not(online)
  skip_on_cran()
  local_s2()

  common <- test_common()
  shiny::testServer(module_server("cov_access"), args = list(common = common), {
    # error when no response data
    session$setInputs(layer = "Travel Time to Cities (2015)", run = 1)
    expect_true(grepl("Please upload response data first", common$logger()))

    common$shape <- lie_shape
    common$response_name <- "response"
    session$setInputs(run = 2)
    expect_is(common$covs, "list")
    expect_is(common$covs[["Travel Time to Cities (2015)"]], "SpatRaster")
    expect_true(grepl("Accessibility data has been downloaded", common$logger()))
    expect_equal(common$meta$cov_access$layer, "Travel Time to Cities (2015)")
  })
})
