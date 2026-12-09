disagapp 1.0.0
=============
Initial release

disagapp 1.0.1
=============
- Updated example covariates and aggregation data
- Made `cov_upload` more robust by handling non-tif files and multi-layered rasters

disagapp 1.0.2
=============
- `cov_bioclim` only downloads selected layers from the data source

disagapp 1.0.3
=============
- Improved consistency of various UI elements
- Fixed bug preventing `resp_shape` being included in Rmarkdown

disagapp 1.0.4
=============
- Removed `resp_edit` module due to {leaflet.extras} being archived on CRAN
- Move dependencies from Imports to Depends and import in `global.R` instead

disagapp 1.0.5
=============
- Replaced `resp_edit` module
- Stop running examples that download covariates
- Check internet connection before downloading data
- Module tests now use `shiny::testServer()` instead of `{shinytest2}` so that a single module can be tested without starting the whole app. `tests/testthat/helper_module_server.R` provides `test_common()` to create a `common` object and `module_server()` to load a module for testing.
- Fixed bug where the file names used in `resp_combine` were not stored and so missing from the Rmarkdown
- Calls to external data sources are made via internal functions in `R/download_functions.R` so that they can be mocked in tests. Tests of the functions and modules that download data (including boundaries for `resp_download` and `pred_transfer`) use `local_mock_downloads()` and no longer depend on the data sources. Tests using the live data sources are run when the `DISAGAPP_LIVE_TESTS` environment variable is `true`
- Removed a double slash from the urls used to download nighttime light, temperature and precipitation data from Worldpop
- `pred_transfer` returns an error to the logger if the boundaries of the selected country cannot be downloaded instead of crashing
- Added `{future}` to Imports as it is required by the app to run tasks asynchronously
