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

disagapp 1.0.6
=============
- Module tests now use `shiny::testServer()` instead of `{shinytest2}`.
- Fixed bug where the file names used in `resp_combine` were not stored and so missing from the Rmarkdown
- Calls to external data sources are made via internal functions in `R/download_functions.R` so that they can be mocked in tests. 
- `pred_transfer` returns an error to the logger if the boundaries of the selected country cannot be downloaded instead of crashing
