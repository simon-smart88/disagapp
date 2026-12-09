####################### #
# EXTERNAL DATA SOURCES #
####################### #

# Every call to an external data source goes through one of these functions so
# that they can be replaced in tests using testthat::local_mocked_bindings()
# and the tests do not depend on the data sources being available.

#' @title internet_available
#' @description For internal use. Check whether there is an internet connection
#' @returns logical
#' @keywords internal
#' @export
internet_available <- function(){
  curl::has_internet()
}

#' @title read_remote_raster
#' @description For internal use. Read a raster from a remote url
#' @param url character. The url of the raster
#' @param ... Additional arguments passed to `terra::rast()` e.g. `lyrs` or `win`
#' @returns SpatRaster
#' @keywords internal
#' @noRd
read_remote_raster <- function(url, ...){
  terra::rast(url, ...)
}

#' @title get_access_raster
#' @description For internal use. Download accessibility data from the Malaria Atlas Project
#' @param dataset_id character. The id of the dataset
#' @param shape sf. The area to download data for
#' @returns SpatRaster
#' @keywords internal
#' @noRd
get_access_raster <- function(dataset_id, shape){
  malariaAtlas::getRaster(dataset_id = dataset_id, shp = shape)
}

#' @title get_worldpop_api
#' @description For internal use. Query the Worldpop API
#' @param url character. The API url
#' @returns The `data` element of the API response, or NULL if the request failed
#' @keywords internal
#' @noRd
get_worldpop_api <- function(url){
  resp <- httr2::request(url) |> httr2::req_perform()
  if (httr2::resp_status(resp) != 200){
    return(NULL)
  }
  httr2::resp_body_json(resp)$data
}

#' @title get_boundaries
#' @description For internal use. Download administrative boundaries from geoBoundaries
#' @param country_code character. ISO3 country code
#' @param admin_level character. The administrative level e.g. `ADM1`
#' @returns sf object, or NULL if the boundaries could not be downloaded
#' @keywords internal
#' @noRd
get_boundaries <- function(country_code, admin_level){
  url <- glue::glue("https://www.geoboundaries.org/api/current/gbOpen/{country_code}/{admin_level}/")
  resp <- tryCatch(
    httr2::request(url) |> httr2::req_perform(),
    httr2_http_404 = function(cnd){NULL}
  )
  if (is.null(resp) || httr2::resp_status(resp) != 200){
    return(NULL)
  }
  cont <- httr2::resp_body_json(resp)
  sf::st_read(cont$gjDownloadURL, quiet = TRUE)
}
