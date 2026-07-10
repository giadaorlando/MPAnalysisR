#' Load a raster dataset
#'
#' Reads a raster file (e.g. GeoTIFF) and returns it as a
#' `terra::SpatRaster` object.
#'
#' @param filepath Character. Path to the raster file.
#'
#' @return A `terra::SpatRaster` object.
#'
#' @examples
#' # raster <- load_raster("SST_2000.tif")
#'
#' @export

load_raster <- function(filepath) {

  # Check that the file exists
  if (!file.exists(filepath)) {
    stop("The specified file does not exist.", call. = FALSE)
  }

  # Read raster
  raster <- terra::rast(filepath)

  return(raster)
}
#' Load a boundary shapefile
#'
#' Reads a boundary shapefile and returns it as an `sf` object.
#'
#' @param filepath Character. Path to the shapefile (.shp).
#'
#' @return An `sf` object.
#'
#' @examples
#' # boundary <- load_boundary("FloridaKeys.shp")
#'
#' @export

load_boundary <- function(filepath) {

  # Check that the file exists
  if (!file.exists(filepath)) {
    stop("The specified shapefile does not exist.", call. = FALSE)
  }

  # Read shapefile
  boundary <- sf::st_read(filepath, quiet = TRUE)

  return(boundary)
}
