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
