#' Crop a raster to a Marine Protected Area boundary
#'
#' Crops and masks a raster using the boundary of a Marine Protected Area.
#'
#' @param raster A `terra::SpatRaster` object.
#' @param boundary An `sf` object representing the Marine Protected Area.
#'
#' @return A cropped `terra::SpatRaster`.
#'
#' @examples
#' # raster_crop <- crop_to_mpa(raster, boundary)
#'
#' @export

crop_to_mpa <- function(raster, boundary) {

  # Check input classes
  if (!inherits(raster, "SpatRaster")) {
    stop("'raster' must be a terra::SpatRaster object.", call. = FALSE)
  }

  if (!inherits(boundary, "sf")) {
    stop("'boundary' must be an sf object.", call. = FALSE)
  }

  # Convert sf to SpatVector
  boundary_vect <- terra::vect(boundary)

  # Crop raster
  raster_crop <- terra::crop(raster, boundary_vect)

  # Mask raster
  raster_crop <- terra::mask(raster_crop, boundary_vect)

  return(raster_crop)
}

