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

#' Reproject spatial data
#'
#' Reprojects a raster or vector object to a specified coordinate
#' reference system.
#'
#' @param data A `terra::SpatRaster`, `terra::SpatVector`, or `sf` object.
#' @param crs Character. Target coordinate reference system.
#'
#' @return The reprojected spatial object.
#'
#' @examples
#' # projected <- project_data(raster, "EPSG:4326")
#'
#' @export
project_data <- function(data, crs) {

  if (inherits(data, "SpatRaster") || inherits(data, "SpatVector")) {
    return(terra::project(data, crs))
  }

  if (inherits(data, "sf")) {
    return(sf::st_transform(data, crs))
  }

  stop(
    "'data' must be a SpatRaster, SpatVector, or sf object.",
    call. = FALSE
  )
}


#' Mask land areas from a marine raster
#'
#' Removes raster cells located inside land polygons.
#'
#' @param raster A `terra::SpatRaster` object.
#' @param land An `sf` or `terra::SpatVector` object representing land areas.
#'
#' @return A masked `terra::SpatRaster`.
#'
#' @examples
#' # marine_raster <- mask_land(raster, land)
#'
#' @export
mask_land <- function(raster, land) {

  if (!inherits(raster, "SpatRaster")) {
    stop(
      "'raster' must be a terra::SpatRaster object.",
      call. = FALSE
    )
  }

  if (inherits(land, "sf")) {
    land <- terra::vect(land)
  }

  if (!inherits(land, "SpatVector")) {
    stop(
      "'land' must be an sf or terra::SpatVector object.",
      call. = FALSE
    )
  }

  terra::mask(raster, land, inverse = TRUE)
}
