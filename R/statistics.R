#' Calculate summary statistics for a raster
#'
#' Calculates basic descriptive statistics for a raster.
#'
#' @param raster A `terra::SpatRaster` object.
#'
#' @return A data.frame containing summary statistics.
#'
#' @examples
#' # stats <- summary_statistics(raster)
#'
#' @export

summary_statistics <- function(raster) {

  # Check input
  if (!inherits(raster, "SpatRaster")) {
    stop("'raster' must be a terra::SpatRaster object.", call. = FALSE)
  }

  # Extract raster values
  values <- terra::values(raster, na.rm = TRUE)

  # Calculate statistics
  stats <- data.frame(
    Mean = mean(values),
    Median = median(values),
    SD = sd(values),
    Minimum = min(values),
    Maximum = max(values)
  )

  return(stats)
}
