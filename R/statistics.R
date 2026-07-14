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
    N = length(values),
    Mean = mean(values),
    Median = stats::median(values),,
    SD = sd(values),
    Minimum = min(values),
    Maximum = max(values)
  )

  return(stats)
}
#' Calculate summary statistics for a raster
#'
#' Calculates basic descriptive statistics for valid raster cells.
#'
#' @param raster A `terra::SpatRaster` object.
#'
#' @return A data frame containing the number of observations, mean, median,
#'   standard deviation, minimum, and maximum.
#'
#' @examples
#' # stats <- summary_statistics(raster)
#'
#' @export
summary_statistics <- function(raster) {

  if (!inherits(raster, "SpatRaster")) {
    stop(
      "'raster' must be a terra::SpatRaster object.",
      call. = FALSE
    )
  }

  values <- terra::values(raster, na.rm = TRUE)

  if (is.matrix(values)) {
    values <- values[, 1]
  }

  values <- as.numeric(values)

  if (length(values) == 0) {
    stop("The raster contains no valid values.", call. = FALSE)
  }

  data.frame(
    N = length(values),
    Mean = mean(values),
    Median = stats::median(values),
    SD = stats::sd(values),
    Minimum = min(values),
    Maximum = max(values)
  )
}


#' Calculate percentage change
#'
#' Calculates percentage change between an initial and a final value.
#'
#' @param old_value Numeric. Initial value.
#' @param new_value Numeric. Final value.
#'
#' @return A numeric percentage change.
#'
#' @examples
#' calculate_percent_change(20, 25)
#'
#' @export
calculate_percent_change <- function(old_value, new_value) {

  if (!is.numeric(old_value) || !is.numeric(new_value)) {
    stop(
      "'old_value' and 'new_value' must be numeric.",
      call. = FALSE
    )
  }

  if (any(old_value == 0, na.rm = TRUE)) {
    stop(
      "'old_value' cannot be zero.",
      call. = FALSE
    )
  }

  ((new_value - old_value) / old_value) * 100
}
