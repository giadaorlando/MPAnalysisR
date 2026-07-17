#' Calculate summary statistics for a raster
#'
#' Calculates basic descriptive statistics for valid raster cells.
#'
#' @param raster A terra::SpatRaster object.
#'
#' @return A data frame containing descriptive statistics.
#'
#' @export
summary_statistics <- function(raster) {

  if (!inherits(raster, "SpatRaster")) {
    stop("'raster' must be a terra::SpatRaster object.")
  }

  values <- terra::values(raster, na.rm = TRUE)

  if (is.matrix(values)) {
    values <- values[, 1]
  }

  values <- as.numeric(values)

  if (length(values) == 0) {
    stop("The raster contains no valid values.")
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
#' @param old_value Initial numeric value.
#' @param new_value Final numeric value.
#'
#' @return Percentage change.
#'
#' @export
calculate_percent_change <- function(old_value, new_value) {

  if (!is.numeric(old_value) || !is.numeric(new_value)) {
    stop("'old_value' and 'new_value' must be numeric.")
  }

  if (any(old_value == 0, na.rm = TRUE)) {
    stop("'old_value' cannot be zero.")
  }

  ((new_value - old_value) / old_value) * 100
}
