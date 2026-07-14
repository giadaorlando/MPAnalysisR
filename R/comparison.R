#' Extract raster indicator values
#'
#' Extracts valid values from a raster and returns them in a data frame.
#'
#' @param raster A `terra::SpatRaster` object.
#' @param year Optional numeric value identifying the observation year.
#' @param variable Optional character value identifying the environmental
#'   variable.
#'
#' @return A data frame containing raster values and optional metadata.
#'
#' @examples
#' # values <- extract_indicator(raster, year = 2000, variable = "SST")
#'
#' @export
extract_indicator <- function(raster, year = NULL, variable = NULL) {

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

  result <- data.frame(value = as.numeric(values))

  if (!is.null(year)) {
    result$year <- year
  }

  if (!is.null(variable)) {
    result$variable <- variable
  }

  result
}


#' Compare an environmental indicator among years
#'
#' Combines values extracted from multiple rasters into a single data frame.
#'
#' @param rasters A list of `terra::SpatRaster` objects.
#' @param years Numeric vector containing one year for each raster.
#' @param variable Optional character value identifying the indicator.
#'
#' @return A data frame containing values for all selected years.
#'
#' @examples
#' # comparison <- compare_years(
#' #   rasters = list(raster2000, raster2012, raster2024),
#' #   years = c(2000, 2012, 2024),
#' #   variable = "SST"
#' # )
#'
#' @export
compare_years <- function(rasters, years, variable = NULL) {

  if (!is.list(rasters)) {
    stop("'rasters' must be a list.", call. = FALSE)
  }

  if (length(rasters) != length(years)) {
    stop(
      "'rasters' and 'years' must have the same length.",
      call. = FALSE
    )
  }

  results <- lapply(
    seq_along(rasters),
    function(i) {
      extract_indicator(
        raster = rasters[[i]],
        year = years[i],
        variable = variable
      )
    }
  )

  do.call(rbind, results)
}


#' Calculate change between two rasters
#'
#' Calculates the cell-by-cell difference between a recent raster and an
#' earlier raster.
#'
#' @param old_raster A `terra::SpatRaster` representing the earlier period.
#' @param new_raster A `terra::SpatRaster` representing the later period.
#'
#' @return A `terra::SpatRaster` containing `new_raster - old_raster`.
#'
#' @examples
#' # change <- calculate_change(raster2000, raster2024)
#'
#' @export
calculate_change <- function(old_raster, new_raster) {

  if (!inherits(old_raster, "SpatRaster") ||
      !inherits(new_raster, "SpatRaster")) {
    stop(
      "Both inputs must be terra::SpatRaster objects.",
      call. = FALSE
    )
  }

  same_geometry <- terra::compareGeom(
    old_raster,
    new_raster,
    stopOnError = FALSE
  )

  if (!same_geometry) {
    stop(
      "The rasters must have the same extent, resolution, and CRS.",
      call. = FALSE
    )
  }

  new_raster - old_raster
}
