#' Plot an environmental indicator
#'
#' Creates a spatial map from a single-layer raster.
#'
#' @param raster A single-layer `terra::SpatRaster`.
#' @param title Optional character title.
#' @param legend_title Optional character legend title.
#'
#' @return A `ggplot2` object.
#'
#' @examples
#' # plot_indicator(raster, title = "SST 2024")
#'
#' @export
plot_indicator <- function(raster,
                           title = NULL,
                           legend_title = "Value") {

  if (!inherits(raster, "SpatRaster")) {
    stop(
      "'raster' must be a terra::SpatRaster object.",
      call. = FALSE
    )
  }

  if (terra::nlyr(raster) != 1) {
    stop(
      "'raster' must contain exactly one layer.",
      call. = FALSE
    )
  }

  raster_df <- terra::as.data.frame(
    raster,
    xy = TRUE,
    na.rm = TRUE
  )

  names(raster_df)[3] <- "value"

  ggplot2::ggplot(
    raster_df,
    ggplot2::aes(x = x, y = y, fill = value)
  ) +
    ggplot2::geom_raster() +
    viridis::scale_fill_viridis(name = legend_title) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = title,
      x = "Longitude",
      y = "Latitude"
    ) +
    ggplot2::theme_minimal()
}


#' Plot raster change
#'
#' Creates a spatial map showing differences between two periods.
#'
#' @param change_raster A single-layer `terra::SpatRaster`, usually produced
#'   by `calculate_change()`.
#' @param title Optional character title.
#'
#' @return A `ggplot2` object.
#'
#' @examples
#' # plot_change(change_raster, title = "Change from 2000 to 2024")
#'
#' @export
plot_change <- function(change_raster, title = NULL) {

  if (!inherits(change_raster, "SpatRaster")) {
    stop(
      "'change_raster' must be a terra::SpatRaster object.",
      call. = FALSE
    )
  }

  if (terra::nlyr(change_raster) != 1) {
    stop(
      "'change_raster' must contain exactly one layer.",
      call. = FALSE
    )
  }

  raster_df <- terra::as.data.frame(
    change_raster,
    xy = TRUE,
    na.rm = TRUE
  )

  names(raster_df)[3] <- "change"

  ggplot2::ggplot(
    raster_df,
    ggplot2::aes(x = x, y = y, fill = change)
  ) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_gradient2(name = "Change") +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = title,
      x = "Longitude",
      y = "Latitude"
    ) +
    ggplot2::theme_minimal()
}


#' Plot indicator values by year
#'
#' Creates boxplots for environmental indicator values across multiple years.
#'
#' @param data A data frame produced by `compare_years()`.
#' @param title Optional character title.
#' @param y_label Optional character label for the y-axis.
#'
#' @return A `ggplot2` object.
#'
#' @examples
#' # plot_boxplot(comparison, title = "SST comparison")
#'
#' @export
plot_boxplot <- function(data,
                         title = NULL,
                         y_label = "Value") {

  required_columns <- c("value", "year")

  if (!all(required_columns %in% names(data))) {
    stop(
      "'data' must contain columns named 'value' and 'year'.",
      call. = FALSE
    )
  }

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = factor(year),
      y = value,
      fill = factor(year)
    )
  ) +
    ggplot2::geom_boxplot(show.legend = FALSE) +
    ggplot2::labs(
      title = title,
      x = "Year",
      y = y_label
    ) +
    ggplot2::theme_minimal()
}
