#' Plot an environmental indicator
#'
#' Creates a spatial map from a single-layer raster.
#'
#' @param raster A single-layer terra::SpatRaster.
#' @param boundary An sf object containing the study-area boundary.
#' @param title Optional map title.
#' @param legend_title Optional legend title.
#' @param limits Optional minimum and maximum values for the colour scale.
#'
#' @return A ggplot2 object.
#'
#' @export
plot_indicator <- function(raster,
                           boundary,
                           title = NULL,
                           legend_title = "Value",
                           limits = NULL) {

  if (!inherits(raster, "SpatRaster")) {
    stop("'raster' must be a terra::SpatRaster object.")
  }

  if (!inherits(boundary, "sf")) {
    stop("'boundary' must be an sf object.")
  }

  raster_df <- terra::as.data.frame(
    raster,
    xy = TRUE,
    na.rm = TRUE
  )

  names(raster_df)[3] <- "value"

  ggplot2::ggplot() +

    ggplot2::geom_raster(
      data = raster_df,
      ggplot2::aes(
        x = x,
        y = y,
        fill = value
      )
    ) +

    ggplot2::geom_sf(
      data = boundary,
      fill = NA,
      colour = "black",
      linewidth = 0.4
    ) +

    viridis::scale_fill_viridis(
      name = legend_title,
      limits = limits,
      na.value = "transparent"
    ) +

    ggplot2::coord_sf(
      expand = FALSE
    ) +

    ggplot2::labs(
      title = title,
      x = "Longitude",
      y = "Latitude"
    ) +

    ggplot2::theme_minimal() +

    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold"
      )
    )
}

#' Plot boxplots for temporal comparison
#'
#' Creates a boxplot to compare the distribution of an environmental
#' indicator across different years.
#'
#' @param data A data frame produced by compare_years().
#' @param title Plot title.
#' @param y_label Label of the y-axis.
#'
#' @return A ggplot2 object.
#'
#' @export
plot_boxplot <- function(data,
                         title = NULL,
                         y_label = "Value") {

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.")
  }

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = factor(Year),
      y = Value,
      fill = factor(Year)
    )
  ) +

    ggplot2::geom_boxplot(
      alpha = 0.8,
      outlier.size = 0.8
    ) +

    ggplot2::scale_fill_viridis_d(
      guide = "none"
    ) +

    ggplot2::labs(
      title = title,
      x = "Year",
      y = y_label
    ) +

    ggplot2::theme_minimal() +

    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold"
      )
    )
}
