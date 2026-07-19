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

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = factor(year),
      y = value,
      fill = factor(year)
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

#' Plot change map
#'
#' Creates a map showing the change between two raster layers.
#'
#' @param change_raster A terra SpatRaster containing the change values.
#' @param boundary An sf object representing the MPA boundary.
#' @param title Plot title.
#' @param legend_title Legend title.
#' @param limits Optional colour scale limits.
#'
#' @return A ggplot object.
#'
#' @export
plot_change <- function(change_raster,
                        boundary,
                        title = NULL,
                        legend_title = "Change",
                        limits = NULL) {

  if (!inherits(change_raster, "SpatRaster")) {
    stop("'change_raster' must be a terra SpatRaster.")
  }

  if (!inherits(boundary, "sf")) {
    stop("'boundary' must be an sf object.")
  }

  change_df <- terra::as.data.frame(
    change_raster,
    xy = TRUE,
    na.rm = TRUE
  )

  names(change_df)[3] <- "value"

  ggplot2::ggplot() +

    ggplot2::geom_raster(
      data = change_df,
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
      linewidth = 0.4,
      inherit.aes = FALSE
    ) +

    viridis::scale_fill_viridis(
      option = "C",
      limits = limits,
      na.value = "transparent",
      name = legend_title
    ) +

    ggplot2::coord_sf(expand = FALSE) +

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
      ),
      panel.grid = ggplot2::element_blank()
    )
}

