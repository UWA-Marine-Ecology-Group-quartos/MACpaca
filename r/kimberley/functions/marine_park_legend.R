marine_park_legend <- function(prediction_limits = NULL) {

  amp   <- marine_parks_amp
  state <- marine_parks_state

  # Keep only the zones inside the plot extent
  if (!is.null(prediction_limits)) {
    view <- sf::st_bbox(c(xmin = prediction_limits[1], xmax = prediction_limits[2],
                          ymin = prediction_limits[3], ymax = prediction_limits[4]),
                        crs = sf::st_crs(4326))
    amp   <- sf::st_crop(sf::st_make_valid(amp), view)
    state <- sf::st_crop(sf::st_make_valid(state), view)
  }

  p <- ggplot()

  if (nrow(state) > 0) {
    p <- p +
      geom_sf(data = state, aes(colour = zone), fill = NA, linewidth = 0.8) +
      scale_colour_manual(
        name   = "State Marine Park",
        values = with(state, setNames(colour, zone)),
        guide  = guide_legend(order = 2, ncol = 1,
                              override.aes = list(fill = NA, linewidth = 1))
      ) +
      ggnewscale::new_scale_color()
  }

  if (nrow(amp) > 0) {
    p <- p +
      geom_sf(data = amp, aes(colour = zone), fill = NA, linewidth = 0.8) +
      scale_colour_manual(
        name   = "Australian Marine Park",
        values = with(amp, setNames(colour, zone)),
        guide  = guide_legend(order = 1, ncol = 2,
                              override.aes = list(fill = NA, linewidth = 1))
      )
  }

  p <- p +
    theme_minimal() +
    theme(
      legend.position  = "bottom",
      legend.direction = "vertical",
      legend.box       = "horizontal",
      legend.text      = element_text(size = 10),
      legend.title     = element_text(size = 10, face = "bold")
    )

  cowplot::get_legend(p)
}
