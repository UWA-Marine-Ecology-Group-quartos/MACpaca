plot_dhw <- function(prediction_limits) {
  # 4 labels per axis
  x_breaks <- round(seq(prediction_limits[1], prediction_limits[2], length.out = 6)[2:5], 1)
  y_breaks <- round(seq(prediction_limits[3], prediction_limits[4], length.out = 6)[2:5], 1)

  ggplot() +
    geom_spatraster(data = dhw) +
    scale_fill_viridis_c(na.value = NA, limits = c(0, NA)) +
    geom_sf(data = aus) +
    geom_sf(data = marine_parks, fill = NA, colour = "grey70", linewidth = 0.4) +
    facet_wrap(~lyr) +
    theme_minimal()  +
    labs(fill = "DHW (°C/weeks)") +
    scale_x_continuous(breaks = x_breaks) +
    scale_y_continuous(breaks = y_breaks) +
    coord_sf(xlim = c(prediction_limits[1], prediction_limits[2]),
             ylim = c(prediction_limits[3], prediction_limits[4]), crs = 4326) +
    theme(axis.text = element_text(size = 10))
}
