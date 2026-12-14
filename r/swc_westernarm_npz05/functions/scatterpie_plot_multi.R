scatterpie_plot_multi <- function(benthos, years, site_limits = NULL,
                                  pie_radius = 0.004, pad = 0.05) {
  benthos_plot <- benthos %>%
    dplyr::filter(as.character(year) %in% as.character(years)) %>%
    dplyr::filter(
      is.finite(longitude_dd),
      is.finite(latitude_dd)
    ) %>%
    dplyr::mutate(
      year = factor(year, levels = years)
    ) %>%
    dplyr::arrange(year, desc(Sand))
  # Computed from every retained year together, so the facets stay on a common
  # window. Pass site_limits explicitly to override.
  if (is.null(site_limits)) {
    site_limits <- c(
      range(benthos_plot$longitude_dd, na.rm = TRUE),
      range(benthos_plot$latitude_dd,  na.rm = TRUE)
    ) + c(-pad, pad, -pad, pad)
  }
  ggplot() +
    geom_contour_filled(
      data = bathy,
      aes(x, y, z = Depth, fill = after_stat(level)),
      color = "black",
      breaks = c(-30, -70, -200, -700, -2000, -4000),
      linewidth = 0.1
    ) +
    depth_fills +
    new_scale_fill() +
    geom_sf(data = ausc, fill = "seashell2", colour = "black", linewidth = 0.1) +
    geom_sf(data = wasanc, fill = "#bfd054", alpha = 2/5, colour = NA) +
    wampa_fills +
    labs(fill = "State Marine Parks") +
    new_scale_fill() +
    geom_sf(data = npz, fill = "#7bbc63", alpha = 2/5, colour = NA) +
    geom_sf(data = cwatr, colour = "firebrick", alpha = 4/5, linewidth = 0.3) +
    new_scale_fill() +
    geom_scatterpie(
      data = benthos_plot,
      aes(x = longitude_dd, y = latitude_dd, r = pie_radius),
      cols = c(
        "Sand",
        "Sessile invertebrates",
        "Rock",
        "Macroalgae",
        "Seagrass"
      ),
      colour = NA
    ) +
    labs(x = "Longitude", y = "Latitude", fill = "Habitat") +
    hab_fills +
    facet_wrap(~year, nrow = 2, ncol = 2) +
    scale_x_continuous(breaks = c(114.6, 114.9)) +
    scale_y_continuous(breaks = round(site_limits[3] + c(0.2, 0.5, 0.8) * (site_limits[4] - site_limits[3]), 2)) +
    coord_sf(
      xlim = c(site_limits[1], site_limits[2]),
      ylim = c(site_limits[3], site_limits[4]),
      crs = 4326
    ) +
    theme_minimal() +
    theme(
      panel.background = element_rect(fill = "#b9d1d6", colour = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.spacing.x = unit(6, "mm"),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      strip.text = element_text(size = 12, face = "bold"),
      legend.text = element_text(size = 12),
      legend.title = element_blank()
    )
}
