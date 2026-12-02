categoricalhabitat_plot_multi <- function(dat_list, prediction_limits, habitat_lookup) {

  yrs <- names(dat_list)

  if (is.null(yrs) || any(yrs == "")) {
    stop("dat_list must be a named list")
  }

  # All available colours in canonical display order
  all_colours <- c(
    "Bare Rock"                  = "grey40",
    "Sessile invertebrates" = "plum",
    "Macroalgae"            = "darkgoldenrod4",
    "Seagrass"              = "forestgreen",
    "Sediment"                  = "wheat"
  )

  # Filter to modelled taxa only, preserving canonical order
  all_levels      <- names(all_colours)
  modelled        <- names(habitat_lookup)
  hab_levels      <- all_levels[all_levels %in% modelled]
  habitat_colours <- all_colours[hab_levels]

  pred_cat <- purrr::map_dfr(seq_along(dat_list), function(i) {
    dat_list[[i]] %>%
      as.data.frame(xy = TRUE) %>%
      dplyr::mutate(year = yrs[i]) %>%
      normalise_se()
  }) %>%
    dplyr::mutate(
      year    = factor(year, levels = yrs),
      dom_tag = as.character(dom_tag),
      dom_tag = dplyr::case_when(
        dom_tag %in% c("sand", "Sand")                                                        ~ "Sediment",
        dom_tag %in% c("macro", "macroalgae", "Macroalgae")                                   ~ "Macroalgae",
        dom_tag %in% c("seagrass", "seagrasses", "Seagrass", "Seagrasses")                    ~ "Seagrass",
        dom_tag %in% c("rock", "Rock")                                                        ~ "Bare Rock",
        dom_tag %in% c("sessile invertebrates", "Sessile Invertebrates", "inverts", "Inverts") ~ "Sessile invertebrates",
        TRUE ~ dom_tag
      ),
      dom_tag = factor(dom_tag, levels = hab_levels)
    )

  ngari_colours <- marine_parks_state %>%
    st_drop_geometry() %>%
    distinct(zone, colour) %>%
    arrange(zone) %>%
    pull(colour)


  muz_colour <- marine_parks_amp %>%
    sf::st_drop_geometry() %>%
    dplyr::filter(zone == "Multiple Use Zone") %>%
    dplyr::pull(colour)

  amp_2018 <- marine_parks_amp %>%
    sf::st_union() %>%
    sf::st_sf(geometry = ., zone = "Multiple Use Zone", colour = muz_colour, year = "2018")

  amp_2025 <- marine_parks_amp %>%
    dplyr::filter(zone %in% c("National Park Zone", "Multiple Use Zone")) %>%
    dplyr::mutate(year = "2025")

  amp_by_year <- dplyr::bind_rows(amp_2018, amp_2025) %>%
    dplyr::filter(year %in% yrs) %>%
    dplyr::mutate(year = factor(year, levels = yrs))

  amp_colours <- amp_by_year %>%
    st_drop_geometry() %>%
    distinct(zone, colour) %>%
    arrange(zone) %>%
    pull(colour)


  ggplot() +
    geom_tile(data = pred_cat, aes(x = x, y = y, fill = dom_tag)) +
    scale_fill_manual(
      name     = "Habitat",
      limits   = hab_levels,
      values   = habitat_colours,
      na.value = "transparent",
      drop     = FALSE
    ) +
    guides(
      fill = guide_legend(
        order         = 1,
        override.aes  = list(
          colour    = NA,
          fill      = unname(habitat_colours),
          linewidth = 0.5
        )
      )
    ) +
    labs(x = NULL, y = NULL) +
    geom_contour(
      data = bathy,
      aes(x = x, y = y, z = Depth),
      colour    = "black",
      breaks    = c(-30, -70, -200),
      linewidth = 0.2
    ) +
    geom_sf(data = ausc, fill = "seashell2", colour = "grey80", linewidth = 0.5) +
    ggnewscale::new_scale_color() +
    geom_sf(
      data        = dplyr::arrange(amp_by_year, grepl("National Park", zone)),
      aes(colour  = zone),
      fill        = NA,
      linewidth   = 0.8,
      show.legend = TRUE
    ) +
    scale_colour_manual(
      name  = "Australian Marine Park",
      guide = "legend",
      values = with(amp_by_year, setNames(colour, zone))
    ) +
    guides(
      colour_ggnewscale_2 = guide_legend(
        order        = 2,
        override.aes = list(colour = amp_colours, fill = NA, linewidth = 1)
      )
    ) +
    geom_sf(
      data      = cwatr,
      colour    = "red",
      linewidth = 0.5
    ) +
    ggnewscale::new_scale_color() +
    geom_sf(
      data        = marine_parks_state,
      aes(colour  = zone),
      fill        = NA,
      linewidth   = 0.8,
      show.legend = TRUE
    ) +
    scale_colour_manual(
      name  = "State Marine Park",
      guide = "legend",
      values = with(marine_parks_state, setNames(colour, zone))
    ) +
    guides(
      colour = guide_legend(
        order        = 3,
        override.aes = list(
          colour    = ngari_colours,
          fill      = NA,
          linewidth = 1
        )
      )
    ) +
    coord_sf(
      xlim   = c(prediction_limits[1], prediction_limits[2]),
      ylim   = c(prediction_limits[3], prediction_limits[4]),
      crs    = 4326,
      expand = FALSE
    ) +
    facet_wrap(~year, nrow = 1) +
    theme_minimal() +
    theme(
      panel.background = element_rect(fill = "white", colour = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.direction = "vertical",
      legend.box       = "horizontal",
      legend.text      = element_text(size = 10),
      legend.title     = element_text(size = 10, face = "bold"),
      strip.text       = element_text(size = 12, face = "bold")
    )
}

