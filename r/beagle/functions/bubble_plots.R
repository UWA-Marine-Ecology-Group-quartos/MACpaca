bubble_plots <- function(dat,
                         ausc,
                         cwatr,
                         marine_parks_amp,
                         wasanc,
                         prediction_limits,
                         size_range   = c(1, 6),
                         park_linewidth = 0.8) {

  yrs <- dat %>%
    dplyr::pull(year) %>%
    unique() %>%
    sort() %>%
    as.character()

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
    sf::st_union(is_coverage = TRUE) %>%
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

  # ---- background map layer (drawn first, under the bubbles) ----
  build_background <- function() {
    list(
      geom_sf(data = ausc, fill = "seashell2", colour = "black", linewidth = 0.2)
    )
  }

  # ---- park boundary layer + zone-coloured legends (drawn last, on top) ----
  build_parks <- function(show_park_legend = FALSE) {
    list(
      ggnewscale::new_scale_color(),
      geom_sf(
        data        = dplyr::arrange(amp_by_year, grepl("National Park", zone)),
        aes(colour  = zone),
        fill        = NA,
        show.legend = show_park_legend,
        linewidth   = park_linewidth
      ),
      scale_colour_manual(
        name   = "Australian Marine Parks",
        guide  = "legend",
        values = with(amp_by_year, setNames(colour, zone))
      ),
      guides(colour = guide_legend(
        order          = 1,
        ncol           = 2,
        title.position = "top",
        override.aes   = list(fill = NA, linewidth = 1),
        title.theme    = element_text(size = 9, face = "bold")
      )),
      geom_sf(data = cwatr, colour = "firebrick", linewidth = park_linewidth),
      ggnewscale::new_scale_color(),
      geom_sf(
        data        = marine_parks_state,
        aes(colour  = zone),
        fill        = NA,
        linewidth   = park_linewidth,
        show.legend = show_park_legend
      ),
      scale_colour_manual(
        name   = "State Marine Park",
        guide  = "legend",
        values = with(marine_parks_state, setNames(colour, zone))
      ),
      guides(colour = guide_legend(
        order          = 2,
        ncol           = 1,
        title.position = "top",
        override.aes   = list(colour = ngari_colours, fill = NA, linewidth = 1),
        title.theme    = element_text(size = 9, face = "bold")
      )),
      ggnewscale::new_scale_color()
    )
  }

  # ---- helper to build one metric's row (faceted by year) ----
  build_panel <- function(metric_response, legend_title) {

    plot_dat <- dat %>%
      dplyr::filter(response %in% metric_response) %>%
      dplyr::distinct(campaignid, sample, longitude_dd, latitude_dd,
                      status, year, count) %>%
      dplyr::filter(!is.na(count))

    ggplot() +
      build_background() +
      build_parks(show_park_legend = FALSE) +
      geom_point(
        data = plot_dat,
        aes(x = longitude_dd, y = latitude_dd, size = count, colour = count),
        alpha = 0.85,
        shape = 16
      ) +
      scale_colour_viridis_c(
        name   = legend_title,
        option = "viridis",
        guide  = guide_legend()
      ) +
      scale_size_continuous(
        name  = legend_title,
        range = size_range
      ) +
      coord_sf(
        xlim   = c(prediction_limits[1], prediction_limits[2]),
        ylim   = c(prediction_limits[3], prediction_limits[4]),
        crs    = 4326,
        expand = FALSE
      ) +
      labs(x = NULL, y = NULL) +
      facet_wrap(~year, nrow = 1) +
      theme_bw() +
      theme(
        panel.grid       = element_blank(),
        axis.text        = element_text(size = 7),
        legend.position  = "right",
        strip.text       = element_text(size = 9, face = "bold")
      )
  }

  p_richness  <- build_panel("species_richness", "Species\nrichness")
  p_abundance <- build_panel("total_abundance",  "Total\nabundance\n(MaxN)")

  combined_panels <- cowplot::plot_grid(
    p_richness, p_abundance,
    ncol   = 1,
    align  = "v",
    axis   = "lr",
    labels = c("a)", "b)")
  )

  cowplot::plot_grid(
    combined_panels,
    marine_park_legend(),
    ncol        = 1,
    rel_heights = c(1, 0.145)
  )
}
