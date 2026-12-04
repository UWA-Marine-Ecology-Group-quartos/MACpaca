# Combined bubble plot: species richness (top row) and total abundance
bubble_plots <- function(dat,
                         ausc,
                         cwatr,
                         marine_parks_amp,
                         prediction_limits,
                         wasanc = NULL,
                         bubble_limits = NULL,
                         size_range   = c(1, 9),
                         n_size_breaks = 6,
                         park_linewidth = 0.8,
                         bathy = NULL) {

  plot_state <- !is.null(wasanc) && nrow(wasanc) > 0

  # Bubble plots can be zoomed in tighter than the prediction surface. Falls
  # back to prediction_limits when bubble_limits is not supplied.
  if (is.null(bubble_limits)) bubble_limits <- prediction_limits

  # ---- background map layer (drawn first, under the bubbles) ----
  build_background <- function() {
    c(
      # Bathymetry contours (30, 70 and 200 m), same as the prediction plots
      if (!is.null(bathy)) list(geom_contour(data = bathy, aes(x = x, y = y, z = Depth),
                                             colour = "black", breaks = c(-30, -70, -200),
                                             linewidth = 0.2)),
      list(geom_sf(data = ausc, fill = "seashell2", colour = "black", linewidth = 0.2))
    )
  }

  # ---- park boundary layer + zone-coloured legends (drawn last, on top) ----
  build_parks <- function(show_park_legend = FALSE) {

    state_layers <- if (plot_state) {

      ngari_colours <- wasanc %>%
        st_drop_geometry() %>%
        distinct(zone, colour) %>%
        arrange(zone) %>%
        pull(colour)

      list(
        geom_sf(
          data        = wasanc,
          aes(colour  = zone),
          fill        = NA,
          linewidth   = park_linewidth,
          show.legend = show_park_legend
        ),
        scale_colour_manual(
          name   = "State Marine Park",
          guide  = "legend",
          values = with(wasanc, setNames(colour, zone))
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
    } else {
      list()
    }

    c(
      state_layers,
      list(
        geom_sf(
          data        = dplyr::arrange(marine_parks_amp, grepl("National Park", zone)),
          aes(colour  = zone),
          fill        = NA,
          show.legend = show_park_legend,
          linewidth   = park_linewidth
        ),
        geom_sf(data = cwatr, colour = "firebrick", linewidth = park_linewidth),
        scale_colour_manual(
          name   = "Australian Marine Parks",
          guide  = "legend",
          values = with(marine_parks_amp, setNames(colour, zone))
        ),
        guides(colour = guide_legend(
          order          = 1,
          ncol           = if (plot_state) 2 else 3,
          title.position = "top",
          override.aes   = list(fill = NA, linewidth = 1),
          title.theme    = element_text(size = 9, face = "bold")
        )),
        ggnewscale::new_scale_color()
      )
    )
  }

  # ---- helper to build one metric's row (faceted by year) ----
  build_panel <- function(metric_response, legend_title) {

    plot_dat <- dat %>%
      dplyr::filter(response %in% metric_response) %>%
      dplyr::distinct(campaignid, sample, longitude_dd, latitude_dd,
                      status, year, count) %>%
      dplyr::filter(!is.na(count))

    # Shared breaks so the colour and size guides merge into one legend with
    # n_size_breaks keys, showing the full range of bubble sizes.
    size_breaks <- scales::breaks_pretty(n = n_size_breaks)(
      range(plot_dat$count, na.rm = TRUE)
    )
    size_breaks <- size_breaks[size_breaks >= min(plot_dat$count, na.rm = TRUE) &
                                 size_breaks <= max(plot_dat$count, na.rm = TRUE)]
    size_breaks <- unique(round(size_breaks)) # MaxN is a whole number

    ggplot() +
      build_background() +
      geom_point(
        data = plot_dat,
        aes(x = longitude_dd, y = latitude_dd, size = count, colour = count),
        alpha = 0.85,
        shape = 16
      ) +
      scale_colour_viridis_c(
        name   = legend_title,
        option = "viridis",
        breaks = size_breaks,
        guide  = guide_legend()
      ) +
      scale_size_continuous(
        name   = legend_title,
        range  = size_range,
        breaks = size_breaks
      ) +
      ggnewscale::new_scale_color() +
      build_parks(show_park_legend = FALSE) +
      scale_x_continuous(breaks = c(113.1, 113.2)) +
      scale_y_continuous(breaks = c(-27.16, -27.12, -27.08)) +
      coord_sf(
        xlim   = c(bubble_limits[1], bubble_limits[2]),
        ylim   = c(bubble_limits[3], bubble_limits[4]),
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

  # ---- stack richness + abundance rows into the 2x2 grid ----
  combined_panels <- cowplot::plot_grid(
    p_richness, p_abundance,
    ncol   = 1,
    align  = "v",
    axis   = "lr",
    labels = c("a)", "b)")
  )

  # ---- attach the shared AMP/state park legend at the bottom ----
  cowplot::plot_grid(
    combined_panels,
    marine_park_legend(wasanc = wasanc),
    ncol        = 1,
    rel_heights = c(1, 0.145)
  )
}
