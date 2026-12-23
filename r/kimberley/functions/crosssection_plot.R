crosssection_plot <- function(bath_df1, crosssection_labels, label_offset,
                              segment_offset, parks_file) {
  paleo <- data.frame(depth = c(-118, -94, -63, -41),
                      label = c("20-30 Ka", "15-17 Ka", "12-13 Ka", "9-10 Ka"))

  idx <- sapply(paleo$depth, function(d) which.min(abs(bath_df1$depth - d)))
  paleo$distance.from.coast <- bath_df1$distance.from.coast[idx]

  # Find where the transect enters or leaves a marine park
  parks <- st_read(parks_file, quiet = TRUE) %>%
    st_transform(4326) %>%
    st_make_valid()
  pts <- st_as_sf(bath_df1, coords = c("from_longitude", "from_latitude"), crs = 4326)
  inside <- lengths(st_intersects(pts, parks)) > 0
  park_x <- bath_df1$distance.from.coast[which(diff(inside) != 0)]

  borders <- data.frame(x = park_x,
                        y = rep(0, length(park_x)),
                        yend = rep(min(bath_df1$depth), length(park_x)))

  if (nrow(borders) == 0) message("No marine park border found along this transect")

  ggplot() +
    geom_rect(aes(xmin = bath_df1$distance.from.coast, xmax = 9, ymin = -Inf, ymax = 0),
              fill = "#12a5db", alpha = 0.5) +
    # Red line: end of state waters
    annotate("segment", x = -5.556, xend = -5.556, y = 0,
             yend = min(bath_df1$depth), colour = "red") +
    # Blue line: marine park border (before the ribbon so it sits behind)
    geom_segment(data = borders, aes(x = x, xend = x, y = y, yend = yend),
                 colour = "#b9e6fb") +
    geom_line(data = bath_df1, aes(y = depth, x = distance.from.coast)) +
    geom_ribbon(data = bath_df1, aes(ymin = -Inf, ymax = depth, x = distance.from.coast),
                fill = "tan") +
    theme_classic() +
    scale_x_continuous(expand = c(0, 0), limits = range(bath_df1$distance.from.coast)) +
    ylim(min(bath_df1$depth), max(bath_df1$depth) + 10) +
    labs(x = "Distance from coast (km)", y = "Elevation (m)") +
    geom_segment(data = paleo, aes(x = distance.from.coast,
                                   xend = distance.from.coast + segment_offset,
                                   y = depth, yend = depth),
                 linetype = 2, alpha = 0.5) +
    geom_text(data = paleo, aes(x = distance.from.coast + label_offset, y = depth,
                                label = label), size = 3) +
    annotate("text", x = crosssection_labels$x, y = crosssection_labels$y,
             label = crosssection_labels$label)
}
