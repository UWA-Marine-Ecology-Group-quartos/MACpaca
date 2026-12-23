# Functions
dem_cross_section <- function(xstart, xend, ystart, yend, maxdist) {
  sf_use_s2(TRUE)
  points <- data.frame(x = c(xstart, xend),
                       y = c(ystart, yend), id = 1)

  tran <- sfheaders::sf_linestring(obj = points, x = "x", y = "y",
                                   linestring_id = "id")
  st_crs(tran) <- 4326
  tranv <- vect(tran)

  topo <- rast("data/south-west network/spatial/rasters/AusBathyTopo__Australia__2024_250m_MSL_cog.tif")
  names(topo) <- "depth"
  batht <- terra::extract(topo, tranv, xy = TRUE, ID = FALSE)

  bath_cross <- st_as_sf(x = batht, coords = c("x", "y"), crs = 4326)

  aus <- st_read("data/south-west network/spatial/shapefiles/aus-shapefile-w-investigator-stokes.shp") %>%
    dplyr::filter(FEAT_CODE %in% "mainland") %>%
    st_transform(4326) %>%
    st_union()
  ausout <- st_cast(aus, "MULTILINESTRING")

  coast_pt <- bath_cross$geometry[which.min(st_distance(bath_cross, ausout))]

  bath_cross %>%
    dplyr::mutate(distance.from.coast = as.numeric(st_distance(bath_cross, coast_pt)) / 1000,
                  land = lengths(st_intersects(bath_cross, aus)) > 0,
                  distance.from.coast = ifelse(land, distance.from.coast, -distance.from.coast)) %>%
    bind_cols(st_coordinates(.)) %>%
    dplyr::rename(from_longitude = X, from_latitude = Y) %>%
    st_drop_geometry() %>%
    dplyr::filter(distance.from.coast < maxdist)
}
