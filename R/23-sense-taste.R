library(tidyverse)
library(sf)
library(osrm)
library(terra)
library(ggtext)
library(here)

source(here("R", "00-basemap.R"))


# ---- Settings ---------------------------------------------------------------

r <- 8000
dest_buffer <- 5000
cellsize <- 200

ext <- koelnmap_extent("cathedral", r = r)
dest_area <- st_buffer(ext, dest_buffer)


# ---- Döner places from OSM --------------------------------------------------

osm_gpkg <- here("data", "raw", "geofabrik_koeln-regbez-latest.gpkg")

doner_filter <- paste(
  "cuisine LIKE '%kebab%' OR cuisine LIKE '%doner%' OR cuisine LIKE '%döner%'",
  "OR lower(name) LIKE '%döner%' OR lower(name) LIKE '%doner%'",
  "OR lower(name) LIKE '%kebab%' OR lower(name) LIKE '%kebap%'"
)
doner <- st_read(osm_gpkg, query = paste("SELECT * FROM points WHERE", doner_filter)) |>
  st_transform(crs) |>
  st_filter(dest_area) |>
  filter(is.na(amenity) | amenity %in% c("fast_food", "restaurant", "cafe"))
doner_ext <- st_filter(doner, ext)
nrow(doner)
nrow(doner_ext)


# ---- Grid of origins --------------------------------------------------------

grid_area <- st_buffer(ext, cellsize)
grid_points <- st_make_grid(grid_area, cellsize = cellsize, what = "centers") |>
  st_sf(geometry = _) |>
  st_filter(grid_area)
nrow(grid_points)


# ---- Bike travel times to the nearest döner place ----------------------------

path_durations <- here("data", sprintf(
  "23-time-to-doner-bike-dom%gkm-buf%gkm.rds", r / 1000, dest_buffer / 1000))

if (!file.exists(path_durations)) {
  src <- st_transform(grid_points, 4326)
  dst <- st_transform(doner, 4326)
  chunks <- split(seq_len(nrow(src)), ceiling(seq_len(nrow(src)) / 50))

  durations <- map(chunks, function(idx) {
    Sys.sleep(1)
    tbl <- osrmTable(
      src = src[idx, ], dst = dst,
      osrm.server = "https://routing.openstreetmap.de/",
      osrm.profile = "bike"
    )
    apply(tbl$durations, 1, min, na.rm = TRUE)
  }, .progress = TRUE)
  write_rds(durations, path_durations)
} else {
  durations <- read_rds(path_durations)
}
grid_points$duration <- unlist(durations)
in_ext <- lengths(st_intersects(grid_points, ext)) > 0
summary(grid_points$duration[in_ext])


# ---- Raster and smoothing ---------------------------------------------------

raster_template <- rast(
  ext(st_bbox(grid_area)) + cellsize,
  resolution = cellsize,
  crs = st_crs(crs)$wkt
)
rst <- rasterize(vect(grid_points), raster_template, field = "duration", fun = min)
rst_smoothed <- focal(rst, w = 3, fun = mean, na.rm = TRUE, na.policy = "omit")
rst_masked <- mask(rst_smoothed, vect(st_buffer(ext, cellsize)))
df_raster <- as.data.frame(rst_masked, xy = TRUE, na.rm = TRUE) |>
  rename(duration = 3)

isochrone_breaks <- c(0, 2, 3, 5, 10, Inf)
isochrone_labels <- c("< 2", "2-3", "3-5", "5-10", "> 10")
isochrone_colors <- c("#611F53", "#AC185A", "#E83F3F", "#F6A882", "#FADFCF")


# ---- Buildings (texture) and water ------------------------------------------

buildings <- koelnmap_layer("buildings", ext, clip = FALSE)
building_pts <- st_point_on_surface(st_geometry(buildings))
keep <- lengths(st_intersects(building_pts, ext)) > 0
buildings <- buildings[keep, ]
buildings$duration <- extract(rst_smoothed, vect(building_pts[keep]))[, 2]
nrow(buildings)
sum(is.na(buildings$duration))

water <- koelnmap_layer("water", ext)

share_5min <- mean(buildings$duration < 5, na.rm = TRUE)


# ---- Map --------------------------------------------------------------------

window <- st_bbox(st_buffer(ext, 20))
outside_mask <- st_difference(st_as_sfc(st_bbox(st_buffer(ext, 500))), st_geometry(ext))

p <- ggplot() +
  geom_contour_filled(
    data = df_raster,
    aes(x, y, z = duration, fill = after_stat(level)),
    breaks = isochrone_breaks, alpha = 0.8
  ) +
  geom_sf(data = buildings, fill = "white", col = NA, alpha = 0.35) +
  geom_sf(data = water, fill = koelnmap_pal$water, col = NA) +
  # hide contour spill beyond the circle
  geom_sf(data = outside_mask, fill = koelnmap_pal$bg, col = NA) +
  geom_sf(data = ext, fill = NA, col = koelnmap_pal$outline, linewidth = 0.25) +
  geom_sf(
    data = doner_ext,
    # use shape aes for legend entry
    aes(shape = "\U2190 Kebap place"),
    size = 1.6, stroke = 0.3,
    fill = "white", col = koelnmap_pal$ink
  ) +
  coord_sf(expand = FALSE) +
  scale_fill_manual(values = isochrone_colors, labels = isochrone_labels, drop = FALSE) +
  scale_shape_manual(values = c(21)) +
  guides(
    fill = guide_legend(
      title.position = "top", nrow = 1,
      override.aes = list(col = "grey20", linewidth = 0.1), 
      order = 1
    ),
    shape = guide_legend(
      override.aes = list("size" = 3.5), order = 2)
  ) +
  labs(
    title = "How far is the next Döner Kebap?",
    subtitle = sprintf(
      "Cycling time to the nearest of %d döner and
      kebab places within %d km of Cologne Cathedral.
      From %.0f%% of the buildings, a döner is less than 5 minutes away.",
      nrow(doner_ext), r / 1000, 100 * share_5min
    ),
    caption = paste(
      sprintf(
        "**Source:** OpenStreetMap contributors
        (places tagged cuisine=kebab or with döner/kebab in the name;
        places up to %d km beyond the circle considered).
        Routing: OSRM.",
        dest_buffer / 1000
      )
    ),
    fill = "Minutes by bike to the nearest döner",
    shape = NULL
  ) +
  koelnmap_theme() +
  theme(
    plot.subtitle = element_textbox(
      margin = margin(t = 6, b = 30)),
    plot.caption = element_textbox(
      margin = margin(t = 0, b = 20)),
    legend.key.width = unit(1.4, "lines"),
    legend.key.height = unit(0.7, "lines"),
    legend.box = "horizontal",
  )
koelnmap_save(p, here("plots", "23-senses-taste.png"))
