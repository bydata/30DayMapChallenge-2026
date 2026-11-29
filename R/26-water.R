library(tidyverse)
library(sf)
library(ggfx)
library(ggtext)
library(here)

source(here("R", "00-basemap.R"))


# ---- Settings ---------------------------------------------------------------

houses <- tribble(
  ~name,                       ~house,        ~col,
  "Duftmuseum im Farina-Haus", "Farina-Haus", "#A5022D",
  "4711-Haus",                 "4711-Haus",   "#03A1AF"
)

# Distances of the scent veil around the buildings (metres)
veil_dist <- c(10, 25, 45, 80)


# ---- Data -------------------------------------------------------------------

koelnmap_ensure_cache()

house_shapes <- read_sf(
  koelnmap_cache,
  query = sprintf("SELECT * FROM buildings WHERE name IN %s",
                  koelnmap_sql_in(houses$name))) |>
  inner_join(houses, by = "name") |>
  st_set_geometry("geometry")

house_centres <- st_point_on_surface(house_shapes)

# Shortest walking route between the two houses
route_file <- here("data", "26-route-foot.rds")
if (!file.exists(route_file)) {
  osrm::osrmRoute(
    src = st_transform(house_centres[house_centres$house == "4711-Haus", ], 4326),
    dst = st_transform(house_centres[house_centres$house == "Farina-Haus", ], 4326),
    overview = "full",
    osrm.server = "https://routing.openstreetmap.de/",
    osrm.profile = "foot"
  ) |>
    write_rds(route_file)
}
route <- read_rds(route_file) |>
  st_transform(crs)
route_m   <- route$distance * 1000
route_min <- route$duration

# Square window around both houses
centre <- st_coordinates(st_centroid(st_union(house_centres)))
half_width <- 390
window <- st_bbox(c(xmin = centre[1] - half_width, xmax = centre[1] + half_width,
                    ymin = centre[2] - half_width, ymax = centre[2] + half_width),
                  crs = st_crs(crs))
window_sf <- st_sf(geometry = st_as_sfc(window))

buildings <- koelnmap_layer("buildings", st_buffer(window_sf, 50))
buildings <- buildings[!buildings$name %in% houses$name | is.na(buildings$name), ]
streets <- koelnmap_layer("streets", st_buffer(window_sf, 50))

# Concentric veils, fading out with distance
veils <- map(veil_dist, function(d) {
  house_shapes |>
    st_buffer(d) |>
    mutate(dist = d)
}) |>
  bind_rows() |>
  arrange(desc(dist))

# Cathedral for orientation
cathedral_xy <- st_sfc(st_point(coords_cathedral), crs = 4326) |>
  st_transform(crs) |>
  st_coordinates()

# Midpoint of the route for the distance label
route_mid <- st_coordinates(st_line_sample(st_geometry(route), sample = 0.5))


# ---- Labels -----------------------------------------------------------------

house_xy <- house_centres |>
  st_coordinates() |>
  as_tibble() |>
  bind_cols(st_drop_geometry(house_centres))

labels <- house_xy |>
  mutate(
    label = case_when(
      house == "Farina-Haus" ~ sprintf(
        "<b style='font-size:15pt;color:%s'>Farina House</b>
        <br>
        Johann Maria Farina has been producing his **Eau de Cologne** here
        since **1709** - the oldest fragrance factory in the world still in
        operation.", col),
      house == "4711-Haus" ~ sprintf(
        "<b style='font-size:15pt; color:%s'>4711 House</b>
        <br>
        Wilhelm Mülhens founded his business in **1792**. In 1881, the product was named
        after the house number the French occupiers gave the building in
        1796.", col)
    ),
    # Offset of the label from the building (metres)
    lx = X + if_else(house == "Farina-Haus", 10, -10),
    ly = Y + if_else(house == "Farina-Haus", -120, 110),
    hjust = if_else(house == "Farina-Haus", 0.6, 0.4),
    vjust = if_else(house == "Farina-Haus", 1, 0)
  )


# ---- Plot -------------------------------------------------------------------


veil_layers <- map(seq_len(nrow(houses)), function(i) {
  h <- houses$house[i]
  with_blur(
    geom_sf(data = filter(veils, house == h),
            fill = houses$col[i], col = NA, alpha = 0.05),
    sigma = 40
  )
})

house_layers <- map(seq_len(nrow(houses)), function(i) {
  h <- houses$house[i]
  with_outer_glow(
    geom_sf(data = filter(house_shapes, house == h),
            fill = houses$col[i], col = "grey20", linewidth = 0.1),
    col = houses$col[i], sigma = 12, expand = 6
  )
})

p <- ggplot() +
  geom_sf(
    data = filter(streets, class == "fine"),
    col = koelnmap_pal$fine, linewidth = 0.6, lineend = "round") +
  geom_sf(
    data = filter(streets, class != "fine"),
    col = koelnmap_pal$secondary, linewidth = 1.2, lineend = "round") +
  geom_sf(
    data = buildings, fill = koelnmap_pal$context, col = koelnmap_pal$land,
    linewidth = 0.15) +
  veil_layers +
  geom_sf(
    data = route, col = koelnmap_pal$ink2, linewidth = 0.5,
    linetype = "22") +
  annotate(
    "label", x = route_mid[1], y = route_mid[2],
    label = sprintf("%d m", round(route_m, -1)),
    family = font, size = 3.75, col = koelnmap_pal$ink2, fill = koelnmap_pal$bg,
    linewidth = 0, label.padding = unit(2, "pt")
  ) +
  house_layers +
  geom_segment(
    data = labels, aes(x = X, y = Y, xend = lx, yend = ly),
    col = koelnmap_pal$ink2, linewidth = 0.25) +
  geom_textbox(
    data = labels,
    aes(x = lx, y = ly, label = label, hjust = hjust, vjust = vjust),
    family = font, size = 3.75, col = koelnmap_pal$ink2, lineheight = 1.2,
    width = unit(2.6, "in"), fill = alpha(koelnmap_pal$bg, 0.9), 
    box.size = 0,
    box.padding = unit(c(5, 6, 5, 6), "pt")
  ) +
  annotate("text", x = cathedral_xy[1], y = cathedral_xy[2],
           label = "Cologne\nCathedral", family = font, 
           fontface = "italic", lineheight = 0.85,
           size = 3.4, col = koelnmap_pal$ink2) +
  coord_sf(expand = FALSE) +
  labs(
    title = "Eau de Cologne",
    subtitle = sprintf(
      "Cologne's most famous water is not drawn from the Rhine.
      Two houses in the old town within walking distance lend their name to Eau de Cologne:
      <span style='color:%s'>**Farina**</span>, the original, and
      <span style='color:%s'>**4711**</span>, its best-known rival.",
      houses$col[1], houses$col[2]),
    caption = "**Source:** © OpenStreetMap contributors"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(margin = margin(t = 8, b = 12))
  )
koelnmap_save(p, here("plots", "26-water.png"))
