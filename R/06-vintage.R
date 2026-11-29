library(tidyverse)
library(sf)
library(ggtext)
library(here)

source(here("R", "00-basemap.R"))

crs_utm <- 25832
ext <- koelnmap_extent("cathedral", r = 1500)

walls_where <- "barrier='city_wall' OR historic='citywalls'"
walls_lines <- koelnmap_load_osm("lines", walls_where)
walls_multipolygons <- koelnmap_load_osm("multipolygons", walls_where)
walls_lines_filtered <- st_filter(walls_lines, ext)
walls_multipolygons_filtered <- st_filter(walls_multipolygons, ext) |> 
  filter(str_detect(other_tags, "\"historic:civilization\"=>\"ancient_roman\""))

vintage_pal <- modifyList(
  koelnmap_pal_grey, 
  list(
    land = "#d4c9b1"
  )
)

p_cathedral_grey <- koelnmap_basemap("cathedral", r = 1500, pal = vintage_pal)

# Determine area within the Roman walls
coords <- rbind(
  st_coordinates(
    st_transform(st_geometry(walls_lines_filtered), crs_utm)
  )[, c("X", "Y")],
  st_coordinates(
    st_transform(st_geometry(walls_multipolygons_filtered), crs_utm)
  )[, c("X", "Y")]
)

# Add a point to cover the estimated area
extra <- st_sfc(
  st_point(c(6.9596, 50.9415)),
  crs = 4326
) |>
  st_transform(25832) |>
  st_coordinates()

coords_all <- rbind(coords, extra[, c("X", "Y")])

pts <- coords_all |>
  unique() |>
  st_multipoint() |>
  st_sfc(crs = 25832)

area_roman <- st_convex_hull(pts)
st_area(area_roman)

col_label <- "Remains of the\nRoman Wall"

p_cathedral_grey + 
  geom_sf(
    data = walls_lines_filtered, 
    aes(col = col_label),
    linewidth = 1, key_glyph = "path"
  ) +
  geom_sf(
    data = walls_multipolygons_filtered,
    aes(col = col_label),
    linewidth = 1, key_glyph = "path"
  ) +
  geom_sf(
    data = area_roman,
    aes(fill = "Ancient core are\nof CCAA"),
    col = NA, alpha = 0.1, linewidth = 0.05) +
  scale_color_manual(values = c("#98292A")) +
  scale_fill_manual(values = "#98292A") +
  guides(
    color = guide_legend(override.aes = list("linewidth" = 1.5))
  ) +
  labs(
    title = "The city wall of Colonia Claudia Ara Agrippinensium",
    subtitle = "Shortly after becoming a Roman colony, 
    Colonia Claudia Ara Agrippinensium (CCAA), the Romans began building the almost
    4 km long and 8 m city wall. It covered an area of approx. 97 hectares.
    Nearly 700 meters have been preserved in present-day Cologne.",
    caption = "**Source:** OpenStreetMap contributors",
    col = NULL, fill = NULL
  ) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0, 0.95),
    legend.spacing.x = unit(8, "mm"),
    legend.spacing.y = unit(8, "mm"),
    legend.margin = margin(t = 6, b = -20),
    legend.box = "vertical",
    plot.title = element_markdown(size = 20),
    plot.caption = element_textbox(margin = margin(t = -22))
  )
koelnmap_save(last_plot(), here("plots", "06-vintage.png"))
