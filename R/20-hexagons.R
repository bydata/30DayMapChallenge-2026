library(tidyverse)
library(sf)
library(grid)
library(ggtext)
library(here)
# pak::pkg_install("jslth/z22")
library(z22)
library(shadowtext)

#' Source: Zensus 2022, 100 m grid, age in 10-year groups
#' https://www.destatis.de/DE/Themen/Gesellschaft-Umwelt/Bevoelkerung/Zensus2022/_inhalt.html
#' https://github.com/jslth/z22data

source(here("R", "00-basemap.R"))

ext <- koelnmap_extent("city")

# Read the age grid (download the full DE grid only once, keep Cologne only)
filepath_grid <- here("data", "z22-grid-age-long-koeln.rds")
if (!file.exists(filepath_grid)) {
  grid_age <- z22_data("age_long", year = 2022, res = "100m", as = "sf")
  grid_age_koeln <- grid_age |>
    st_filter(st_transform(ext, crs = st_crs(grid_age))) |>
    st_transform(crs = st_crs(ext))
  write_rds(grid_age_koeln, filepath_grid)
  rm(grid_age)
} else {
  grid_age_koeln <- read_rds(filepath_grid)
}

# Grid cell centroids with total population and population under 10
# (cat_1 = under 10; NA = no inhabitants or suppressed for confidentiality)
grid_age_koeln <- grid_age_koeln |>
  mutate(
    total = rowSums(across(cat_1:cat_9), na.rm = TRUE),
    under_10 = replace_na(cat_1, 0)
  ) |>
  select(total, under_10)

# Create a hex grid of Cologne
# (cellsize = distance between opposite sides of a hexagon, in m)
hex_size <- 1000
hex_area_km2 <- sqrt(3) / 2 * hex_size^2 / 1e6
hex_grid <- st_make_grid(
    ext,
    cellsize = hex_size,
    square = FALSE,
    what = "polygons"
  ) |>
  st_as_sf() |>
  st_intersection(ext) |>
  mutate(hex_id = row_number())

# Assign the grid cells to the hexagons and calculate the share of under 10s
# (hexagons with very few inhabitants give unreliable shares)
min_pop <- 500
hex_values <- grid_age_koeln |>
  st_join(hex_grid) |>
  st_drop_geometry() |>
  summarise(
    total = sum(total),
    under_10 = sum(under_10),
    .by = hex_id
  ) |>
  mutate(share = ifelse(total >= min_pop, under_10 / total, NA_real_))

hex_grid <- hex_grid |>
  left_join(hex_values, by = "hex_id")

# Borough (Stadtbezirk) labels at the centroid of each borough
# Source: Stadt Köln, Raumbezugssystem
url_structure <- "https://www.offenedaten-koeln.de/sites/default/files/uploaded_resources/GeoPackageRBS_0.zip"
data_path <- here("data", "raumbezugssystem")
local_filepath_structure_zip <- here(data_path, "GeoPackageRBS_0.zip")
local_filepath_structure_extracted <- here(data_path, "GeoPackageRBS_0")

if(!file.exists(local_filepath_structure_zip)) {
  download.file(url_structure, local_filepath_structure_zip)
  unzip(local_filepath_structure_zip, exdir = local_filepath_structure_extracted)
}

filepath_rbs <- here(data_path, "GeoPackageRBS_0", "RBS.gpkg")
boroughs <- st_read(filepath_rbs, layer = "Stadtbezirk", quiet = TRUE) |>
  st_transform(crs = st_crs(ext)) |>
  select(name)
borough_centroids <- st_coordinates(st_centroid(st_geometry(boroughs)))
borough_labels <- tibble(
  name = boroughs$name,
  x = borough_centroids[, "X"],
  y = borough_centroids[, "Y"]
) |> 
  mutate(
    name = recode_values(
      name,
      "Innenstadt" ~ "Innen-\nstadt",
      "Rodenkirchen" ~ "Roden-\nkirchen",
      default = name
    )
  )

# Legend key in the shape of a hexagon
draw_key_hex <- function(data, params, size) {
  angles <- seq(pi / 6, 2 * pi, by = pi / 3)
  polygonGrob(
    x = 0.5 + 0.45 * cos(angles),
    y = 0.5 + 0.45 * sin(angles),
    gp = gpar(
      fill = alpha(data$fill %||% "grey97", data$alpha),
      col = data$colour %||% NA,
      lwd = (data$linewidth %||% 0.5) * .pt
    )
  )
}

color_na <- "grey97"
label_na <- sprintf("Fewer than %d inhabitants", min_pop)

p <- ggplot(hex_grid) +
  ggfx::with_shadow(
    geom_sf(data = ext),
    colour = "grey10", sigma = 4, x_offset = 3, y_offset = 3) +
  geom_sf(
    aes(fill = share),
    col = koelnmap_pal$bg) +
  # legend entry for empty hexagons
  geom_sf(
    data = filter(hex_grid, is.na(share)),
    aes(linetype = label_na),
    fill = color_na, key_glyph = draw_key_hex
  ) +
  # borough names
  geom_shadowtext(
    data = borough_labels,
    aes(x, y, label = name),
    family = paste(font, "SemiBold"), size = 3.25,
    lineheight = 0.85,
    colour = koelnmap_pal$ink, bg.colour = alpha("white", 0.8), bg.r = 0.15
  ) +
  paletteer::scale_fill_paletteer_c(
    palette =  "grDevices::Purple-Yellow", direction = -1,
    labels = scales::label_percent(), na.value = color_na) +
  scale_linetype_manual(values = "solid", name = NULL) +
  guides(
    fill = guide_colorbar(title.position = "top", order = 1),
    linetype = guide_legend(
      order = 2,
      theme = theme(
        legend.key.width = unit(5, "mm"),
        legend.key.height = unit(5, "mm")
      )
    )
  ) +
  labs(
    title = "Where are the Kids?",
    subtitle = "Share of children under 10 among the population in Cologne",
    caption = sprintf(
      "Each hexagon is %d m wide (about %.2f km<sup>2</sup>)
        and aggregates the 100 m census grid cells within it.
        <br><br>
      **Source:** Destatis, Census 2022",
      hex_size, hex_area_km2
    ),
    fill = "Share of population under 10 (in %)"
  ) +
  koelnmap_theme() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.5, 0.9),
    legend.direction = "horizontal",
    legend.box.just = "bottom",
    legend.key.width = unit(12, "mm"),
    legend.key.height = unit(4, "mm"),
    plot.caption = element_textbox(margin = margin(t = 0, b = 20))
  )
koelnmap_save(p, here("plots", "20-hexagons.png"))


grid_age_koeln |> 
  mutate(share = under_10 / total) |> 
  filter(share < 0.5) |> 
  ggplot() +
  geom_sf(aes(col = share), shape = 15, size = 0.6) +
  scale_color_viridis_c()


grid_age_koeln |> 
  st_drop_geometry() |> 
  mutate(share = under_10 / total) |> 
  arrange(-share)
