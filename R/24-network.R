library(tidyverse)
library(sf)
library(ggtext)
library(here)
library(tidygeocoder)
library(tidygraph)
library(giscoR)
library(ggraph)
library(ggpattern)


source(here("R", "00-basemap.R"))

#' Source: Regionaldatenbank Deutschland
#' Pendlerrechnung der Länder.
#' Stichtag: 30.06.2024
#' Download 19321-Z-21_flat from https://www.regionalstatistik.de/genesis/online/statistic/19321#abreadcrumb

# People commuting out from Cologne
df_out <- read_csv2(
  here("data", "destatis", "19321-Z-21_flat.csv"),
  locale = locale(encoding = "ISO-8859-15", decimal_mark = ","),
  na = c("x", "-", ".", "/")
)

df_out_prep <- df_out |> 
  filter(value_unit == "Anzahl" & !is.na(value) & `3_variable_attribute_label` == "Insgesamt") |> 
  select(from = `1_variable_attribute_label`, to = `2_variable_attribute_label`, value) |> 
  mutate(
    from = str_extract(from, "([^,]+)", group = 1),
    to = str_extract(to, "([^,]+)", group = 1)
  )

# People commuting to Cologne
df_in <- read_csv2(
  here("data", "destatis", "19321-Z-22_flat.csv"),
  locale = locale(encoding = "ISO-8859-15", decimal_mark = ","),
  na = c("x", "-", ".", "/")
)
df_in_prep <- df_in |> 
  filter(value_unit == "Anzahl" & !is.na(value) & `3_variable_attribute_label` == "Insgesamt") |> 
  select(to = `1_variable_attribute_label`, from = `2_variable_attribute_label`, value) |> 
  mutate(
    from = str_extract(from, "([^,]+)", group = 1),
    to = str_extract(to, "([^,]+)", group = 1)
  )


# Geocode municipalities
filepath_geocoded <- here("data", "24-geocoded-municipalities.rds")
if (!file.exists(filepath_geocoded)) {
  df_loc_out <- df_out_prep |> 
  slice_max(order_by = value, n = 100) |> 
  mutate(country = "Germany")

  tictoc::tic()
  df_loc_out_geo <- geocode(df_loc_out, city = to, country = country)
  tictoc::toc()

  df_loc_out_geo_sf <- df_loc_out_geo |> 
    st_as_sf(coords = c("long", "lat"), crs = 4326) |> 
    st_transform(crs = crs)

  write_rds(df_loc_out_geo_sf, filepath_geocoded)
} else {
  df_loc_out_geo_sf <- read_rds(filepath_geocoded)
}

# Select the municipalities x km around Cologne
crs <- 25832
radius <- 40e3
cgn_lonlat <- c(6.95700, 50.94140)
cgn_pt <- st_sfc(st_point(cgn_lonlat), crs = 4326) |> 
  st_transform(crs)
circle <- st_buffer(cgn_pt, radius)

df_loc_out_geo_sf_filtered <- st_filter(df_loc_out_geo_sf, circle)


## Create graph
nodes_to <- df_loc_out_geo_sf_filtered |>
  mutate(
    long = st_coordinates(geometry)[, "X"], 
    lat = st_coordinates(geometry)[, "Y"]
  ) |> 
  rename(name = to) |>
  select(-from) |> 
  st_drop_geometry()
nodes <- nodes_to |> 
  add_row(
    name = "Köln", 
    long = st_coordinates(cgn_pt)[, "X"], 
    lat = st_coordinates(cgn_pt)[, "Y"]
  )

st_crs(nodes)

edges <- df_loc_out_geo_sf_filtered |>
  st_drop_geometry() |>
  select(from, to, value)

graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE) |>
  activate(nodes) |>
  mutate(inflow = centrality_degree(mode = "in", weights = value))

nrw <- giscoR::gisco_get_nuts(country = "DE", nuts_level = 3, resolution = "01") |>
  st_transform(crs)

bbox <- st_bbox(c(xmin = min(nodes$long, na.rm = TRUE) - 5000,
                  xmax = max(nodes$long, na.rm = TRUE) + 5000,
                  ymin = min(nodes$lat, na.rm = TRUE) - 5000,
                  ymax = max(nodes$lat, na.rm = TRUE) + 5000),
                crs = st_crs(crs))

nrw_crop <- nrw |> st_transform(crs) |> st_crop(bbox)
koeln_shape <- nrw |> filter(NUTS_ID == "DEA23")


# Map
ggraph(graph, layout = "manual", x = long, y = lat) +
  geom_sf(
    data = nrw_crop,
    inherit.aes = FALSE, fill = "grey98", colour = "grey20", linetype = "dotted") +
  geom_sf_pattern(data = koeln_shape, inherit.aes = FALSE,
                  fill = NA, colour = "grey50",
                  pattern = "stripe",
                  pattern_colour = "grey70",
                  pattern_fill = "grey60",
                  pattern_angle = 45,
                  pattern_density = 0.1,
                  pattern_spacing = 0.01) +
  geom_edge_arc(
    aes(edge_width = value, edge_alpha = value),
    strength = 0.15, colour = koelnmap_pal$cat[4],
    arrow = arrow(angle = 25, length = unit(2, "mm"), type = "open")
  ) +
  geom_node_point(colour = "grey20") +
  geom_node_text(
    aes(label = str_wrap(name, 10)),
    family = "Instrument Sans SemiBold",
    lineheight = 0.85,
    max.overlaps = 30,
    repel = TRUE, size = 3, segment.size = 0.1,
    bg.color = "white", bg.r = 0.15) +
  scale_edge_width(
    range = c(0.2, 3), trans = "log",
    breaks = c(300, 1000, 3000, 10000, 15000),
    labels = scales::label_number(accuracy = 100, big.mark = ",")) +
  scale_edge_alpha(range = c(0.5, 0.9), guide = "none") +
  scale_size(range = c(1, 5), guide = "none") +
  labs(
    title = "People commuting from Cologne for work",
    subtitle = "",
    caption = "**Source:** Regionaldatenbank Deutschland. 
      Pendlerrechnung der Länder. Stichtag: 30.06.2024",
    edge_width = "Number of people"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(margin = margin(t = -6, b = 10)),
    legend.key.width = unit(10, "mm")
  )
koelnmap_save(last_plot(), here("plots", "24-network.png"))


