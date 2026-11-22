library(tidyverse)
library(sf)
library(ggtext)
library(here)
library(tidygeocoder)
library(tidygraph)
library(giscoR)
library(ggraph)
library(ggpattern)
library(marquee)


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
filepath_geocoded <- here("data", "24-geocoded-municipalities-both-directions.rds")
if (!file.exists(filepath_geocoded)) {
  df_loc_out <- df_out_prep |> 
  slice_max(order_by = value, n = 250) |> 
  mutate(country = "Germany")

  df_loc_in <- df_in_prep |> 
  slice_max(order_by = value, n = 250) |> 
  mutate(country = "Germany")
  
  length(union(df_loc_out$to, df_loc_in$from))

  df_loc_combined <- df_loc_out |> 
    rename(city = to) |> 
    mutate(direction = "out") |> 
    bind_rows(
      df_loc_in |> 
        rename(city = from) |> 
        mutate(direction = "in")
    ) |> 
    select(-c(to, from)) |> 
    pivot_wider(id_cols = c(city, country), names_from = "direction", names_prefix = "n_", values_from = "value") |> 
    mutate(net_commute = replace_na(n_out, 0) - replace_na(n_in, 0))
  
  # Approx. 1 s per query
  tictoc::tic()
  df_loc_combined_geo <- geocode(df_loc_combined, city = city, country = country)
  tictoc::toc()

  df_loc_combined_geo_sf <- df_loc_combined_geo |> 
    filter(!is.na(long)) |> 
    st_as_sf(coords = c("long", "lat"), crs = 4326) |> 
    st_transform(crs = crs)

  write_rds(df_loc_combined_geo_sf, filepath_geocoded)
} else {
  df_loc_combined_geo_sf <- read_rds(filepath_geocoded)
}

# Select the municipalities x km around Cologne
crs <- 25832
radius <- 40e3
cgn_lonlat <- c(6.95700, 50.94140)
cgn_pt <- st_sfc(st_point(cgn_lonlat), crs = 4326) |> 
  st_transform(crs)
circle <- st_buffer(cgn_pt, radius)

df_loc_combined_geo_sf_filtered <- st_filter(df_loc_combined_geo_sf, circle)


## Create graph
nodes <- df_loc_combined_geo_sf_filtered |>
  mutate(
    long = st_coordinates(geometry)[, "X"], 
    lat = st_coordinates(geometry)[, "Y"]
  ) |> 
  rename(name = city) |>
  st_drop_geometry() |> 
  add_row(
    name = "Köln", 
    long = st_coordinates(cgn_pt)[, "X"], 
    lat = st_coordinates(cgn_pt)[, "Y"]
  )

edges <- df_loc_combined_geo_sf_filtered |>
  st_drop_geometry() |>
  mutate(from = "Köln", to = city) |> 
  select(from, to, value = net_commute)

graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

nrw <- giscoR::gisco_get_nuts(country = "DE", nuts_level = 3, resolution = "01") |>
  st_transform(crs)

bbox <- st_bbox(c(xmin = min(nodes$long, na.rm = TRUE) - 5000,
                  xmax = max(nodes$long, na.rm = TRUE) + 5000,
                  ymin = min(nodes$lat, na.rm = TRUE) - 5000,
                  ymax = max(nodes$lat, na.rm = TRUE) + 5000),
                crs = st_crs(crs))

nrw_crop <- nrw |> st_transform(crs) |> st_crop(bbox)
koeln_shape <- nrw |> filter(NUTS_ID == "DEA23")


# Title style
st <- classic_style(
    body_font = "Instrument Sans",
    base_size = 18
  ) |>
  modify_style("pos",
    background    = "#69bf13",
    color         = "white",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 3
  ) |>
  modify_style("neg",
    background    = "#977e97",
    color         = "white",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 3
  )


# Map
p <- ggraph(graph, layout = "manual", x = long, y = lat) +
  geom_sf(
    data = nrw_crop,
    inherit.aes = FALSE, fill = "grey98", colour = "grey20", linetype = "dotted") +
  geom_sf_pattern(
    data = koeln_shape, inherit.aes = FALSE,
    fill = NA, colour = "grey50",
    pattern = "stripe",
    pattern_colour = "grey70",
    pattern_fill = "grey60",
    pattern_angle = 45,
    pattern_density = 0.1,
    pattern_spacing = 0.01
  ) +
  geom_edge_arc(
    aes(
      edge_width = abs(value),
      edge_alpha = abs(value), 
      col = factor(sign(value))
    ),
    strength = 0.2
  ) +
  geom_sf_pattern(
    data = koeln_shape, inherit.aes = FALSE,
    fill = "grey95", colour = "grey50",
    pattern = "stripe",
    pattern_colour = "grey70",
    pattern_fill = "grey60",
    pattern_angle = 45,
    pattern_density = 0.1,
    pattern_spacing = 0.01
  ) +
  geom_node_point(
    aes(shape = ifelse(abs(net_commute) >= 1000, 16, 21)),
    col = "grey20") +
  geom_node_text(
    aes(
      label = ifelse(abs(net_commute) >= 1000, str_wrap(name, 10), ""),
      col = factor(sign(net_commute))
    ),
    family = "Instrument Sans SemiBold",
    lineheight = 0.85,
    max.overlaps = 30, repel = TRUE, seed = 1,
    size = 3, segment.size = 0.1,
    bg.color = "white", bg.r = 0.15) +
  scale_edge_width(
    range = c(0.25, 2.5),
    breaks = c(500, 2500, 5000, 7500, 10000),
    labels = scales::label_number(accuracy = 100, big.mark = ",")) +
  scale_edge_alpha(range = c(0.25, 0.9), guide = "none") +
  scale_color_manual(values = c("1" = "#57a00f", "-1" = "grey50")) +
  scale_edge_color_manual(values = c("1" = "#69bf13", "-1" = "#977e97")) +
  scale_size(range = c(0.25, 5), guide = "none") +
  scale_shape_identity() +
  guides(
    shape = "none",
    edge_color = "none",
    color = "none"
  ) +
  labs(
    title = "Commuting to and from Cologne",
    subtitle = "Düsseldorf and Bonn are the only cities within a 40 km radius to which 
      more people {.pos commute from Cologne} than {.neg the other way round}.",
    caption = "***Note:** Places with less than 1,000 net absolute commuters not labelled.*
      <br>
      **Source:** Regionaldatenbank Deutschland. 
      Pendlerrechnung der Länder (2024)",
    edge_width = "Net number of commuters"
  ) +
  koelnmap_theme() +
  theme(
    plot.subtitle = element_marquee(
      style = st, width = 1,
      margin = margin(t = 6, b = 12)
    ),
    plot.caption = element_textbox(margin = margin(t = 0, b = 20)),
    legend.key.width = unit(10, "mm")
  )
koelnmap_save(p, here("plots", "24-network.png"))
