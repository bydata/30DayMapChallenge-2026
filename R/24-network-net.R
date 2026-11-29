library(tidyverse)
library(sf)
library(ggtext)
library(here)
library(tidygraph)
library(giscoR)
library(ggraph)
library(ggpattern)
library(marquee)


source(here("R", "00-basemap.R"))
source(here("R", "24-network-data.R"))


## Net commuters per place (out minus in)
places <- places_in_radius |>
  st_drop_geometry() |>
  left_join(select(commuters_out, code, n_out = n), by = "code") |>
  left_join(select(commuters_in, code, n_in = n), by = "code") |>
  filter(!is.na(n_out) | !is.na(n_in)) |>
  mutate(net_commute = replace_na(n_out, 0) - replace_na(n_in, 0))


## Create graph (nodes keyed by municipality code, names only for labels)
nodes <- places |>
  select(name = code, label = name, long, lat, net_commute) |>
  add_row(
    name = "Köln",
    label = "Köln",
    long = st_coordinates(cgn_pt)[, "X"],
    lat = st_coordinates(cgn_pt)[, "Y"]
  )

edges <- places |>
  transmute(from = "Köln", to = code, value = net_commute)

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
    background    = "#977e97",
    color         = "white",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 3
  ) |>
  modify_style("neg",
    background    = "#69bf13",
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
    aes(shape = ifelse(abs(net_commute) >= 1500, 16, 21)),
    col = "grey20", size = 3, fill = "grey97") +
  geom_node_text(
    aes(
      label = ifelse(abs(net_commute) >= 1500, str_wrap(label, 10), ""),
      col = factor(sign(net_commute))
    ),
    family = "Instrument Sans SemiBold",
    lineheight = 0.85,
    max.overlaps = 30, repel = TRUE, seed = 1,
    size = 4, segment.size = 0.1,
    bg.color = "white", bg.r = 0.15) +
  scale_edge_width(
    range = c(0.25, 5),
    breaks = c(500, 2500, 5000, 7500, 10000),
    labels = scales::label_number(big.mark = ",")
  ) +
  scale_edge_alpha(
    range = c(0.4, 0.9), guide = "none") +
  scale_color_manual(
    values = c("1" = colorspace::darken("#977e97", 0.3), "-1" = "grey50")) +
  scale_edge_color_manual(values = c("1" = "#977e97", "-1" = "#69bf13")) +
  scale_size(range = c(0.25, 7), guide = "none") +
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
    caption = "***Note:** Places with less than 1,500 net absolute commuters not labelled.*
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
