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


## Base layers
nodes_all <- places_in_radius |>
  st_drop_geometry()

nrw <- giscoR::gisco_get_nuts(country = "DE", nuts_level = 3, resolution = "01") |>
  st_transform(crs)

bbox <- st_bbox(c(xmin = min(nodes_all$long, na.rm = TRUE) - 5000,
                  xmax = max(nodes_all$long, na.rm = TRUE) + 5000,
                  ymin = min(nodes_all$lat, na.rm = TRUE) - 5000,
                  ymax = max(nodes_all$lat, na.rm = TRUE) + 5000),
                crs = st_crs(crs))

nrw_crop <- nrw |> st_crop(bbox)
koeln_shape <- nrw |> filter(NUTS_ID == "DEA23")

# Common scale limits so line widths are comparable across both maps
share_limits <- c(0, max(commuters_in$share, commuters_out$share, na.rm = TRUE))


## Map function
# direction: "in" (commuting to Cologne) or "out" (commuting from Cologne)
plot_shares <- function(df_shares, direction = c("in", "out"),
                        colour, title, subtitle, legend_title,
                        label_threshold = 1) {
  direction <- match.arg(direction)

  # Nodes keyed by municipality code, names only for labels
  nodes <- nodes_all |>
    inner_join(
      df_shares |> filter(!is.na(share)) |> select(code, share),
      by = "code"
    ) |>
    select(name = code, label = name, long, lat, share) |>
    add_row(
      name = "Köln",
      label = "Köln",
      long = st_coordinates(cgn_pt)[, "X"],
      lat = st_coordinates(cgn_pt)[, "Y"]
    )

  edges <- nodes |>
    filter(name != "Köln") |>
    transmute(
      from = if (direction == "in") name else "Köln",
      to = if (direction == "in") "Köln" else name,
      share
    )

  graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

  ggraph(graph, layout = "manual", x = long, y = lat) +
    geom_sf(
      data = nrw_crop,
      inherit.aes = FALSE, fill = "grey98", colour = "grey20", linetype = "dotted") +
    geom_edge_arc(
      aes(edge_width = share, edge_alpha = share),
      edge_colour = colour,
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
      aes(shape = ifelse(!is.na(share) & share >= label_threshold, 16, 21)),
      col = "grey20", size = 3, fill = "grey97") +
    geom_node_text(
      aes(label = ifelse(!is.na(share) & share >= label_threshold, str_wrap(label, 10), "")),
      col = colorspace::darken(colour, 0.3),
      family = "Instrument Sans SemiBold",
      lineheight = 0.85,
      max.overlaps = 30, repel = TRUE, seed = 1,
      size = 4, segment.size = 0.1,
      bg.color = "white", bg.r = 0.15) +
    scale_edge_width(
      range = c(0.25, 6),
      limits = share_limits,
      breaks = c(0.5, 1, 2.5, 5, 10),
      labels = scales::label_percent(scale = 1, accuracy = 0.1, decimal.mark = ".")) +
    scale_edge_alpha(range = c(0.4, 0.9), limits = share_limits, guide = "none") +
    scale_shape_identity() +
    guides(shape = "none") +
    labs(
      title = title,
      subtitle = subtitle,
      caption = sprintf(
        "***Note:** Places with a share below %s%% not labelled.
        Municipalities within a 40 km radius of Cologne.*
        <br>
        **Source:** Regionaldatenbank Deutschland.
        Pendlerrechnung der Länder (2024)", label_threshold),
      edge_width = legend_title
    ) +
    koelnmap_theme() +
    theme(
      plot.subtitle = element_marquee(
        width = 1,
        margin = margin(t = 6, b = 12)
      ),
      plot.caption = element_textbox(margin = margin(t = 0, b = 20)),
      legend.key.width = unit(10, "mm")
    )
}


# Commuting to Cologne
p_in <- plot_shares(
  commuters_in, direction = "in",
  colour = "#69bf13",
  title = "Where Cologne's in-commuters come from",
  subtitle = "Share of all commuters **to Cologne**, by place of residence",
  legend_title = "Share of all in-commuters"
)
koelnmap_save(p_in, here("plots", "24-network-shares-in.png"))

# Commuting from Cologne
p_out <- plot_shares(
  commuters_out, direction = "out",
  colour = "#977e97",
  title = "Where Cologne's out-commuters go",
  subtitle = "Share of all commuters **from Cologne**, by place of work",
  legend_title = "Share of all out-commuters"
)
koelnmap_save(p_out, here("plots", "24-network-shares-out.png"))
