library(tidyverse)
library(ggtext)
library(sf)
library(here)

source(here("R", "00-basemap.R"))

crs <- 25832

zip_path <- "data/Stadtteil.zip"
if (!file.exists(zip_path)) {
  dir.create("data", showWarnings = FALSE)
  download.file(
    "https://www.offenedaten-koeln.de/sites/default/files/uploaded_resources/Stadtteil.zip",
    zip_path, mode = "wb"
  )
}

districts <- st_read(paste0("/vsizip/", zip_path), quiet = TRUE) |>
  transmute(
    id   = row_number(),
    name,
    # Boroughs 7–9 (Porz, Kalk, Mülheim) and Deutz lie on the right bank
    bank = if_else(
      as.integer(nummer) %/% 100 %in% 7:9 | str_detect(name, "^Deutz"),
      "right", "left"
    )
  ) |>
  st_transform(crs) |>
  st_make_valid()


# --- 2. Nodes: one point per district ------------------------------------------
nodes <- districts |>
  st_point_on_surface() |>
  mutate(x = st_coordinates(geometry)[, 1],
         y = st_coordinates(geometry)[, 2]) |>
  st_drop_geometry()


# --- 3. Land edges: shared border line (not just a point), same bank -----------
nb <- st_relate(districts, pattern = "F***1****")

edges_land <- tibble(from = rep(seq_along(nb), lengths(nb)), to = unlist(nb)) |>
  filter(from < to, districts$bank[from] == districts$bank[to]) |>
  mutate(type = "land")


# --- 4. Bridge edges -------------------------------------------------------------
# District borders run along the river center line, so a bridge segment
# touching districts on both banks crosses the Rhine.

bridges <- koelnmap_load_osm("lines", "bridge='yes'") |>
  filter(if_any(any_of(c("highway", "railway")), \(x) !is.na(x))) |>
  st_transform(crs)

bridge_hits <- bridges |> 
  transmute(
    osm_id,
    # Prefer bridge:name (e.g. A4 -> "Rodenkirchener Brücke")
    bridge = coalesce(
      str_match(other_tags, '"bridge:name"=>"([^"]+)"')[, 2], name, "unnamed"
    )
  ) |>
  st_transform(crs) |>
  st_join(districts |> select(district = id, bank), left = FALSE) |>
  st_drop_geometry() |>
  filter(n_distinct(bank) == 2, .by = osm_id)

edges_bridge <- inner_join(
  bridge_hits |> filter(bank == "left")  |> select(osm_id, bridge, from = district),
  bridge_hits |> filter(bank == "right") |> select(osm_id, to = district),
  by = "osm_id", relationship = "many-to-many"
) |>
  summarise(
    bridges   = str_c(sort(unique(bridge)), collapse = " · "),
    n_bridges = n_distinct(bridge),
    .by = c(from, to)
  ) |>
  mutate(type = "bridge")

n_bridges_total <- length(setdiff(bridge_hits$bridge, "unnamed"))


# --- 5. Edges with coordinates, node degree --------------------------------------
edges <- bind_rows(edges_land, edges_bridge) |>
  left_join(nodes |> select(from = id, x, y), by = "from") |>
  left_join(nodes |> select(to = id, xend = x, yend = y), by = "to")

degree <- edges |>
  pivot_longer(c(from, to), values_to = "id") |>
  count(id, name = "degree")

nodes <- nodes |>
  left_join(degree, by = "id") |>
  mutate(highlight = degree >= 8)

top_nodes <- nodes |>
  filter(highlight) |>
  arrange(desc(degree)) |>
  mutate(label = as.character(as.roman(row_number())))

nodes |>
  arrange(degree) |> 
  head(10)


# --- 6. Rhine --------------------------------------------------------------------
# The border between left- and right-bank Cologne is the river center line.
# Keep the water polygons touching it (buffer absorbs small geometry gaps).
rhine_center <- st_intersection(
  districts |> filter(bank == "left")  |> st_union() |> st_buffer(10),
  districts |> filter(bank == "right") |> st_union() |> st_buffer(10)
)

rhine <- koelnmap_layer("water", koelnmap_extent()) |>
  st_transform(crs) |>
  st_make_valid() |>
  st_filter(rhine_center) |>
  st_union() |>
  st_intersection(st_union(districts))


# --- 7. Map ----------------------------------------------------------------------
color_bridge <- "#C8102E"
legend_x     <- st_bbox(districts)[["xmin"]] - 4000

p <- ggplot() +
  geom_sf(data = districts, fill = "grey92", color = "white", linewidth = 0.4) +
  geom_sf(data = rhine, fill = "#BFD9EA") +
  geom_segment(
    data = filter(edges, type == "land"),
    aes(x, y, xend = xend, yend = yend),
    color = "grey45", linewidth = 0.35
  ) +
  geom_segment(
    data = filter(edges, type == "bridge"),
    aes(x, y, xend = xend, yend = yend, linewidth = n_bridges),
    color = color_bridge, lineend = "round"
  ) +
  geom_point(
    data = nodes,
    aes(
      x, y, size = degree, 
      stroke = if_else(highlight, 1.25, 0.5)
    ),
    shape = 21, fill = "white", color = "grey15"
  ) +
  geom_text(
    data = top_nodes,
    aes(x, y, label = label),
    color = "grey20", hjust = 0.5,
    family = "Instrument Sans SemiBold", 
    size = 2.75
  ) +
  # Custom legend for the highlighted districts
  annotate(
    "text", x = legend_x, y = max(top_nodes$y) + 1200,
    label = "Most neighbors",
    family = "Instrument Sans SemiBold", col = "grey40", size = 4.5,
    hjust = 0
  ) +
  geom_richtext(
    data = top_nodes,
    aes(x = legend_x,
        y = y + if_else(name == "Neustadt/Nord", 200, 0),
        label = sprintf("**%s** %s (%d)", label, name, degree)),
    hjust = 0, family = "Instrument Sans", size = 3.25,
    fill = NA, label.size = 0, label.padding = unit(0, "mm")
  ) +
  scale_linewidth(range = c(0.9, 2.2), guide = "none") +
  scale_size_area(name = "Number of neighbors",
                  max_size = 7, breaks = seq(2, 10, 2)) +
  coord_sf(clip = "off", expand = FALSE) +
  guides(size = guide_legend(title.position = "top")) +
  labs(
    title = "86 districts as a network",
    subtitle = sprintf(
      "Districts of Cologne which share a border are connected.
      The size of each district bubble is proportional to the number of its neighboring districts.
      Across the Rhine there are %d connections thanks to %d bridges.", 
      nrow(edges_bridge), n_bridges_total
    ),
    caption  = "**Source:** Offene Daten Köln (dl-de/zero-2.0), © OpenStreetMap contributors (ODbL)"
  ) +
  koelnmap_theme() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0, 0.1),
    legend.direction = "horizontal",
    plot.caption = element_textbox(margin = margin(t = 28, b = 0))
  )
koelnmap_save(p, here("plots", "13-interactions.png"))


# Check 9 connections over only 6 bridges
bridges_rhine <- bridges |> 
  st_intersection(st_geometry(districts)) |> 
  st_filter(rhine, .predicate = st_intersects)

ggplot() +
  geom_sf(data = districts, fill = "grey92", color = "grey14", linewidth = 0.2) +
  geom_sf(data = rhine, fill = koelnmap_pal$water) +
  geom_sf(data = bridges_rhine, col = "red") +
  koelnmap_theme()
