library(tidyverse)
library(sf)
library(here)

source(here("R", "00-basemap.R"))

bus_tram <- koelnmap_load_osm("multilinestrings", "route IN ('bus', 'trolleybus', 'tram', 'light_rail')")
bus_tram_koeln <- st_intersection(bus_tram, koelnmap_extent("city"))
st_crs(bus_tram) == st_crs(bus_tram_koeln)

bus_tram_koeln |> 
  st_drop_geometry() |> 
count(network, sort = TRUE)

# Exclude Flixbus lines
bus_tram_koeln <- bus_tram_koeln |> 
  filter(!network %in% c("Flixbus", "tourism")) |> 
  mutate(route = str_to_title(route))


p_city_grey <- koelnmap_basemap("city", pal = koelnmap_pal_grey)

p <- p_city_grey +
  geom_sf(
    data = bus_tram_koeln,
    aes(col = route, linewidth = ifelse(route == "Tram", 1.25, 0.5)),
    key_glyph = "path"
  ) +
  scale_color_manual(values = c("Tram" = koelnmap_pal$cat[1], "Bus" = koelnmap_pal$cat[2])) +
  scale_linewidth_identity() +
  guides(
    color = guide_legend(override.aes = list("linewidth" = 1.5))) +
  labs(
    title = "Cologne's Bus and Tram Network",
    subtitle = "The network length is approx. 215 km for trams and 577 km for bus lines.",
    caption = paste(
      "**Note:** Network length within city limits.
      Each route section counted once; for tram lines, parallel tracks for opposite directions merged.",
      "**Source:** © OpenStreetMap contributors"),
    col = NULL
  ) +
  theme(
    legend.text = element_text(size = 14),
    legend.key.width = unit(1, "cm"),
    legend.key.spacing.x = unit(5, "mm"),
    plot.caption = element_textbox(margin = margin(t = -30))
  )
koelnmap_save(p, here("plots", "02-lines.png"))


# Calculate length of the network

bus_tram_koeln |>
  group_by(route) |>
  summarize() |>
  mutate(laenge_km = st_length(geometry)) |> 
  st_drop_geometry()

# Consider different tracks for trams
tram <- bus_tram_koeln |>
  filter(route == "Tram") |>
  st_transform(25832)

basis <- tram |>
  mutate(len = st_length(geometry)) |>
  group_by(ref) |>
  slice_max(len, n = 1, with_ties = FALSE) |>
  ungroup() |>
  st_union()
st_length(basis)

rest <- st_union(tram) |>
  st_difference(st_buffer(basis, 8)) |>
  st_cast("LINESTRING") |>
  st_as_sf() |>
  filter(as.numeric(st_length(x)) > 20)

(st_length(basis) + sum(st_length(rest))) |> units::set_units(km)

bus_tram_koeln |> 
  filter(route == "Bus") |> 
  transmute(ref, length = str_length(geometry)) |> 
  st_drop_geometry() |> 
  arrange(ref)
