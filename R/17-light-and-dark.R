library(tidyverse)
library(sf)
library(ggfx)
library(here)

source(here("R", "00-basemap.R"))

ext <- koelnmap_extent("cathedral", r = 2500)
street_lamps <-  koelnmap_load_osm("points", "highway == 'street_lamp'")
st_crs(street_lamps)
street_lamps_filtered <- st_intersection(street_lamps, st_geometry(ext))

buildings_raw <- st_read(koelnmap_cache, "buildings")
parts_raw     <- st_read(koelnmap_cache, "building_parts")

buildings <- bind_rows(
  buildings_raw |> mutate(kind = "building"),
  parts_raw     |> mutate(kind = "building:part")
)
buildings_filtered <- st_intersection(buildings, st_geometry(ext))
st_crs(buildings) == st_crs(street_lamps)
st_bbox(buildings)
st_bbox(street_lamps)


streets <- koelnmap_load_osm(
    "lines",
    paste("highway IN", koelnmap_sql_in(unlist(koelnmap_street_classes)))
  ) |>
    mutate(class = case_when(
      highway %in% koelnmap_street_classes$motorway  ~ "motorway",
      highway %in% koelnmap_street_classes$primary   ~ "primary",
      highway %in% koelnmap_street_classes$secondary ~ "secondary",
      TRUE                                           ~ "fine"
    ))

streets_filtered <- st_intersection(streets, st_geometry(ext))

streets_lit <- streets_filtered |> 
  mutate(lit = str_detect(other_tags, "\"lit\"=>\"yes\"")) |> 
  filter(lit)


koelnmap_pal$bg = "grey8"
koelnmap_pal$ink = "white"
koelnmap_pal$ink2 = "grey78"


p <- ggplot(street_lamps_filtered) +
  geom_sf(
    data = buildings_filtered,
    fill = "grey20", col = "grey20", linewidth = 1e-4
  ) +
  ggfx::with_outer_glow(
    geom_sf(
      data = streets_lit,
      col = "#fde8bf", linewidth = 0.1),
      colour = alpha("#fde8bf", 0.5),
      sigma = 3, expand = 1
  ) +
  ggfx::with_outer_glow(
    geom_sf(
      col = "#FFD27A", size = 0.15, shape = 16),
      colour = alpha("#FFD27A", 0.5),
      sigma = 5, expand = 3
  ) +
  labs(
    title = "Street Lights of Cologne",
    subtitle = "Individually coded street lamps (highway=street_lamp) in OpenStreetMap 
    and streets which are coded as lit (lit=yes) in a radius of 2.5 km around the city center",
    caption = "**Source:** OpenStreetMap contributors"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(margin = margin(t = 0, b = 0))
  )

ragg::agg_png(here("plots", "17-light-and-dark.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal$bg)
  # Map
  p

  # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2, col = "grey80")
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal)
dev.off()
