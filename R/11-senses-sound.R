library(sf)
library(tidyverse)
library(ggtext)
library(here)
library(marquee)
library(grid)
library(ggpattern)

source(here("R", "00-basemap.R"))

crs <- 25832
radius <- 750

wfs_url <- "https://geoportal.stadt-koeln.de/wss/service/vz_musik_wfs/guest"
wfs_dsn <- paste0("WFS:", wfs_url)

# Verfügbare Layer (FeatureTypes) anzeigen
wfs_layers <- st_layers(wfs_dsn)
wfs_layers

# Load shape of banned zone
music_banned_zone <- st_read(
  wfs_dsn,
  layer = "ms:verbotszonestrassenmusik_flaeche"
) |>
  st_transform(crs)

outside_altstadt <- st_difference(
  st_geometry(circle),
  st_geometry(music_banned_zone)
)

# Load allowed places
music_allowed_places <- st_read(
  wfs_dsn,
  layer = "ms:verbotszonestrassenmalerei_punkte"
) |>
  st_transform(crs)


# Basemap (streets)
p_cathedral_grey <- koelnmap_basemap(
  "cathedral", r = radius, 
  pal = koelnmap_pal_grey
)

# Buildings
circle <- koelnmap_extent("cathedral", radius)
circle_wkt <- st_as_text(st_geometry(circle))
buildings_raw <- st_read(koelnmap_cache, "buildings", wkt_filter = circle_wkt)
parts_raw     <- st_read(koelnmap_cache, "building_parts", wkt_filter = circle_wkt)

buildings <- bind_rows(
  buildings_raw |> mutate(kind = "building"),
  parts_raw     |> mutate(kind = "building:part")
)
buildings_clipped <- st_intersection(buildings, circle)


p <- p_cathedral_grey +
  geom_sf(
    data = buildings_clipped, fill = "grey70"
  ) + 
  geom_sf(
    data = outside_altstadt,
    fill = koelnmap_pal$cat[1], alpha = 0.2
  ) +
  geom_sf(
    data = buildings_clipped, fill = "grey70"
  ) + 
  geom_sf_pattern(
    data = music_banned_zone,
    pattern         = "stripe",
    fill            = "grey84",
    pattern_fill    = alpha(koelnmap_pal$cat[2], 0.5),
    pattern_colour  = NA,
    pattern_angle   = 45,
    pattern_density = 0.5,
    pattern_spacing = 0.02,
    colour          = koelnmap_pal$cat[2],
    linewidth       = 0.6,
    alpha = 0.4
  ) +
  geom_sf(
    data = music_allowed_places,
    col = koelnmap_pal$cat[1], fill = NA, shape = 21, size = 5
  ) +
  geom_sf(
    data = music_allowed_places,
    col = koelnmap_pal$cat[1], size = 3
  ) +
  labs(
    title = "Music in the streets of Cologne",
    subtitle = "Street music is permitted within the city limits of Cologne - 
      subject to certain conditions. 
      In the area around the cathedral and the Old Town, however,
      street music is permitted only at designated locations.",
    caption = "**Source:** Stadtordnung Stadt Köln"
  ) +
  theme(
    plot.caption = element_textbox(margin = margin(t = 0, b = 0))
  )

ragg::agg_png(here("plots", "11-senses-sound.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal_grey$bg)
  p

  # Labels
  st <- classic_style(
    body_font = "Instrument Sans",
    base_size = 18
  ) |>
  modify_style("yes",
    background    = koelnmap_pal$cat[1],
    color         = "white",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 3
  ) |>
  modify_style("no",
    background    = koelnmap_pal$cat[2],
    color         = "black",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 3
  )

  labels <- c(
    "Where busking is\n{.yes allowed}",
    "... and where it {.no isn't}"
  )
  grid.draw(
    marquee_grob(
      labels[1], st,
      x = 0.02, y = 0.78
    )
  )
  grid.draw(
    marquee_grob(
      labels[2], st,
      x = 0.65, y = 0.11
    )
  )

  # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2)
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal_grey)
dev.off()
