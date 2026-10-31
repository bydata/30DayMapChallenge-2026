library(tidyverse)
library(ggtext)
library(sf)
library(ggimage)
library(here)

source(here("R", "00-basemap.R"))

wfs_url <- "https://geoportal.stadt-koeln.de/wss/service/trinkwasserbrunnen_wfs/guest"
wfs_dsn <- paste0("WFS:", wfs_url)

# Verfügbare Layer (FeatureTypes) anzeigen
wfs_layers <- st_layers(wfs_dsn)
print(wfs_layers)
layer <- wfs_layers$name[1]
wfs_layers$crs[1]

df <- read_sf(wfs_dsn, layer = layer)
st_crs(df)

st_coordinates(df$msGeometry)[, "X"]

# How many by RheinEnergie?
n_fountains_rheinenergie <- sum(df$copyright == "RheinEnergie AG", na.rm = TRUE)
n_fountains_municipality <- nrow(df) - n_fountains_rheinenergie

waterdrop_svg_path <- here("media", "waterdrop.svg")
fountain_img_path <- here("media", "trinkwasserbrunnen-edited.png")

crs <- 25832
bbox <- st_transform(frame_bbox, crs)

p_city <- koelnmap_basemap("city")

p <- p_city +
  geom_image(
    data = df,
    aes(
      x = st_coordinates(msGeometry)[, "X"],
      y = st_coordinates(msGeometry)[, "Y"],
      image = waterdrop_svg_path
    ),
    size = 0.02
  ) +
  geom_image(
    aes(
      x = bbox$xmax - 7000,
      y = bbox$ymax - 6000,
      image = fountain_img_path
    ),
    size = 0.175
  ) +
  coord_sf(clip = "off") +
  labs(
    title = "Public drinking fountains in Cologne",
    subtitle = sprintf(
      "There are <b style='color: #154d95'>%d public drinking fountains</b> in Cologne, 
        %d operated by the city administration and %d by the local energy provider RheinEnergie AG.", 
      nrow(df), n_fountains_municipality, n_fountains_rheinenergie),
    caption = paste("**Source:** Stadt Köln. **Image:** RheinEnergie AG.",
    osm_attribution, sep = "<br>")
  )
koelnmap_save(p, here("plots", "01-points.png"))
