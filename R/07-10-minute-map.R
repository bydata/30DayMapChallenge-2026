library(tidyverse)
library(sf)
library(giscoR)
library(here)

source(here("R", "00-basemap.R"))

df <- read_tsv(
  here("data", "placenames", "DE.txt"),
  col_names = c(
                     "geonameid",
                     "name",
                     "asciiname",
                     "alternatenames",
                     "latitude",
                     "longitude",
                     "feature_class",
                     "feature_code",
                     "country_code",
                     "cc2",
                     "admin1_code",
                     "admin2_code",
                     "admin3_code",
                     "admin4_code",
                     "population",
                     "elevation",
                     "dem",
                     "timezone",
                     "modification_date"
                   ))


str_right <- function(x, n) {
  str_sub(x, start = str_length(x) - n + 1)
}


df_prep <- df |> 
  select(
    name, feature_class, longitude, latitude,
    matches("admin[1-4]_code")
  ) |> 
  filter(feature_class == "P") |> 
  rowwise() |> 
  mutate(
    wordends = list(map(2:7, function(x) str_right(name, x)))
  ) |> 
  ungroup() |> 
  unnest_wider(col = wordends, names_sep = "_") |> 
  st_as_sf(coords = c("longitude", "latitude"), crs = "EPSG:4326")



# Basemap
shp <- gisco_get_countries(country = "Germany", epsg = "4326")

p <- ggplot() +
  ggfx::with_shadow(
    geom_sf(
      data = shp,
      size = 0.2, fill = "grey12"),
    x_offset = 8, y_offset = 8, colour = "grey12"
  ) +
  geom_sf(
    data = shp,
    fill = "white", col = NA, alpha = 1
  ) +
  annotate(
    "point", x = 6.95, y = 50.9, fill = "#A07EE5",
    size = 5, shape = 21, col = "black"
  ) +
  annotate(
    "text", x = 7.15, y = 50.9, 
    label = "Cologne", col = "#A07EE5",
    family = "Instrument Sans SemiBold", hjust = 0,
    size = 5
  ) +
  geom_sf(
    data = filter(df_prep, wordends_3 == "nich"),
    size = 2, alpha = 0.8, shape = 21, fill = "#2A9D8F", col = "black", stroke = 0.2
  ) +
  labs(
    title = "Lövenich, Merzenich, Sevenich",
    subtitle = "Places with names ending in
    <b style='color:#2A9D8F'>\"-nich\"</b> are mostly found around 
    <b style='color:#A07EE5'>Cologne</b>",
    caption = "**Data:** GeoNames.org; GISCO"
  ) +
  koelnmap_theme() +
  theme(
    plot.background = element_rect(fill = "#EFEFEF"),
    plot.caption = element_textbox(margin = margin(t = -20, b = 20))
  )
koelnmap_save(p, here("plots", "07-10-minute-map.png"), pal = list(bg = "#EFEFEF"))

