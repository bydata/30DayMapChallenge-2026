library(tidyverse)
library(ggtext)
library(sf)
library(here)

source(here("R", "00-basemap.R"))

#' Source:
#' Baumkataster, Stadt Köln
#' https://www.offenedaten-koeln.de/dataset/baumkataster-koeln-fortlaufend-aktualisiert
wfs_url <- "https://geoportal.stadt-koeln.de/wss/service/baumkataster_extern_wfs/guest"
wfs_dsn <- paste0("WFS:", wfs_url)
wfs_layers <- st_layers(wfs_dsn)
wfs_layers
layer <- wfs_layers$name[1]
wfs_layers$crs[1]

df <- read_sf(wfs_dsn, layer = layer)
crs <- st_crs(df)
glimpse(df)


# By species
unique(df$Botanischer_Name)
df |> 
  st_drop_geometry() |> 
  count(Botanischer_Name, Deutscher_Name, sort = TRUE)


# Add family information
df_tree_families <- read_csv(here("data", "tree-registry", "tree-registry-species-family.csv"))
df_tree_families |> 
  distinct(family_english)

df_prep <- df |> 
  mutate(
    Botanischer_Name = str_squish(Botanischer_Name),
    crown_diameter_m = as.numeric(`Kronendurchmesser_-_m`)
  ) |> 
  left_join(df_tree_families, by = join_by(Botanischer_Name == Botanischer_Name))|> 
  mutate(family_english = fct_infreq(family_english))

nrow(df) == nrow(df_prep)



# Map ----------------------------------------

koelnmap_pal$bg <- "#fffdf7"
koelnmap_pal$land <- koelnmap_pal$bg

p <- df_prep |> 
  ggplot() +
  geom_sf(
    size = 0.3, stroke = 0,
    col = "darkgreen", alpha = 0.8) +
  labs(
    title = "The trees of Cologne",
    subtitle = "Trees located on public streets and on developed municipal properties, 
    managed and maintained by the City of Cologne.
    Therefore, it does not cover the city's entire tree population.",
    caption = "**Source:** Stadt Köln, Tree Registry (2025)"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(
      margin = margin(t = 0, b = 20)
    )
  )
koelnmap_save(
  p, here("plots", "14-borgesian-map.png"), 
  pal = koelnmap_pal)


# Facets by family
df_prep |> 
  filter(is.na(Botanischer_Name)) |> 
  nrow()

df_prep |> 
  st_drop_geometry() |> 
  count(family, sort = TRUE)

df_topn_families <- df_prep |> 
  st_drop_geometry() |> 
  count(family_english, sort = TRUE) |> 
  slice_max(order_by = n, n = 6)


p_facet <- df_prep |> 
  ggplot() +
  geom_sf(size = 0.1, stroke = 0, col = "grey84", alpha = 0.6) +
  geom_sf(
    data = ~filter(., family_english %in% df_topn_families$family_english) |> 
      mutate(family2 = family_english),
    size = 0.3, stroke = 0,
    alpha = 0.8, col = "#118a49",
    show.legend = FALSE
  ) +
  facet_wrap(vars(family2)) +
  labs(
    title = "The trees of Cologne",
    subtitle = sprintf("Every single one of the %s trees located on public streets 
    and on developed municipal properties, 
    managed and maintained by the City of Cologne.
    Therefore, it does not cover the city's entire tree population.
    Main tree families are highlighted, the other trees are presented in grey.", 
    scales::number(nrow(df_prep), big.mark = ",")),
    caption = "**Source:** Stadt Köln, Tree Registry (2025)"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(
      margin = margin(t = 0, b = 0)
    )
  )
koelnmap_save(
  p_facet, here("plots", "14-borgesian-map-facets.png"), 
  pal = koelnmap_pal)
