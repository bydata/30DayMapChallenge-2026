library(tidyverse)
library(sf)
library(ggtext)
library(here)


#' Source: Stadt Köln
#' https://geoportal.stadt-koeln.de/wss/service/hitze_wfs/guest?REQUEST=GetCapabilities&SERVICE=WFS&VERSION=1.3.0
#' 
#' https://www.dwd.de/DE/klimaumwelt/klimaforschung/klimawirk/stadtpl/stadtklimaprojekte/projekt_koeln_leverkusen/koeln_leverkusen_node.html


source(here("R", "00-basemap.R"))

wfs_url <- "https://geoportal.stadt-koeln.de/wss/service/hitze_wfs/guest"
wfs_dsn <- paste0("WFS:", wfs_url)

# Verfügbare Layer (FeatureTypes) anzeigen
wfs_layers <- st_layers(wfs_dsn)
wfs_layers
layer <- wfs_layers$name[2]
wfs_layers$crs[2]

df <- read_sf(wfs_dsn, layer = layer)
st_crs(df)
colnames(df)
glimpse(df)
unique(df$Hitzeklasse)

# Translations of classes
classes <- c(
  "Important heat\nvulnerability area", "Heat vulnerability area",
  "Buffer zone",
  "Cooling area", "Important cooling area"
)
df <- df |> 
  mutate(
    heat_class = factor(Hitzeklasse, labels = classes)
  )

# Color palette
cat_pal <- c("#B2182B", "#EF8A62", "#F2E8C4", "#91C483", "#2E7D4F")

p <- ggplot(df) +
  geom_sf(
    aes(fill = heat_class),
    alpha = 0.8
  ) +
  # scale_fill_manual(values = cat_pal) +
  scale_fill_brewer(type = "div") +
  guides(
    fill = guide_legend(ncol = 1)
  ) +
  labs(
    title = "Cooling the Concrete",
    subtitle = "Projected heat stress for the near future (2031-2060) in Cologne on a 100-meter grid",
    caption = "**Source:** Stadt Köln, Deutscher Wetterdienst: 
      Urban Climate Projections for Cologne and Leverkusen, MUKLIMO_3",
    fill = "Heat vulnerability class"
  ) +
  koelnmap_theme() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0, 0.15),
    legend.key.spacing.y = unit(2, "mm"),
    plot.caption = element_textbox(
      margin = margin(t = 0, b = 16)
    )
  )
koelnmap_save(p, here("plots", "08-utopia.png"))
