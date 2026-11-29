library(tidyverse)
library(sf)
library(ggtext)
library(xml2)
library(here)
library(marquee)

source(here("R", "00-basemap.R"))
crs <- 25832

url <- "https://www.awbkoeln.de/geodaten/toiletten/"
doc <- read_xml(url, encoding = "UTF-8")

records <- xml_children(xml_root(doc))

# 3) Turn each record into a one-row tibble (attributes + child elements)
record_to_row <- function(node) {
  attrs    <- as.list(xml_attrs(node))
  kids     <- xml_children(node)
  children <- set_names(as.list(xml_text(kids, trim = TRUE)), xml_name(kids))
  as_tibble(c(attrs, children))
}

df_toilets <- map_dfr(records, record_to_row) |>
  separate_wider_delim(coordinates, delim = ",", names = c("lat", "long")) |> 
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |> 
  st_transform(crs)

df_toilets <- df_toilets |> 
  mutate(
    accessible = str_detect(infrastructure, "(^1|,1)(,|$)"),
    accessible_label = ifelse(accessible, "Barrier-free", "Not accessible"),
    accessible_label = factor(accessible_label, levels = c("Barrier-free", "Not accessible")),
    paid = str_detect(infrastructure, "(^9|,9)(,|$)"),
    freeofcharge_label = ifelse(!paid, "Free of charge", "Paid"),
    freeofcharge_label = factor(freeofcharge_label, levels = c("Free of charge", "Paid")),
    open24h = str_detect(infrastructure, "(^2|,2)(,|$)"),
    open24h_label = ifelse(open24h, "Open 24h", "Closed overnight"),
    open24h_label = factor(open24h_label, levels = c("Open 24h", "Closed overnight")),
    accessible_freeofcharge_open24h = accessible & !paid & open24h,
    accessible_freeofcharge_open24h_label = ifelse(accessible_freeofcharge_open24h, "Yes", "No"),
    accessible_freeofcharge_open24h_label = factor(accessible_freeofcharge_open24h_label, levels = c("Yes", "No"))
  )

# Erklärung zu infrastucture:
# 1 = Barrierefrei
# 2 = 24 h geöffnet
# 3 = Baby-Wickeltisch
# 4 = Urinal
# 5 = City-Toilette
# 6 = Toilette in öffentlichen Einrichtungen
# 7 = HappyToilet Köln
# 8 = Toilette in Grünanlagen
# 9 = Kostenpflichtig
# 10 = Euro WC-Schlüssel
# 11 = Kostenlos

ext <- koelnmap_extent("cathedral", r = 4000)
p_cathedral <- koelnmap_basemap("cathedral", r = 4000, pal = koelnmap_pal_grey)
df_toilets_filtered <- st_intersection(df_toilets, st_geometry(ext))

count(df_toilets_filtered, open24h_label)
count(df_toilets_filtered, accessible_label)
count(df_toilets_filtered, freeofcharge_label)
count(df_toilets_filtered, accessible_freeofcharge_open24h_label)


# Title style
st_title <- classic_style(
    body_font = "Instrument Sans",
    base_size = 20,
    color = "black"
  ) |>
  modify_style("unpopulated",
    background    = "white",
    color         = "grey95",
    outline = "black",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.15)),
    border = "grey30",
    border_radius = 5,
    border_width = trbl(1),
    border_type = "solid"
  ) |>
  modify_style("open24h",
    background    = alpha(koelnmap_pal$cat[3], 0.5),
    color         = "black",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 5
  )


# Map: Open 24h
p <- p_cathedral + 
  geom_sf(
    data = df_toilets_filtered,
    aes(fill = open24h_label, shape = open24h_label),
    col = "black", stroke = 0.3, size = 3.5
  ) +
  scale_fill_manual(values = c(koelnmap_pal$cat[3], alpha(koelnmap_pal$cat[2], 0.3))) +
  scale_shape_manual(values = c(21, 22)) +
  labs(
    title = "Need a public toilet in Cologne\\\nat a {.open24h late hour}?",
    caption = "**Source:** AWB, Offene Daten Köln",
    fill = "Opening hours", shape = "Opening hours"
  ) +
  koelnmap_theme() +
  theme(
    plot.title = element_marquee(style = st_title, width = 1, size = 22),
    plot.caption = element_textbox(margin = margin(t = 10, b = 0)),
    legend.position = "inside",
    legend.position.inside = c(0, 0.92)
  )
koelnmap_save(p, here("plots", "19-senses-smell-open24h.png"))


# Map: Accessible
p <- p_cathedral + 
  geom_sf(
    data = df_toilets_filtered,
    aes(fill = accessible_label, shape = accessible_label),
    col = "black", stroke = 0.3, size = 3.5
  ) +
  scale_fill_manual(values = c(koelnmap_pal$cat[3], alpha(koelnmap_pal$cat[2], 0.3))) +
  scale_shape_manual(values = c(21, 22)) +
  labs(
    title = "Need a public toilet in Cologne that is\\\n{.open24h barrier-free}?",
    caption = "**Source:** AWB, Offene Daten Köln",
    fill = "Accessibility", shape = "Accessibility"
  ) +
  koelnmap_theme() +
  theme(
    plot.title = element_marquee(style = st_title, width = 1, size = 22),
    plot.caption = element_textbox(margin = margin(t = 10, b = 0)),
    legend.position = "inside",
    legend.position.inside = c(0, 0.92)
  )
koelnmap_save(p, here("plots", "19-senses-smell-accessible.png"))


# Map: Free of Charge
p <- p_cathedral + 
  geom_sf(
    data = df_toilets_filtered,
    aes(fill = freeofcharge_label, shape = freeofcharge_label),
    col = "black", stroke = 0.3, size = 3.5
  ) +
  scale_fill_manual(values = c(koelnmap_pal$cat[3], alpha(koelnmap_pal$cat[2], 0.3))) +
  scale_shape_manual(values = c(21, 22)) +
  labs(
    title = "Need a public toilet in Cologne that is\\\n{.open24h free of charge}?",
    caption = "**Source:** AWB, Offene Daten Köln",
    fill = "Costs", shape = "Costs"
  ) +
  koelnmap_theme() +
  theme(
    plot.title = element_marquee(style = st_title, width = 1, size = 22),
    plot.caption = element_textbox(margin = margin(t = 10, b = 0)),
    legend.position = "inside",
    legend.position.inside = c(0, 0.92)
  )
koelnmap_save(p, here("plots", "19-senses-smell-freeofcharge.png"))


# Map: All
p <- p_cathedral + 
  geom_sf(
    data = df_toilets_filtered,
    aes(fill = accessible_freeofcharge_open24h_label, shape = accessible_freeofcharge_open24h_label),
    col = "black", stroke = 0.3, size = 3.5
  ) +
  scale_fill_manual(values = c(koelnmap_pal$cat[3], alpha(koelnmap_pal$cat[2], 0.3))) +
  scale_shape_manual(values = c(21, 22)) +
  labs(
    title = "Need a public toilet in Cologne that is\\\n{.open24h barrier-free, free of charge, and open 24h}?",
    caption = "**Source:** AWB, Offene Daten Köln",
    fill = "Costs", shape = "Costs"
  ) +
  koelnmap_theme() +
  theme(
    plot.title = element_marquee(style = st_title, width = 1, size = 22),
    plot.caption = element_textbox(margin = margin(t = 10, b = 0)),
    legend.position = "inside",
    legend.position.inside = c(0, 0.92)
  )
koelnmap_save(p, here("plots", "19-senses-smell-accessible_freeofcharge_open24h.png"))
