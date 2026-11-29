library(tidyverse)
library(sf)
library(ggtext)
library(here)

source(here("R", "00-basemap.R"))

url_btw25 <- "https://www.stadt-koeln.de/wahlen/bundestagswahl/02-2025/05315000/daten/opendata/Open-Data-05315000-Wahl-zum-Deutschen-Bundestag-Stadtteil.csv"
df_btw25_raw <- read_csv2(url_btw25)

# Structure

url_structure <- "https://www.offenedaten-koeln.de/sites/default/files/uploaded_resources/GeoPackageRBS_0.zip"
data_path <- here("data", "raumbezugssystem")
local_filepath_structure_zip <- here(data_path, "GeoPackageRBS_0.zip")
local_filepath_structure_extracted <- here(data_path, "GeoPackageRBS_0")

if(!file.exists(local_filepath_structure_zip)) {
  download.file(url_structure, local_filepath_structure_zip)
  unzip(local_filepath_structure_zip, exdir = local_filepath_structure_extracted)
}

filepath_rbs <- here(data_path, "GeoPackageRBS_0", "RBS.gpkg")
st_layers(filepath_rbs)
df_rbs <- st_read(filepath_rbs, layer = "Stadtteil")

ggplot(df_rbs) +
  geom_sf()


# Prepare election data
#' F : Gültige Zweitstimmen
#' D1 / F1 : Sozialdemokratische Partei Deutschlands
#' D2 / F2 : Christlich Demokratische Union Deutschlands
#' D3 / F3 : BÜNDNIS 90/DIE GRÜNEN
#' D4 / F4 : Freie Demokratische Partei
#' D5 / F5 : Alternative für Deutschland
#' D6 / F6 : Die Linke

colnames(df_btw25_raw)


# Parties colors
party_pal <- c(
  "SPD" = "#E3000F",
  "CDU" = "#000000",
  "Grüne" = "#1AA037",
  "AfD" = "#0489DB",
  "Linke" = "#BD4459",
  "FDP" = "#FFEF00"
  )


df_prep <- df_btw25_raw |> 
  select(gebiet_name = `gebiet-name`, gueltige_zweitstimmen = F, matches("^F[1-6]$")) |> 
  pivot_longer(cols = F1:F6, names_to = "partei", values_to = "zweitstimmen") |> 
  mutate(
    partei = case_match(
      partei,
      "F1" ~ "SPD",
      "F2" ~ "CDU",
      "F3" ~ "Grüne",
      "F4" ~ "FDP",
      "F5" ~ "AfD",
      "F6" ~ "Linke"
    ),
    partei = fct_inorder(partei),
    anteil = zweitstimmen / gueltige_zweitstimmen
  ) |> 
  inner_join(
    select(
      df_rbs,
      name,
      geometry = Shape
    ), 
    join_by(gebiet_name == name)) |> 
  st_as_sf()

df_prep |> 
  ggplot(aes(fill = partei)) +
  geom_sf(
    aes(alpha = anteil),
    col = "grey10"
  ) +
  scale_alpha_continuous(
    labels = scales::label_percent(),
    range = c(0.05, 1)) +
  scale_fill_manual(values = party_pal) +
  facet_wrap(vars(partei), ncol = 3) +
  guides(
    fill = "none") +
  labs(
    title = "How the 86 districts of Cologne voted<br>in the 2025 Federal Election",
    subtitle = "Voters in central districts vote more
    Green and more Left compared to the rest of the city, CDU and AfD perform
    relatively worse there. And then there is one outlier with regards to CDU and FDP vote shares.",
    caption = "**Source:** Stadt Köln, German Federal Election 2025",
    alpha = "Second vote share (%)"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(
      width = 1, margin = margin(t = 8)
    ),
    legend.margin = margin(t = 8, b = 6),
    panel.background = element_rect(fill = "#F5F5F5")
  )
koelnmap_save(
  last_plot(), here("plots", "04-clusters.png"))


## Deviation from overall results
df_gesamt_zweitstimmen <- df_prep |> 
  st_drop_geometry() |> 
  group_by(partei) |> 
  summarize(
    zweitstimmenanteil_gesamt = sum(zweitstimmen) / sum(gueltige_zweitstimmen))

sum(df_gesamt_zweitstimmen$zweitstimmenanteil_gesamt)

df_prep |> 
  inner_join(df_gesamt_zweitstimmen, join_by(partei)) |> 
  mutate(
    abw = anteil - zweitstimmenanteil_gesamt,
    abw_rel = abw / zweitstimmenanteil_gesamt
  ) |> 
  ggplot(aes(fill = abw)) +
  # ggplot(aes(fill = abw_rel)) +
  geom_sf() +
  scale_fill_distiller(
    palette = "RdYlGn", direction = 1,
    labels = scales::label_percent(suffix = "", style_positive = "plus")) +
  # scale_fill_gradient2(midpoint = 0) +
  facet_wrap(vars(partei), ncol = 3) +
  guides(
    fill = guide_colorbar(title.position = "top")
  ) +
  labs(
    title = "How the 86 districts of Cologne voted<br>in the 2025 Federal Election",
    subtitle = "Voters in central districts vote more
    Green and more Left compared to the rest of the city, CDU and AfD perform
    relatively worse there. And then there is one outlier with regards to CDU and FDP vote shares.",
    caption = "**Source:** Stadt Köln, German Federal Election 2025",
    fill = "Deviation from the overall second vote share in Cologne (%-points)"
  ) +
  koelnmap_theme() +
  theme(
    plot.caption = element_textbox(
      width = 1, margin = margin(t = 8)
    ),
    legend.margin = margin(t = 8, b = 6),
    legend.key.width = unit(15, "mm"),
    legend.key.height = unit(3, "mm"),
    panel.background = element_rect(fill = "#F5F5F5")
  )
koelnmap_save(
  last_plot(), here("plots", "04-clusters-deviations.png"))
