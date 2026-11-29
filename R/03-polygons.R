library(tidyverse)
library(ggtext)
library(sf)
library(here)
library(osmdata)
library(ggpattern)
library(magick)
library(tools)

source(here("R", "00-basemap.R"))

target_crs <- 25832
cgn_polygon <- getbb("Cologne, Germany", format_out = "sf_polygon")
st_crs(cgn_polygon) <- "EPSG:4326"
cgn_polygon <- st_transform(cgn_polygon, crs = target_crs)

df_clubs <- read_csv(here("data", "koeln_vereine_2026_27.csv"))

# Club icons
#' Download manually from these URLs:
#' https://image.fupa.net/club/zUDOHF7xApbtPSkSpqypUZEZjaPjlhrh9TgUdi6L/200x200.png
#' https://de.wikipedia.org/wiki/SpVg_Porz#/media/Datei:SpVg._Porz_Logo.png 
#' https://de.wikipedia.org/wiki/SC_Blau-Wei%C3%9F_06_K%C3%B6ln#/media/Datei:SC_Blau-Wei%C3%9F-06_Koeln_Logo_neu.png 
#' https://de.wikipedia.org/wiki/SV_Deutz_05#/media/Datei:Logo_Deutz_05.svg
#' https://de.wikipedia.org/wiki/FC_Pesch#/media/Datei:FC_Pesch_Logo.svg
#' https://de.wikipedia.org/wiki/1._FC_K%C3%B6ln#/media/Datei:1._FC_Koeln_Logo_2014%E2%80%93.svg (CC BY-SA 4.0)
#' https://de.wikipedia.org/wiki/Viktoria_K%C3%B6ln#/media/Datei:FC_Viktoria_K%C3%B6ln_1904_Logo.svg
#' https://de.wikipedia.org/wiki/SC_Fortuna_K%C3%B6ln#/media/Datei:SC_Fortuna_Koeln_Logo_2013%E2%80%932019,_2026%E2%80%93.svg

club_icons <- c(
  "1. FC Köln" = "1fckoeln.svg",
  "SC Borussia Lindenthal-Hohenlind" = "borussia-lindenthal-h.png",
  "FC Pesch" = "fc-pesch.svg", 
  "SpVg Porz" = "spvg-porz.png",
  "SC Blau-Weiß 06 Köln" = "blau-weiss-koeln.png", 
  "SV Deutz 05" = "deutz-05.svg",
  "SC Fortuna Köln" = "fortuna-koeln.svg",
  "FC Viktoria Köln" = "viktoria-koeln.svg"
)


df_clubs_prep <- df_clubs |> 
  st_as_sf(coords = c("lon", "lat"), crs = "EPSG:4326") |> 
  st_transform(crs = target_crs) |> 
  # remove Fortuna Köln and FC II (same club)
  filter(!verein %in% c("1. FC Köln II", "SC Fortuna Köln II")) |> 
  mutate(
    icon = here("media", "club-icons", club_icons[verein]),
    verein = ifelse(
      verein == "SC Borussia Lindenthal-Hohenlind",
      "SC Borussia Lindenthal-\nHohenlind", verein)
  )


# Prepare logos
prep_logo <- function(path, bg = "white", width = 1500) {
  img <- if (tools::file_ext(path) == "svg") {
    image_read_svg(path, width = width)   
  } else {
    image_read(path)
  }
  img <- img |>
    image_trim() |>                      
    image_background(bg, flatten = TRUE) 
  out <- file.path(tempdir(), paste0(tools::file_path_sans_ext(basename(path)), ".png"))
  image_write(img, out, format = "png")
  out
}

# Add prepared logos' paths to the df
df_clubs_prep <- df_clubs_prep |>
  mutate(logo = map_chr(icon, prep_logo))


## VORONOI MIT ATTRIBUTEN ======================================================

cells <- df_clubs_prep |>
  st_union() |>
  st_voronoi() |>
  st_collection_extract()
cells <- cells[unlist(st_intersects(df_clubs_prep, cells))]

voronoi_sf <- st_sf(
  st_drop_geometry(df_clubs_prep),
  geometry = cells
) |>
  st_intersection(st_geometry(cgn_polygon))


# Plot
p <- 
  voronoi_sf |> 
  ggplot() +
  geom_sf_pattern(
    aes(pattern_filename = verein),
    pattern         = "image",
    pattern_type    = "expand",
    pattern_gravity = "center",
    pattern_res     = 300,
    fill = NA, colour = NA,
    size = 0.5, stroke = 0.5, linewidth = 0.5 
  ) + 
  scale_pattern_filename_manual(
    values = setNames(voronoi_sf$icon, voronoi_sf$verein)
  ) +
  geom_sf(fill = NA, colour = "grey18", linewidth = 1.2) +
  guides(
    pattern_filename = guide_legend(ncol = 2, override.aes = list(size = 0.5))
  ) +
  labs(
    title = "Football clubs in Cologne",
    subtitle = "Nearest (semi)-professional football teams' grounds to every point in Cologne.
    Clubs from the 1st to the 6th division of German association football.",
    caption = "**Source:** OpenStreetMap. **Visualization:** Ansgar Wolsing.<br>
    **Images credits:** Wikipedia, the respective clubs",
    pattern_filename = NULL
  ) +
  koelnmap_theme() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.48, 0.91),
    legend.text = element_text(size = 9.25),
    legend.key.spacing.x = unit(3, "mm"),
    legend.key.spacing.y = unit(1, "mm")
  )
koelnmap_save(p, here("plots", "03-polygons.png"))
