library(tidyverse)
library(sf)
library(ggtext)
library(here)
library(tidygeocoder)

source(here("R", "00-basemap.R"))

Sys.setlocale("LC_TIME", "en_US.UTF-8")

data_path <- here("data", "geschwindigkeitsueberwachung-koeln")


# ---- Violations --------------------------------------------------------------

cols <- c("jahr", "monat", "vorfallsdatum", "vorfallsuhrzeit", "kennz",
          "geschwindigkeit", "ueberschreitung", "fahrzeugart", "dienststelle", "standort")

# Latin-1, the header is repeated for every month, and each month ends
# with a "(n Zeile(n) betroffen)" footer
df <- read_delim(
  file.path(data_path, "Geschwindigkeitsueberwachung_Koeln_Gesamt_2025.csv"),
  delim = ";", col_names = cols, skip = 1,
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "latin1")
)

# Records without a plate lack the kennz field, so the remaining fields
# are shifted one column to the left
shifted <- str_detect(coalesce(df$kennz, ""), "^\\d+$") & is.na(df$standort)
df[shifted, cols[6:10]] <- df[shifted, cols[5:9]]
df$kennz[shifted] <- NA

df <- df |>
  filter(!is.na(standort)) |>
  distinct() |>
  mutate(
    standort = str_remove(standort, "^0+"),
    date = dmy(vorfallsdatum),
    time = hms::as_hms(strptime(vorfallsuhrzeit, "%H%M%S")),
    plate = str_remove(kennz, "-$"),
    across(c(geschwindigkeit, ueberschreitung), as.integer),
    # ueberschreitung is net of the measurement tolerance
    # (3 km/h up to 100 km/h, 3 % above), so the limit can be derived
    tolerance = if_else(geschwindigkeit <= 100, 3, ceiling(0.03 * geschwindigkeit)),
    limit = geschwindigkeit - ueberschreitung - tolerance
  ) |>
  # a few records have no (numeric) measured speed, so no limit can be derived
  filter(!is.na(geschwindigkeit))


# ---- Locations ---------------------------------------------------------------

# Site codes are only unique per dienststelle, so dienststelle is derived
# from the file name (sloc-11 holds the A1 bridge sites of S-01).
# No header; columns: code, ?, limit car, limit truck, Stadtteil, street, direction
location_files <- list.files(data_path, pattern = "^sloc.*\\.csv$", full.names = TRUE)

df_locations <- map_dfr(location_files, \(f) {
  read_delim(f, delim = ";", col_names = FALSE,
             col_types = cols(.default = col_character()),
             locale = locale(encoding = "latin1"), trim_ws = TRUE) |>
    mutate(file = basename(f))
}) |>
  transmute(
    standort = str_remove(X1, "^0+"),
    limit_pkw = as.integer(X3),
    stadtteil = str_remove(X5, "^[A-Z0-9]{2,4} +"),
    strasse = X6,
    richtung = X7,
    dienststelle = toupper(str_replace(str_extract(file, "^sloc-\\d+"), "sloc", "s")) |>
      recode("S-11" = "S-01")
  ) |>
  distinct(dienststelle, standort, .keep_all = TRUE)

n_before <- nrow(df)
df <- left_join(df, df_locations, by = join_by(dienststelle, standort))


# ---- Site coordinates --------------------------------------------------------

#' Most site descriptions ("Höhe ...", lamp post numbers "Lat.") don't geocode
#' reliably. Overrides were derived from OSM geometry (data/raw geofabrik gpkg)
#' and checked visually. Lamp post numbers are not in OSM, so those sites are
#' put at the junction with the street named as direction of travel.
#' 
#' Must be updated if the selected violations change

site_overrides <- tribble(
  ~dienststelle, ~standort, ~lon, ~lat, ~label,
  # Raderthalgürtel Lat. 28, towards Vorgebirgstraße
  "S-01", "35",   6.945568, 50.904500, "Raderthalgürtel",
  # B 55a, nearest point to Frankfurter Straße (exit), towards Olpe
  "S-01", "15",   7.019875, 50.948770, "B 55a, exit Frankfurter Straße",
  # Aachener Straße 285-327, nearest point to the centroid of these addresses
  "S-02", "551",  6.909277, 50.937070, "Aachener Straße",
  # Sachsenring 33-41, nearest point to the centroid of these addresses
  "S-02", "1972", 6.954094, 50.923020, "Sachsenring",
  # Vitalisstraße Lat. 46-62, towards Girlitzweg
  "S-02", "2307", 6.887870, 50.948950, "Vitalisstraße",
  # Alfred-Schütte-Allee Lat. 76-86, towards Am Schnellert
  "S-02", "2344", 6.978337, 50.918520, "Alfred-Schütte-Allee",
  # Äußere Kanalstraße Lat. 142-150, towards Escher Straße
  "S-02", "2236", 6.922243, 50.973070, "Äußere Kanalstraße",
  # Auenweg 173
  "S-01", "63",   6.982752, 50.950600, "Auenweg",
  # Thuleweg opposite no. 42
  "S-02", "227",  7.043352, 50.982200, "Thuleweg",
  # Severinsbrücke, midpoint of the carriageway towards Deutz
  "S-01", "11",   6.967894, 50.930720, "Severinsbrücke",
  # Pipinstraße opp. lamp posts 10-12, middle of the carriageway towards Deutzer Brücke
  "S-02", "2084", 6.958713, 50.935240, "Pipinstraße",
  # Boltensternstraße 25-95, nearest point to the centroid of these addresses
  "S-02", "2223", 6.980021, 50.966000, "Boltensternstraße"
)

# Fallback for sites without override: Nominatim, cached
filepath_geocoded <- here("data", "28-senses-feeling-geocoded.rds")

site_coordinates <- function(sites) {
  to_geocode <- anti_join(sites, site_overrides, by = join_by(dienststelle, standort))
  geocoded <- tibble(dienststelle = character(), standort = character(),
                     lon = double(), lat = double(), label = character())
  if (nrow(to_geocode) > 0) {
    cached <- if (file.exists(filepath_geocoded)) read_rds(filepath_geocoded) else geocoded
    new <- anti_join(to_geocode, cached, by = join_by(dienststelle, standort))
    if (nrow(new) > 0) {
      new_geo <- new |>
        mutate(query = paste0(
          str_remove(strasse, "(Höhe|ggü\\.|Haus|Nr\\.|Lat\\.)\\s*"), ", Köln")) |>
        geocode(address = query, method = "osm", lat = lat, long = lon) |>
        mutate(label = coalesce(str_extract(strasse, "^[^,0-9]+") |> str_squish(), stadtteil))
      cached <- bind_rows(cached, new_geo)
      write_rds(cached, filepath_geocoded)
    }
    geocoded <- semi_join(cached, to_geocode, by = join_by(dienststelle, standort))
  }
  bind_rows(site_overrides, select(geocoded, dienststelle, standort, lon, lat, label))
}


# ---- Top violations ----------------------------------------------------------

top_violations <- function(data, n = 6) {
  top <- data |>
    slice_max(ueberschreitung, n = n, with_ties = FALSE) |>
    mutate(rank = row_number())
  coords <- site_coordinates(distinct(top, dienststelle, standort, stadtteil, strasse))
  top <- inner_join(top, coords, by = join_by(dienststelle, standort))
  stopifnot(nrow(top) == n)
  top
}


# ---- Basemap layers per site -------------------------------------------------

radius <- 200
pal <- koelnmap_pal_grey
col_buildings <- "#D6D6D6"
col_streets <- "#EAEAEA"
col_water <- "#E6EBEF"
col_accent <- "#E05A00"

street_halfwidth <- c(motorway = 9, primary = 6, secondary = 4, fine = 2)

# Shift all geometries to local coordinates centred on the camera site
# so that the panels can share one coordinate system in facet_wrap
site_layers <- function(top) {
  pts <- top |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    st_transform(crs)

  layers <- map(seq_len(nrow(pts)), \(i) {
    pt <- st_geometry(pts)[i]
    xy <- st_coordinates(pt)[1, ]
    circle <- st_buffer(pt, radius, nQuadSegs = 90)
    ext <- st_sf(geometry = circle)

    shift <- function(x) {
      if (nrow(x) == 0) return(NULL)
      g <- st_set_crs(st_geometry(x) - xy, crs)
      st_sf(rank = rep(pts$rank[i], length(g)), geometry = g)
    }

    street_lines <- koelnmap_layer("streets", st_buffer(ext, 20))
    streets <- street_lines |>
      st_buffer(dist = street_halfwidth[street_lines$class], endCapStyle = "FLAT") |>
      st_union() |>
      st_intersection(circle) |>
      st_sf(geometry = _)

    list(
      circle    = shift(ext),
      buildings = shift(koelnmap_layer("buildings", ext) |> select()),
      streets   = shift(streets),
      water     = shift(koelnmap_layer("water", ext) |> select()),
      rail      = shift(koelnmap_layer("rail", ext) |> select())
    )
  })

  layer_names <- c("circle", "buildings", "streets", "water", "rail")
  map(set_names(layer_names), \(name) map(layers, name) |> compact() |> bind_rows())
}


# ---- Labels ------------------------------------------------------------------

landkreise <- tribble(
  ~plate, ~landkreis,
  "BM", "Rhein-Erft-Kreis",
  "D",  "Düsseldorf",
  "E",  "Essen",
  "GL", "Rheinisch-Bergischer Kreis",
  "GM", "Oberbergischer Kreis",
  "HH", "Hamburg",
  "K",  "Köln",
  "M",  "München",
  "SU", "Rhein-Sieg-Kreis",
  "WI", "Wiesbaden"
)

panel_labels <- function(top) {
  top |>
    left_join(landkreise, by = join_by(plate)) |>
    mutate(
      landkreis = coalesce(landkreis, "unknown district"),
      plate = coalesce(plate, "?"),
      label = sprintf(
        paste0(
          "<span style='font-size:17pt;font-family:\"Instrument Sans SemiBold\";color:%s'>+%d km/h</span><br>",
          "<span style='font-size:8.5pt'>%d km/h in a %d km/h zone</span><br>",
          "<span style='font-size:8.5pt;color:%s'>%s, %s</span><br>",
          "<span style='font-size:8.5pt;color:%s'>",
          "<span style='font-family:\"Instrument Sans SemiBold\"'>%s</span> (%s)</span><br>",
          "<span style='font-size:8.5pt;color:%s'>%s</span>"
        ),
        col_accent, ueberschreitung,
        geschwindigkeit, limit,
        pal$ink2, format(date, "%a, %d %b %Y"), format(as.POSIXct(time), "%H:%M"),
        pal$ink2, plate, landkreis,
        pal$ink2, label
      )
    )
}


# ---- Plot --------------------------------------------------------------------

plot_caption <- paste0(
  "*Circles show 200 m around the camera site (locations derived from the ",
  "site descriptions, approximate). Speed above the limit after deducting ",
  "the measurement tolerance; limit derived from measured speed. ",
  "District from the number plate prefix.*<br><br>",
  "**Data:** Stadt Köln, Geschwindigkeitsüberwachung 2025 (Offene Daten Köln).<br>",
  osm_attribution
)

plot_speeding <- function(top, title, subtitle, caption = plot_caption) {
  lyr <- site_layers(top)
  df_labels <- panel_labels(top)

  ggplot() +
    geom_sf(data = lyr$circle, fill = pal$land, col = NA) +
    geom_sf(data = lyr$water, fill = col_water, col = NA) +
    geom_sf(data = lyr$streets, fill = col_streets, col = NA) +
    geom_sf(data = lyr$buildings, fill = col_buildings, col = NA) +
    geom_sf(data = lyr$rail, col = "#C8C8C8", linewidth = 0.25) +
    geom_sf(data = lyr$circle, fill = NA, col = pal$outline, linewidth = 0.3) +
    annotate(
      "point",
      x = 0, y = 0,
      size = 7, alpha = 0.18,
      col = col_accent 
    ) +
    annotate(
      "point",
      x = 0, y = 0,
      size = 2.5,
      col = col_accent 
    ) +
    geom_richtext(
      data = df_labels,
      aes(-radius, -radius - 20, label = label),
      hjust = 0, vjust = 1, family = font, col = pal$ink, size = 3.4,
      lineheight = 1.25, fill = NA, label.size = 0, label.padding = unit(0, "pt")) +
    scale_colour_identity() +
    coord_sf(
      xlim = c(-radius - 5, radius + 5), ylim = c(-radius - 230, radius + 5),
      expand = FALSE, datum = NA, crs = crs, default_crs = crs) +
    facet_wrap(vars(rank), ncol = 3) +
    labs(title = title, subtitle = subtitle, caption = caption) +
    koelnmap_theme(pal = pal) +
    theme(
      strip.text = element_blank(),
      panel.spacing.x = unit(32, "pt"),
      panel.spacing.y = unit(8, "pt"),
      plot.subtitle = element_textbox(
        margin = margin(t = 4, b = 24)
      ),
      plot.caption = element_textbox(
        margin = margin(t = 4, b = 14)
      ),
      plot.margin = margin_auto(t = 12, b = 12, l = 2, r = 2),
    )
}

df_top_inner_day <- df |>
  filter(time >= hms::hms(hours = 6) & time <= hms::hms(hours = 20)) |> 
  filter(limit_pkw <= 60, limit <= 60) |>
  top_violations() |>
  mutate(accent = FALSE)


p_inner_day <- plot_speeding(
  df_top_inner_day,
  title = "How does that make you feel?",
  subtitle = "The 6 biggest speeding violations at Cologne's camera sites
    inside built-up areas (limits up to 60 km/h) from 6 am to 8 pm in 2025.
    At these speeds, a collision with a pedestrian or cyclist
    would almost certainly be fatal."
)
koelnmap_save(p_inner_day, "plots/28-senses-feeling.png", pal = pal)
