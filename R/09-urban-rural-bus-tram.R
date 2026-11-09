library(tidyverse)
library(ggtext)
library(sf)
library(tidytransit)
library(here)

source(here("R", "00-basemap.R"))

#' Source:
#' https://www.vrs.de/fuer-unternehmen/open-data-service

# Read feed and filter to a weekday
filepath_gtfs <- here("data", "gtfs_day.rds")

if (!file.exists(filepath_gtfs)) {
  gtfs <- read_gtfs("https://download.vrs.de/gtfs/google_transit_goR.zip")
  gtfs_day <- filter_feed_by_date(gtfs, "2026-11-09")
  write_rds(gtfs_day, filepath_gtfs)
} else {
  gtfs_day <- read_rds(filepath_gtfs)
}
  
# Count departures 6-22h and exclude last stop of each trip
df_stop_times_day <- gtfs_day$stop_times |>
  semi_join(gtfs_day$trips, by = "trip_id")

df_last_stops <- df_stop_times_day |>
  group_by(trip_id) |>
  slice_max(stop_sequence, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(trip_id, stop_sequence)

df_freq <- df_stop_times_day |>
  anti_join(df_last_stops, by = c("trip_id", "stop_sequence")) |>
  filter(departure_time >= hms(hours = 6),
         departure_time <  hms(hours = 22)) |>
  count(stop_id, name = "n_departures")

# Group platforms by parent station
df_stops <- gtfs_day$stops |>
  mutate(station = coalesce(na_if(parent_station, ""), stop_id))

df_station_names <- gtfs_day$stops |>
  select(station = stop_id, name = stop_name)

df_takt <- df_freq |>
  left_join(select(df_stops, stop_id, station), by = "stop_id") |>
  group_by(station) |>
  summarise(
    departures   = sum(n_departures),
    dep_per_hour = departures / 16
  ) |>
  left_join(df_station_names, by = "station")

# Station geometry: centroid of its platforms
stops_sf <- stops_as_sf(gtfs_day$stops) |>
  left_join(select(df_stops, stop_id, station), by = "stop_id") |>
  group_by(station) |>
  summarise(geometry = st_centroid(st_union(geometry)))

takt_sf <- stops_sf |>
  inner_join(df_takt, by = "station") |>
  st_transform(25832)

koeln_shape <- koelnmap_extent("city")
takt_koeln <- st_filter(takt_sf, koeln_shape) |> 
  arrange(dep_per_hour)
summary(takt_koeln$dep_per_hour)
takt_koeln |> st_drop_geometry() |> arrange(desc(dep_per_hour)) |> head(10)


koelnmap_pal_dark <- modifyList(koelnmap_pal, list(
  bg        = "#161616",
  land      = "#161616",
  context   = "#303030",
  water     = "#1C1C1C",
  green     = "#2B2B2B",
  motorway  = "#5A5A5A",
  primary   = "#4C4C4C",
  secondary = "#414141",
  fine      = "#383838",
  rail      = "#686868",
  outline   = "#555555",
  ink       = "#FFFFFF",
  ink2      = "#FFFFFF"
))

p_city_grey <- koelnmap_basemap("city", pal = koelnmap_pal_dark)

p <- p_city_grey + 
  geom_sf(
    data = takt_koeln,
    aes(size = dep_per_hour, color = dep_per_hour),
    alpha = 0.7
  ) +
  scale_color_viridis_c(
    option = "inferno", trans = "log10",
    breaks = c(1, 3, 10, 30, 100),
    direction = 1
  ) +
  scale_size_area(max_size = 3.5) +
  guides(
    col = guide_colorbar(title.position = "top"),
    size = "none"
  ) +
  labs(
    title = "How often does service run here?",
    subtitle = "Public transport departures per hour per stop, weekday 6 am-10 pm. 
    The station with the most departures is Wiener Platz on the right side of the Rhine (103 per hour),
    Neumarkt on the left side (94 per hour)",
    caption = "**Data:** VRS GTFS",
    col = "Departures/hour"
  ) +
  koelnmap_theme(pal = koelnmap_pal_dark) +
  theme(
    plot.caption = element_textbox(
      margin = margin(b = 20)
    ),
    legend.position = "inside",
    legend.position.inside = c(0.5, 0.9),
    legend.direction = "horizontal",
    legend.key.width = unit(12, "mm"),
    legend.key.height = unit(3, "mm")
  )
koelnmap_save(p, here("plots", "09-urban-rural-dark.png"),
  pal = koelnmap_pal_dark)
