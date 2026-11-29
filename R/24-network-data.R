#' Data preparation for Day 24 (commuting to and from Cologne)
#'
#' Source: Regionaldatenbank Deutschland
#' Pendlerrechnung der Länder.
#' Stichtag: 30.06.2024
#' Download 19321-Z-21_flat (out) and 19321-Z-22_flat (in) from
#' https://www.regionalstatistik.de/genesis/online/statistic/19321#abreadcrumb
#'
#' Places are identified by `2_variable_attribute_code`: "P" + 12-digit
#' Regionalschlüssel (ARS). The Gemeindeschlüssel (AGS) is built from
#' Land/RB/Kreis (digits 1-5) + Gemeinde (digits 10-12) and joined to the
#' GISCO LAU municipalities for coordinates. No name-based geocoding needed.
#' Not matched: Gemeindeverbände (ARS ending in 000), foreign countries (P99...)
#' and municipalities merged after 2021 - none of them within 40 km of Cologne.

crs <- 25832
radius_km <- 40
cgn_lonlat <- c(6.95700, 50.94140)
cgn_pt <- st_sfc(st_point(cgn_lonlat), crs = 4326) |>
  st_transform(crs)

read_commuters <- function(filename) {
  read_csv2(
    here("data", "destatis", filename),
    locale = locale(encoding = "ISO-8859-15", decimal_mark = ","),
    na = c("x", "-", ".", "/"),
    show_col_types = FALSE
  )
}

# One row per place: number of commuters, share (%) of all commuters, distance (km)
prep_commuters <- function(df) {
  df |>
    filter(!is.na(value)) |>
    mutate(var = case_when(
      value_unit == "Anzahl" & `3_variable_attribute_label` == "Insgesamt" ~ "n",
      value_unit == "Prozent" ~ "share",
      value_unit == "km" ~ "km"
    )) |>
    filter(!is.na(var)) |>
    select(code = `2_variable_attribute_code`, name = `2_variable_attribute_label`, var, value) |>
    pivot_wider(names_from = var, values_from = value) |>
    mutate(
      ags = paste0(substr(code, 2, 6), substr(code, 11, 13)),
      name = str_extract(name, "([^,]+)", group = 1)
    )
}

# People commuting out from Cologne (by place of work)
commuters_out <- prep_commuters(read_commuters("19321-Z-21_flat.csv"))
# People commuting to Cologne (by place of residence)
commuters_in <- prep_commuters(read_commuters("19321-Z-22_flat.csv"))

# Municipality points (point on surface of the LAU polygons), cached
filepath_points <- here("data", "24-municipality-points.rds")
if (!file.exists(filepath_points)) {
  gisco_get_lau(year = "2021", country = "DE") |>
    select(ags = LAU_ID) |>
    st_transform(crs) |>
    st_point_on_surface() |>
    write_rds(filepath_points)
}
municipality_points <- read_rds(filepath_points)

# Places within the radius (distance as reported in the commuter data)
places_in_radius <- bind_rows(commuters_out, commuters_in) |>
  filter(km <= radius_km) |>
  distinct(code, ags, name, km)

unmatched <- anti_join(places_in_radius, st_drop_geometry(municipality_points), by = "ags")
if (nrow(unmatched) > 0) {
  warning("No coordinates for: ", paste(unmatched$name, collapse = ", "))
}

places_in_radius <- places_in_radius |>
  inner_join(municipality_points, by = "ags") |>
  st_as_sf() |>
  mutate(
    long = st_coordinates(geometry)[, "X"],
    lat = st_coordinates(geometry)[, "Y"]
  )
