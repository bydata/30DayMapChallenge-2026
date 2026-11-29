library(sf)
library(osmextract)
library(ggtext)
library(dplyr)
library(ggplot2)
library(grid)
library(here)
library(purrr)


# ---- Settings ---------------------------------------------------------------

crs <- 25832
coords_cathedral <- c(6.95810, 50.94130)
pbf_url <- "https://download.geofabrik.de/europe/germany/nordrhein-westfalen/koeln-regbez-latest.osm.pbf"
raw_dir <- here("data", "raw")
koelnmap_cache <- here("data", "cache", "koeln_basemap.gpkg")
font <- "Instrument Sans"
icon_font <- "Font Awesome 7 Brands"
osm_attribution <- "**Basemap:** © OpenStreetMap contributors"
frame_bbox <- st_bbox(
  c(xmin = 6.72, ymin = 50.80, xmax = 7.21, ymax = 51.11),
  crs = st_crs(4326))

# ---- Palettes ---------------------------------------------------------------

koelnmap_pal <- list(
  bg        = "#FEFEFE",
  land      = "#FFFFFF",
  context   = "#ECEBE8",
  water     = "#C1CFDC",
  green     = "#DDE4D9",
  motorway  = "#DCCDBE",
  primary   = "#C6C2BC",
  secondary = "#D3D0CB",
  fine      = "#DFDEDA",
  rail      = "#979591",
  outline   = "#8C8A86",
  ink       = "#101010",
  ink2      = "#616161",
  highlight = "#EE0000",
  cat       = c("#1C3F8C", "#F2A900", "#2A9D8F", "#A07EE5")
)

koelnmap_pal_grey <- modifyList(koelnmap_pal, list(
  context   = "#EFEFEF",
  water     = "#E2E2E2",
  green     = "#EBEBEB",
  motorway  = "#E1E1E1",
  primary   = "#DADADA",
  secondary = "#E2E2E2",
  fine      = "#EAEAEA",
  rail      = "#BFBFBF",
  outline   = "#B8B8B8"
))

# ---- Street classes and line widths -----------------------------------------

koelnmap_street_classes <- list(
  motorway  = c("motorway", "motorway_link", "trunk", "trunk_link"),
  primary   = c("primary", "primary_link", "secondary", "secondary_link"),
  secondary = c("tertiary", "tertiary_link", "residential", "unclassified"),
  fine      = c("living_street", "pedestrian", "service")
)

koelnmap_line_widths <- list(
  city      = c(motorway = 0.45, primary = 0.3, secondary = 0.15),
  cathedral = c(motorway = 0.75, primary = 0.55, secondary = 0.3, fine = 0.12)
)

# ---- Cache ------------------------------------------------------------------

koelnmap_sql_in <- function(x) paste0("('", paste(x, collapse = "','"), "')")

koelnmap_osm_gpkg <- function(layer) {
  pbf <- oe_download(pbf_url, download_directory = raw_dir, quiet = TRUE)
  oe_vectortranslate(
    pbf,
    layer = layer,
    extra_tags = switch(layer,
      lines  = c("railway", "tunnel", "barrier", "historic", "bridge"),
      points = c("amenity", "shop", "cuisine", "tourism", "leisure", "barrier", "historic", "highway"),
      multipolygons = c("amenity", "barrier", "historic"),
      multilinestrings = c("route", "ref", "network", "operator", "from", "to", "colour", "barrier", "historic")
    ),
    force_vectortranslate = TRUE,
    boundary = st_as_sfc(frame_bbox),
    boundary_type = "spat",
    quiet = FALSE
  )
}

koelnmap_load_osm <- function(layer, where) {
  st_read(koelnmap_osm_gpkg(layer),
          query = sprintf('SELECT * FROM "%s" WHERE %s', layer, where),
          quiet = FALSE) |>
    st_transform(crs) |>
    st_make_valid()
}

koelnmap_write_layer <- function(x, name) {
  write_sf(x, koelnmap_cache, layer = name, delete_layer = TRUE)
}

koelnmap_build_cache <- function() {
  dir.create(raw_dir)
  dir.create(dirname(koelnmap_cache))

  city_raw <- koelnmap_load_osm(
    "multipolygons",
    "boundary = 'administrative' AND admin_level = '6' AND name = 'Köln'"
  )
  city <- st_sf(name = "Köln", geometry = st_union(city_raw))
  koelnmap_write_layer(city, "city")

  koelnmap_load_osm(
    "lines",
    paste("highway IN", koelnmap_sql_in(unlist(koelnmap_street_classes)))
  ) |>
    mutate(class = case_when(
      highway %in% koelnmap_street_classes$motorway  ~ "motorway",
      highway %in% koelnmap_street_classes$primary   ~ "primary",
      highway %in% koelnmap_street_classes$secondary ~ "secondary",
      TRUE                                           ~ "fine"
    )) |>
    select(class) |>
    koelnmap_write_layer("streets")

  koelnmap_load_osm(
    "multipolygons",
    "natural = 'water' OR landuse IN ('reservoir', 'basin')"
  ) |>
    select(name) |>
    koelnmap_write_layer("water")

  koelnmap_load_osm(
    "multipolygons",
    paste(
      "leisure IN ('park', 'garden', 'nature_reserve') OR",
      "landuse IN ('forest', 'grass', 'meadow', 'cemetery', 'recreation_ground') OR",
      "natural IN ('wood', 'scrub')"
    )
  ) |>
    select(name) |>
    koelnmap_write_layer("green")

  koelnmap_load_osm(
    "lines",
    "railway IN ('rail', 'light_rail')"
  ) |>
    filter(is.na(tunnel) | tunnel == "no") |>
    select(railway) |>
    koelnmap_write_layer("rail")

  osm_tag <- function(other_tags, key) {
    regexec(sprintf('"%s"=>"([^"]*)"', key), other_tags) |>
      regmatches(x = other_tags) |>
      map_chr(2, .default = NA_character_)
  }

  koelnmap_load_osm("multipolygons", "building IS NOT NULL") |>
    mutate(height            = osm_tag(other_tags, "height"),
          `building:levels` = osm_tag(other_tags, "building:levels"),
          `roof:levels`     = osm_tag(other_tags, "roof:levels")) |>
    select(name, building, height, `building:levels`, `roof:levels`) |>
    koelnmap_write_layer("buildings")

  is_closed_ring <- function(geom) {
  map_lgl(geom, \(l) {
    xy <- st_coordinates(l)[, 1:2, drop = FALSE]
    nrow(xy) >= 4 && all(xy[1, ] == xy[nrow(xy), ])
  })
}
part_filter <- "other_tags LIKE '%\"building:part\"=>%'"

parts_lines <- koelnmap_load_osm("lines", part_filter)
parts_lines <- parts_lines[is_closed_ring(st_geometry(parts_lines)), ] |>
  st_cast("POLYGON")
parts_polygons <- koelnmap_load_osm("multipolygons",
                                    paste("building IS NULL AND", part_filter))

  bind_rows(parts_lines, parts_polygons) |>
    mutate(`building:part`   = osm_tag(other_tags, "building:part"),
          height            = osm_tag(other_tags, "height"),
          min_height        = osm_tag(other_tags, "min_height"),
          `building:levels` = osm_tag(other_tags, "building:levels"),
          `roof:levels`     = osm_tag(other_tags, "roof:levels")) |>
    select(name, `building:part`, height, min_height,
          `building:levels`, `roof:levels`) |>
    koelnmap_write_layer("building_parts")

  invisible(koelnmap_cache)
}

koelnmap_ensure_cache <- function() {
  if (!file.exists(koelnmap_cache)) koelnmap_build_cache()
}

# ---- Extent and layers ------------------------------------------------------

koelnmap_extent <- function(type = c("city", "cathedral"), r = 4000) {
  type <- match.arg(type)
  koelnmap_ensure_cache()
  if (type == "city") return(read_sf(koelnmap_cache, layer = "city"))
  st_sfc(st_point(coords_cathedral), crs = 4326) |>
    st_transform(crs) |>
    st_buffer(r, nQuadSegs = 90) |>
    st_sf(geometry = _)
}

# wkt_filter reads only features touching the extent
koelnmap_layer <- function(name, ext, clip = TRUE) {
  koelnmap_ensure_cache()
  area <- st_union(st_geometry(ext))
  x <- read_sf(koelnmap_cache, layer = name, wkt_filter = st_as_text(area))
  if (!clip || nrow(x) == 0) return(x)
  st_agr(x) <- "constant" 
  st_intersection(x, area)
}

# ---- Basemap ----------------------------------------------------------------

koelnmap_basemap <- function(
  type = c("city", "cathedral"),
  r = 4000, 
  pal = koelnmap_pal,
  context = TRUE) {
  type <- match.arg(type)
  ext  <- koelnmap_extent(type, r)

  window <- st_bbox(st_buffer(ext, if (type == "city") 1000 else 20))
  window_poly <- st_as_sfc(window)

  lw <- koelnmap_line_widths[[type]]
  classes <- rev(names(lw))

  streets <- koelnmap_layer("streets", ext) |> 
    filter(class %in% classes)
  water   <- koelnmap_layer("water", ext)
  green   <- koelnmap_layer("green", ext)
  rail    <- koelnmap_layer("rail", ext)

  street_layers <- lapply(classes, function(k) {
    geom_sf(data = filter(streets, class == k),
            colour = pal[[k]], linewidth = lw[[k]], lineend = "round")
  })

  context_layers <- NULL
  if (type == "city" && context) {
    context_streets <- koelnmap_layer("streets", st_sf(geometry = window_poly)) |>
      filter(class %in% c("motorway", "primary"))
    context_water <- koelnmap_layer("water", st_sf(geometry = window_poly))
    context_layers <- list(
      geom_sf(data = context_water, fill = pal$water, colour = NA, alpha = 0.42),
      geom_sf(data = context_streets, colour = pal$context, linewidth = 0.25)
    )
  }

  ggplot() +
    context_layers +
    geom_sf(data = ext, fill = pal$land, colour = NA) +
    geom_sf(data = green, fill = pal$green, colour = NA) +
    geom_sf(data = water, fill = pal$water, colour = NA) +
    street_layers +
    geom_sf(data = rail, colour = pal$rail, linewidth = 0.2) +
    geom_sf(data = ext, fill = NA, colour = pal$outline, linewidth = 0.35) +
    coord_sf(crs = crs, datum = NA, expand = FALSE,
             xlim = window[c("xmin", "xmax")], ylim = window[c("ymin", "ymax")]) +
    koelnmap_theme(pal = pal)
}

# ---- Theme ------------------------------------------------------------------

koelnmap_theme <- function(pal = koelnmap_pal) {
  theme_void(base_family = font, ink = pal$ink2) +
    theme(
      plot.background = element_rect(fill = pal$bg, colour = NA),
      plot.margin = margin_auto(12),
      plot.title = element_markdown(
        family = paste(font, "SemiBold"), size = 24, colour = pal$ink,
        lineheight = 1.33,
        margin = margin(b = 4)),
      plot.title.position = "plot",
      plot.subtitle = element_textbox(
        width = 1, size = 14, colour = pal$ink2,
        lineheight = 1.33,
        margin = margin(t = 6, b = 8)),
      plot.caption = element_textbox(
        width = 1, size = 10, colour = pal$ink2, hjust = 0,
        lineheight = 1.15,
        margin = margin(t = -24)),
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.text = element_text(size = 10),
      strip.text = element_text(
        family = paste(font, "SemiBold"),
        color = "grey40", size = 12, margin = margin(t = 6, b = 4))
    )
}

# ---- Save with footer -------------------------------------------------------

koelnmap_footer <- list(
  list(text = "Visualization: Ansgar Wolsing"),
  list(icon = "\ue671", text = "ansgarw.bsky.social"),
  list(icon = "\uf08c", text = "ansgar-wolsing")
)

koelnmap_draw_footer <- function(items, y, pal, face = "bold", size = 9,
                                 gap = unit(9, "pt"), icon_gap = unit(4.5, "pt")) {
  gp_icon <- gpar(fontfamily = icon_font, fontsize = size + 1, col = pal$ink2)
  gp_text <- function(item) {
    gpar(fontfamily = font, fontface = face, fontsize = size, col = pal$ink2)
  }
  icon_width <- function(item) grobWidth(textGrob(item$icon, gp = gp_icon)) + icon_gap
  text_width <- function(item) grobWidth(textGrob(item$text, gp = gp_text(item)))

  widths <- lapply(items, function(item) {
    if (is.null(item$icon)) text_width(item) else icon_width(item) + text_width(item)
  })
  total <- Reduce(`+`, widths) + gap * (length(items) - 1)

  x <- unit(0.5, "npc") - total * 0.5
  for (item in items) {
    if (!is.null(item$icon)) {
      grid.text(item$icon, x = x, y = y, hjust = 0, gp = gp_icon)
      x <- x + icon_width(item)
    }
    grid.text(item$text, x = x, y = y, hjust = 0, gp = gp_text(item))
    x <- x + text_width(item) + gap
  }
}

koelnmap_save <- function(p, file,
                          footer = koelnmap_footer,
                          attribution = osm_attribution,
                          scale = 2,
                          width = 1080 * scale,
                          height = 1350 * scale,
                          pal = koelnmap_pal) {
  ragg::agg_png(here(file), width = width, height = height,
                res = 150 * scale, background = pal$bg)
  on.exit(dev.off())
  print(p)

  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2)
  )

  koelnmap_draw_footer(footer, y = unit(20 / 150, "in"), pal = pal)

  invisible(file)
}
