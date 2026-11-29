library(sf)
library(terra)
library(dplyr)
library(ggplot2)
library(here)

source(here("R", "00-basemap.R"))

# -----------------------------------------------------------------------------
# 0) Parameters
# -----------------------------------------------------------------------------

crs_utm   <- 25832
radius_m  <- 4000
# Raster resolution
res_m     <- 1
# Eye level of the viewer
eye_m     <- 1.7
dom_lonlat <- c(6.95700, 50.94140)

# Heights on the cathedral for which visibility is computed above ground
target_heights <- c(155, 130, 100, 70)

# Fallbacks for building heights
m_per_level        <- 3.2
roof_allowance     <- 2 
# if neither height nor building:levels
default_height     <- 12 
dom_roof_height    <- 45


# -----------------------------------------------------------------------------
# 1) Helper functions
# -----------------------------------------------------------------------------

# Recode height to numeric
parse_num <- function(x) {
  x <- gsub(",", ".", as.character(x))
  as.numeric(sub("^[^0-9.-]*([0-9]+(\\.[0-9]+)?).*$", "\\1",
                 ifelse(grepl("[0-9]", x), x, NA)))
}

# Estimate building height: height > building:levels > default by type
building_height <- function(b) {
  get_col <- function(name) {
    col <- intersect(c(name, make.names(name)), names(b))[1]
    if (is.na(col)) rep(NA, nrow(b)) else b[[col]]
  }

  h_tag    <- parse_num(get_col("height"))
  lvl      <- parse_num(get_col("building:levels"))
  roof_lvl <- parse_num(get_col("roof:levels"))
  type     <- get_col("building")

  h_lvl <- lvl * m_per_level +
    ifelse(is.na(roof_lvl), roof_allowance, roof_lvl * m_per_level * 0.5)

  h_type <- case_when(
    type %in% c("garage", "garages", "shed", "carport", "kiosk", "hut") ~ 3,
    type %in% c("roof")                                                ~ 5,
    TRUE                                                               ~ default_height
  )

  source <- case_when(!is.na(h_tag) ~ "height",
                      !is.na(h_lvl) ~ "levels",
                      TRUE          ~ "default")
  height <- coalesce(h_tag, h_lvl, h_type)

  tibble(height_m = height, height_source = source)
}

# Surface model (DSM) = terrain + maximum building height per cell
build_dsm <- function(buildings, template, dtm = NULL) {
  height_r <- rasterize(vect(buildings), template, field = "height_m",
                        fun = "max", background = 0)
  terrain  <- if (is.null(dtm)) init(template, 0) else resample(dtm, template)
  list(dsm = terrain + height_r, terrain = terrain, built = height_r > 0)
}

# Visibility for several target heights on the cathedral (sorted descending).
# Result per cell: level 0 = nothing visible, 1 = only target_heights[1]
# (spire), ..., k = even target_heights[k] visible, i.e. "a lot of cathedral"
dom_viewshed <- function(dsm, terrain, dom_xy, target_heights, eye_m) {
  dom_cell    <- cellFromXY(dsm, dom_xy)
  ground_dom  <- terrain[dom_cell][[1]]
  dsm_dom     <- dsm[dom_cell][[1]]

  levels <- lapply(seq_along(target_heights), function(i) {
    vs <- viewshed(dsm, loc = dom_xy,
                   observer = ground_dom + target_heights[i] - dsm_dom,
                   target = eye_m, curvcoef = 6/7)
    vs * i
  })
  max(rast(levels))
}


# -----------------------------------------------------------------------------
# 2) Load buildings from the OSM cache
# -----------------------------------------------------------------------------

dom_pt <- st_sfc(st_point(dom_lonlat), crs = 4326) |> st_transform(crs_utm)
circle <- st_buffer(dom_pt, radius_m)

# wkt_filter only reads features within the circle instead of all of Cologne
circle_wkt <- st_as_text(st_geometry(circle))
buildings_raw <- st_read(koelnmap_cache, "buildings", wkt_filter = circle_wkt)
parts_raw     <- st_read(koelnmap_cache, "building_parts", wkt_filter = circle_wkt)

buildings <- bind_rows(
  buildings_raw |> mutate(kind = "building"),
  parts_raw     |> mutate(kind = "building:part")
)

# Floating parts (e.g. the Colonius observation decks) only start at
# min_height. A surface model cannot represent overhangs, and treating them as
# solid down to the ground would turn them into thick towers, so skip them.
buildings <- buildings |>
  filter(is.na(parse_num(min_height)) | parse_num(min_height) < 3)

buildings <- bind_cols(buildings, building_height(buildings))

# How well are heights covered in OSM?
print(count(st_drop_geometry(buildings), kind, height_source))

# The cathedral itself: its outline is often tagged height = 157, which would
# turn the whole nave into a 157 m wall. Everything inside the cathedral
# outline is capped at roof height; the spire is modelled via target_heights.
dom_outline <- buildings |>
  filter(building %in% "cathedral" | grepl("Kölner Dom|Hohe Domkirche", name)) |>
  st_filter(st_buffer(dom_pt, 150)) |>
  st_union()

if (length(dom_outline) > 0 && !st_is_empty(dom_outline)) {
  in_dom <- lengths(st_within(st_point_on_surface(st_geometry(buildings)), dom_outline)) > 0
  buildings$height_m[in_dom] <- pmin(buildings$height_m[in_dom], dom_roof_height)
}


# -----------------------------------------------------------------------------
# 3) Raster: surface model
# -----------------------------------------------------------------------------

# Terrain: DGM1 NRW, 1 km tiles named dgm1_32_<E km>_<N km>_1_nw_<year>.tif
dtm_dir  <- here("data", "dgm1")
dtm_base <- "https://www.opengeodata.nrw.de/produkte/geobasis/hm/dgm1_tiff/dgm1_tiff/"
if(!dir.exists(dtm_dir)) {
  dir.create(dtm_dir, recursive = TRUE, showWarnings = FALSE)

  bb <- st_bbox(circle)
  needed <- expand.grid(e = floor(bb["xmin"] / 1000):floor(bb["xmax"] / 1000),
                        n = floor(bb["ymin"] / 1000):floor(bb["ymax"] / 1000))

  # File names carry the survey year, so read them from the directory listing
  listing <- paste(readLines(dtm_base, warn = FALSE), collapse = "")
  tiles <- unique(regmatches(listing, gregexpr(
    "dgm1_32_[0-9]+_[0-9]+_1_nw_[0-9]{4}\\.tif", listing))[[1]])
  en <- regmatches(tiles, regexec("dgm1_32_([0-9]+)_([0-9]+)_", tiles))
  tile_key <- map_chr(en, \(m) paste(m[2], m[3]))
  tiles <- tiles[tile_key %in% paste(needed$e, needed$n)]

  options(timeout = 600)
  for (f in tiles) {
    dest <- file.path(dtm_dir, f)
    if (!file.exists(dest)) download.file(paste0(dtm_base, f), dest, mode = "wb")
  }
} else {
  tiles <- list.files(dtm_dir, pattern = "\\.tif$")
}

# Virtual mosaic instead of one large file; build_dsm() resamples it to the grid
dtm_file <- file.path(dtm_dir, "dgm1_koeln.vrt")
vrt(file.path(dtm_dir, tiles), filename = dtm_file, overwrite = TRUE)


template <- rast(ext(vect(circle)), resolution = res_m, crs = st_crs(crs_utm)$wkt)
dtm      <- if (!is.null(dtm_file)) rast(dtm_file) else NULL
r        <- build_dsm(buildings, template, dtm)


# -----------------------------------------------------------------------------
# 4) Viewshed
# -----------------------------------------------------------------------------

dom_xy     <- st_coordinates(dom_pt)
visibility <- dom_viewshed(r$dsm, r$terrain, dom_xy, target_heights, eye_m)

# Public space only: hide cells inside buildings (= roofs), clip to the circle
visibility <- mask(visibility, r$built, maskvalues = TRUE)
visibility <- mask(visibility, vect(circle))
names(visibility) <- "level"

writeRaster(visibility, "dom_visibility.tif", overwrite = TRUE)

# Share of open space from which the spire is visible
open_cells    <- global(!is.na(visibility), "sum")[[1]]
visible_cells <- global(visibility > 0, "sum", na.rm = TRUE)[[1]]
cat(sprintf("Spire visible from %.1f %% of open space within %g km\n",
            100 * visible_cells / open_cells, radius_m / 1000))


# -----------------------------------------------------------------------------
# 5) Map 
# -----------------------------------------------------------------------------

# Aggregate to 5 m for ggplot, otherwise there are a lot of pixels
visibility_plot <- if (round(5 / res_m) > 1) {
  aggregate(visibility, fact = round(5 / res_m), fun = "max")
} else {
  visibility
}

class_colors <- c("Not visible"              = "grey30",
                  "Tip of the spire only"    = "#A8641A",
                  "Towers from 130 m upward" = "#DB9A2E",
                  "Towers from 100 m upward" = "#F6CB4A",
                  "Towers from 70 m upward"  = "#FFF2B0")

df <- as.data.frame(visibility_plot, xy = TRUE, na.rm = TRUE) |>
  mutate(class = factor(level, levels = 0:4, labels = names(class_colors)))

buildings_plot <- st_simplify(buildings |> filter(kind == "building"), dTolerance = 1)

water <- koelnmap_layer("water", koelnmap_extent("cathedral", r = radius_m))

p <- ggplot() +
  geom_sf(data = circle, fill = class_colors["Not visible"]) +
  geom_raster(data = df, aes(x, y, fill = class)) +
  geom_sf(data = buildings_plot, fill = "grey56", color = NA) +
  geom_sf(data = water, fill = "#DDDDDD55", col = "grey10", 
    linewidth = 0.2, linetype = "dotted") +
  geom_sf(data = dom_pt, shape = 21, size = 3, fill = "black", color = "white") +
  geom_sf(
    data = st_buffer(circle, 50), 
    fill = NA, col = koelnmap_pal$bg, linewidth = 3) +
  scale_fill_manual(
    values = class_colors,
    name = "Visible from street level:"
  ) +
  coord_sf(datum = NA) +
  guides(
    fill = guide_legend(
      nrow = 2, title.position = "top")
  ) +
  labs(
    title = "Where can you see Cologne Cathedral?",
    subtitle = sprintf(
    "Viewshed from the cathedral's towers to every public spot
    within %g km, at %.2f m eye level.
    Views from windows and rooftops not included.",
    radius_m / 1000, eye_m),
    caption = paste("**Source:** © OpenStreetMap contributors (ODbL),",
                    "DGM1 Geobasis NRW (dl-de/zero-2-0) ·",
                    "building heights partly estimated")) +
  koelnmap_theme() +
  theme(
    plot.margin = margin(t = 8, r = 6, b = 6, l = 6),
    plot.caption = element_textbox(
      margin = margin(t = -10, b = 30)
    ),
    legend.margin = margin(t = 10, b = -10)
  )
koelnmap_save(p, here("plots", "05-sight.png"), scale = 2.5)
