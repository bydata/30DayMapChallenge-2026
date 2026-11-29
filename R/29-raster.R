library(sf)
library(rstac)
library(terra)
library(here)

source(here("R", "00-basemap.R"))

bbox       <- c(6.90, 50.91, 7.02, 50.97)
base_dir   <- here("plots", "29-raster")
scenes_dir <- here(base_dir, "scenes")
frame_dir  <- here(base_dir, "frames")
video      <- here("plots", "29-raster.mp4")
dir.create(scenes_dir, recursive = TRUE, showWarnings = FALSE)

clear_classes <- c(2, 4, 5, 6, 7, 11)  # SCL: dark, vegetation, bare soil, water, ...

gdal_env <- function() Sys.setenv(
  GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR",
  CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif",
  GDAL_HTTP_MULTIRANGE = "YES", GDAL_HTTP_MERGE_CONSECUTIVE_RANGES = "YES",
  GDAL_HTTP_MAX_RETRY = "5", GDAL_HTTP_RETRY_DELAY = "2")
gdal_env()

# Target grid: bbox in UTM 32N, snapped to 10 m
bb <- st_bbox(c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
              crs = 4326) |> st_as_sfc() |> st_transform(32632) |> st_bbox()
te <- c(floor(bb[1:2] / 10) * 10, ceiling(bb[3:4] / 10) * 10)

# ---- 1. Download acquisition days --------------------------------------------
items <- stac("https://planetarycomputer.microsoft.com/api/stac/v1") |>
  stac_search(collections = "sentinel-2-l2a", bbox = bbox, limit = 500,
              datetime = paste0("2026-01-01T00:00:00Z/", Sys.Date(), "T23:59:59Z")) |>
  post_request() |>
  items_fetch()
days <- as.Date(substr(vapply(items$features, \(f) f$properties$datetime, ""), 1, 10))

# Per day: always save SCL (= day done), RGB only if >= 5 % of the area is clear.
# Files: s2_<day>.tif (RGB, readable on Mac) and s2_<day>_scl.tif
load_day <- function(day) {
  library(rstac); library(terra)
  rgb_file <- file.path(scenes_dir, paste0("s2_", day, ".tif"))
  scl_file <- sub("\\.tif$", "_scl.tif", rgb_file)
  tryCatch({
    day_items <- items
    day_items$features <- items$features[days == as.Date(day)]
    day_items <- items_sign(day_items, sign_planetary_computer())
    warp <- function(band, target, method, extra = NULL) {
      href <- vapply(day_items$features, \(f) f$assets[[band]]$href, "")
      sf::gdal_utils("warp", paste0("/vsicurl/", href), target, options = c(
        "-t_srs", "EPSG:32632", "-te", te, "-tr", 10, 10, "-r", method,
        "-srcnodata", 0, "-dstnodata", 0, "-ot", "Byte", "-overwrite",
        "-co", "COMPRESS=LZW", "-co", "PREDICTOR=2", extra))
      rast(target)
    }
    scl_tmp <- tempfile(fileext = ".tif")
    scl <- warp("SCL", scl_tmp, "near")
    if (global(scl %in% clear_classes, "sum", na.rm = TRUE)[[1]] / ncell(scl) >= 0.05)
      warp("visual", rgb_file, "bilinear", c("-co", "PHOTOMETRIC=RGB"))
    file.copy(scl_tmp, scl_file, overwrite = TRUE)   # last step: day is done
    NULL
  }, error = \(e) paste(day, "- error:", conditionMessage(e)))
}

pending <- as.character(sort(unique(days)))
pending <- pending[!file.exists(file.path(scenes_dir, paste0("s2_", pending, "_scl.tif")))]
cat(length(pending), "new acquisition days to download\n")
if (length(pending)) {
  cl <- parallel::makeCluster(4)
  parallel::clusterExport(cl, c("items", "days", "te", "scenes_dir",
                                "clear_classes", "gdal_env"))
  parallel::clusterEvalQ(cl, gdal_env())
  errors <- unlist(parallel::parLapplyLB(cl, pending, load_day))
  parallel::stopCluster(cl)
  if (length(errors)) cat(errors, sep = "\n")
}

# ---- 2. Mask clouds ----------------------------------------------------------
rgb_files <- sort(list.files(scenes_dir, "^s2_\\d{4}-\\d{2}-\\d{2}\\.tif$",
                             full.names = TRUE))
scene_days <- as.Date(substr(basename(rgb_files), 4, 13))
rgb <- lapply(rgb_files, rast)
scl <- lapply(sub("\\.tif$", "_scl.tif", rgb_files),
              \(f) { x <- rast(f); ifel(is.na(x), 0, x) })
cat(length(rgb), "scenes with clear parts\n")

# Permanent water (water in >= 30 % of clear observations): no shadow mask
# there, because SCL often mistakes dark water for shadow
n_water <- Reduce(`+`, lapply(scl, \(x) x == 6))
n_clear <- Reduce(`+`, lapply(scl, \(x) x %in% clear_classes))
water   <- focal(ifel(n_clear > 0, n_water / n_clear >= 0.3, 0), 3, "max",
                 na.rm = TRUE)

# Mask clouds (SCL 1, 8, 9, 10) and shadows (3, not on water).
# First remove patches < 3x3 pixels (bright roofs), then buffer by 30 m.
masked <- lapply(seq_along(rgb), \(i) {
  bad <- scl[[i]] %in% c(1, 8, 9, 10) | (scl[[i]] == 3 & water == 0)
  bad <- focal(focal(bad, 3, "min", na.rm = TRUE), 9, "max", na.rm = TRUE)
  mask(rgb[[i]], bad, maskvalues = 1)
})

# One stack per colour band, with one layer per scene
stack_bands <- \(lst) lapply(1:3, \(b) rast(lapply(lst, \(x) x[[b]])))
K <- stack_bands(masked)   # masked
U <- stack_bands(rgb)      # unmasked, for the fallback fill
median_rgb <- \(S, idx) round(rast(lapply(S, \(x) median(x[[idx]], na.rm = TRUE))))
has_gaps <- \(r) global(is.na(r[[1]]), "sum")[[1]] > 0

# ---- 3. Composites and frames ------------------------------------------------
# Per pixel, median of the clear values, first from ±7 days. Pixels with fewer
# than 3 clear values are taken from ±15, ±30, ±45 days (1 value is enough
# there). Anything still missing (never clear, e.g. hall roofs) is filled with
# the unmasked median.
# Skip a frame if > 10 % comes from windows beyond ±30 days or if it is built
# from the same scenes as the previous one.
# Layout: koelnmap_theme() and koelnmap_save() (portrait 4:5, footer),
# title and date on top, image as a circle, source as caption
title_text <- "Cologne from above 2026"
subtitle_text <- "How Cologne's colors change through the year: 
  fields, parks and the Rhine from January to November 2026."
source_text <- "**Source:** Microsoft Planetary Computer, modified Copernicus Sentinel-2 data (ESA), 10 m resolution"
diam <- 1000

# Largest square in the centre of the bbox -> circle with maximum diameter
e  <- ext(K[[1]])
cx <- (xmin(e) + xmax(e)) / 2; cy <- (ymin(e) + ymax(e)) / 2
r  <- min(xmax(e) - xmin(e), ymax(e) - ymin(e)) / 2
template <- rast(ext(cx - r, cx + r, cy - r, cy + r), nrows = diam, ncols = diam,
                 crs = crs(K[[1]]))

# Circular mask as alpha channel, with 1 pixel anti-aliasing
xy    <- seq_len(diam) - 0.5 - diam / 2
alpha <- pmin(pmax(diam / 2 - sqrt(outer(xy^2, xy^2, "+")) + 0.5, 0), 1)

# Date label independent of the system locale, e.g. "May 14"
format_day <- \(day) paste(month.abb[as.integer(format(day, "%m"))],
                           as.integer(format(day, "%d")))



frame_plot <- function(circle, day) {
  ggplot() +
    annotation_raster(
      circle, xmin = -1, xmax = 1, ymin = -1, ymax = 1,
      interpolate = TRUE
    ) +
    annotate(
      "text", 
      x = -1, y = 1,
      label = format_day(day),
      hjust = 0, vjust = 1, family = "Roboto Condensed SemiBold",
      size = 12, col = "grey60"
    ) +
    coord_fixed(xlim = c(-1, 1), ylim = c(-1, 1 + date_space), expand = FALSE,
                clip = "off") +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      caption = source_text) +
    koelnmap_theme() +
    theme(
      plot.caption = element_textbox(
        margin = margin(halign = 0.5, t = 12, b = 12))
    )
}

unlink(frame_dir, recursive = TRUE)
dir.create(frame_dir)

target_days <- seq(min(scene_days), max(scene_days), by = 3)
n_frames    <- 0
previous    <- ""
for (t in seq_along(target_days)) {
  day  <- target_days[t]
  dist <- abs(as.numeric(scene_days - day))
  comp <- NULL; used <- integer(0); wide <- 0

  for (w in c(7, 15, 30, 45)) {
    idx <- which(dist <= w)
    if (!length(idx)) next
    med <- median_rgb(K, idx)
    if (w < 45) med <- mask(med, sum(!is.na(K[[1]][[idx]])) >= 3, maskvalues = 0)
    new <- if (is.null(comp)) !is.na(med[[1]]) else is.na(comp[[1]]) & !is.na(med[[1]])
    share <- global(new, "mean", na.rm = TRUE)[[1]]
    if (share > 0) used <- union(used, idx)
    if (w > 30) wide <- wide + share
    comp <- if (is.null(comp)) med else cover(comp, med)
    if (!has_gaps(comp)) break
  }

  signature <- paste(sort(used), collapse = ",")
  reason <- if (is.null(comp)) {
    "no clear data"
  } else if (wide > 0.1) {
    sprintf("%.0f %% from windows > ±30 days", 100 * wide)
  } else if (signature == previous) {
    "same scenes as previous frame"
  }
  if (!is.null(reason)) {
    cat(format(day), "- skipped:", reason, "\n")
    next
  }
  previous <- signature

  if (has_gaps(comp)) comp <- cover(comp, median_rgb(U, which(dist <= 45)))

  v <- values(resample(comp, template, method = "average"), mat = TRUE)
  v[is.na(v)] <- 0
  arr <- array(0, c(diam, diam, 4))
  arr[, , 1:3] <- aperm(array(v / 255, c(diam, diam, 3)), c(2, 1, 3))  # rows = height
  arr[, , 4]   <- alpha
  circle <- as.raster(arr)
  n_frames <- n_frames + 1
  koelnmap_save(frame_plot(circle, day),
                file.path(frame_dir, sprintf("frame_%04d.png", n_frames)),
                scale = 1)   # 1080 x 1350 px
  cat(format(day), "- frame", n_frames, "from", length(used), "scenes\n")
}
stopifnot("No frame created" = n_frames > 0)

# ---- 4. Encode video ---------------------------------------------------------
# 6 frames/s, smoothly cross-faded to 30 fps
# RStudio often lacks /opt/homebrew/bin in PATH, so fall back to Homebrew
ffmpeg <- Sys.which("ffmpeg")
if (!nzchar(ffmpeg)) ffmpeg <- "/opt/homebrew/bin/ffmpeg"
stopifnot("ffmpeg not found" = file.exists(ffmpeg))
ffmpeg_log <- suppressWarnings(system2(ffmpeg, c(
  "-y", "-loglevel", "error", "-framerate", 6,
  "-i", shQuote(file.path(frame_dir, "frame_%04d.png")),
  "-vf", "framerate=fps=30:interp_start=0:interp_end=255:scene=100,format=yuv420p",
  "-c:v", "libx264", "-preset", "slow", "-crf", 26,
  "-movflags", "+faststart", "-an", shQuote(video)),
  stdout = TRUE, stderr = TRUE))
status <- attr(ffmpeg_log, "status")
if (!is.null(status) && status != 0) {
  cat(ffmpeg_log, sep = "\n")
  stop("ffmpeg failed (exit status ", status, "), frames kept in ", frame_dir)
}
unlink(frame_dir, recursive = TRUE)

cat(sprintf("\nDone: %s (%d frames, %.1f s, %.1f MB)\n",
            video, n_frames, n_frames / 6, file.size(video) / 1e6))
