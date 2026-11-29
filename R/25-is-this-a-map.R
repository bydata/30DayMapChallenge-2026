library(tidyverse)
library(sf)
library(ggtext)
library(here)
library(grid)

source(here("R", "00-basemap.R"))

ext <- koelnmap_extent("city")
bbox <- st_bbox(ext)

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
df_rbs_address <- st_read(filepath_rbs, layer = "Adresse")
df_rbs_address_hausnr <- df_rbs_address |> 
  mutate(
    hausnr = str_extract(adresse, "\\d+"),
    hausnr = as.integer(hausnr)
  ) |> 
  filter(hausnr > 0)

summary(df_rbs_address_hausnr$hausnr)
st_crs(df_rbs_address)

koelnmap_pal$bg = "grey8"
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

p <- ggplot(df_rbs_address_hausnr) +
  geom_sf(
    aes(col = hausnr),
    shape = 16, size = 0.15) +
  scale_color_viridis_c(
    transform = "log",
    breaks = c(1, 10, 30, 100, 1000),
    labels = scales::label_number(accuracy = 1, big.mark = ",")) +
  coord_sf(
    xlim = c(bbox$xmin, bbox$xmax),
    ylim = c(bbox$ymin, bbox$ymax)
  ) +
  guides(
    color = guide_colorbar(title.position = "top") 
  ) +
  labs(
    title = "Cologne Pointillism",
    subtitle = "Every house in Cologne is a dot colored by its number",
    caption = "**Source:** Stadt Köln, Raumbezugssystem",
    col = "Street number (log)"
  ) +
  koelnmap_theme(pal = koelnmap_pal_dark) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.5, 0.9),
    legend.direction = "horizontal",
    legend.key.width = unit(12, "mm"),
    legend.key.height = unit(3, "mm"),
    plot.subtitle = element_textbox(margin = margin(t = 6, b = 20)),
    plot.caption = element_textbox(margin = margin(b = 20))
  )

ragg::agg_png(here("plots", "25-is-this-a-map.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal_dark$bg)
  p
  # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2, col = "white")
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal_dark)
dev.off()
