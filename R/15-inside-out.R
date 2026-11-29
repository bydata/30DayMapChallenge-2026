library(tidyverse)
library(ggtext)
library(sf)
library(here)

source(here("R", "00-basemap.R"))


restaurants <- koelnmap_load_osm(
    "points",
    "amenity = 'restaurant'"
  )

sushi <- koelnmap_load_osm(
    "points",
    "amenity = 'restaurant' AND (cuisine LIKE '%sushi%' OR name LIKE '%sushi%')"
  )
sushi_koeln <- st_filter(sushi, koelnmap_extent("city"))

p_city_grey <- koelnmap_basemap("city", pal = koelnmap_pal_grey)

p_sushi_koeln <- p_city_grey + 
  geom_sf(
    data = sushi_koeln,
    col = "#33333399", size = 4.2
  ) +
  geom_sf(
    data = sushi_koeln,
    col = "white", size = 4
  ) +
  geom_sf(
    data = sushi_koeln,
    col = "#2c332e", size = 2.5
  ) +
  geom_sf(
    data = sushi_koeln,
    col = "#cdf3af", size = 2
  ) +
  geom_sf(
    data = sushi_koeln,
    col = "#FA8072", size = 1.5
  ) +
  labs(
    title = "Sushi Restaurants in Cologne", 
    subtitle = "",
    caption = paste(
      "*Restaurants with 'sushi' in name or in cuisine information*",
      osm_attribution, sep = "<br><br>")
  )

maki_base_size <- 0.175
legend_maki_center_x <- 0.8
legend_maki_center_y <- 0.8

ragg::agg_png(here("plots", "15-inside-out.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal_grey$bg)
  # Map
  p_sushi_koeln

  # Legend
  grid.points(
  x = unit(legend_maki_center_x, "npc"), 
  y = unit(legend_maki_center_y, "npc"), 
  size = unit(c(maki_base_size), "npc"), pch = 21,
  gp = gpar(fill = "white", col = "#33333399")
  )
  grid.points(
    x = unit(legend_maki_center_x, "npc"), 
    y = unit(legend_maki_center_y, "npc"), 
    size = unit(c(0.65 * maki_base_size), "npc"), pch = 16,
    gp = gpar(col = c("#cdf3af"))
  )
  grid.points(
    x = unit(legend_maki_center_x - 0.01, "npc"), 
    y = unit(legend_maki_center_y - 0.01, "npc"), 
    size = unit(c(0.63 * maki_base_size), "npc"), pch = 16,
    gp = gpar(col = c("#FA8072"))
  )
  grid.points(
    x = unit(legend_maki_center_x, "npc"), 
    y = unit(legend_maki_center_y, "npc"), 
    size = unit(c(0.8 * maki_base_size), "npc"), pch = 21,
    gp = gpar(col = "white", fill = NA, lwd = 12)
  )
  grid.points(
    x = unit(legend_maki_center_x, "npc"), 
    y = unit(legend_maki_center_y, "npc"), 
    size = unit(c(0.65 * maki_base_size), "npc"), pch = 21,
    gp = gpar(col = "#2c332e", fill = NA, lwd = 1.5)
  )
  grid.text(
    label = "1 uramaki =\n1 Sushi restaurant",
    x = unit(0.8, "npc"), y = unit(0.715, "npc"), 
    just = "center", 
    gp = gpar(fontfamily = "Instrument Sans Italic", fontsize = 13, 
    lineheight = 0.9)
  )

  # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2)
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal_grey)
dev.off()