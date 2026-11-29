library(here)
library(patchwork)

source(here("R", "00-basemap.R"))

# Same 4 km buffer as used for the cathedral basemap
circle <- koelnmap_extent("cathedral")

p_cathedral <- koelnmap_basemap("cathedral")

# Greyscale locator map with the circle marked
p_city <- koelnmap_basemap("city", pal = koelnmap_pal_grey, context = FALSE) +
  geom_sf(data = circle, fill = alpha(koelnmap_pal$cat[2], 0.12),
          col = koelnmap_pal$cat[2], linewidth = 0.5) +
  theme(
    plot.background = element_rect(fill = NA, color = NA)
  )
  
p <- p_cathedral +
  inset_element(
    p_city, 
    # right - left = 0.290 | top - bottom = 0.300
    left = 0.62, bottom = 0.95, right = 0.95, top = 1.3,
    align_to = "panel"
  ) +
  plot_annotation(
    title = "Cologne mapped by volunteers",
    subtitle = "Streets, railways, green spaces and water 
    4 km around Cologne Cathedral as mapped in OpenStreetMap",
    caption = osm_attribution,
    theme = koelnmap_theme() + 
      theme(
      plot.title = element_textbox(width = 0.6),
      plot.subtitle = element_textbox(width = 0.6),
      plot.caption = element_textbox(margin = margin(t = 0, b = 20))
      )
  )
koelnmap_save(p, here("plots", "21-osm.png"))
