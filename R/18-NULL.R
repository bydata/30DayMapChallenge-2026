library(tidyverse)
library(sf)
library(ggtext)
library(here)
# pak::pkg_install("jslth/z22")
library(z22)
library(marquee)

#' Source:
#' https://www.destatis.de/DE/Themen/Gesellschaft-Umwelt/Bevoelkerung/Zensus2022/_inhalt.html
#' https://github.com/jslth/z22data

source(here("R", "00-basemap.R"))
crs <- 25832

filepath_grid <- here("data", "z22-grid-pop.rds")

# Read grid (full DE grid only once)
if (FALSE) {
  grid_pop <- z22_data("population", year = 2022, res = "100m", as = "sf", all_cells = TRUE)
  write_rds(grid_pop, filepath_grid)
} else {
  grid_pop <- read_rds(filepath_grid)
}

ext <- koelnmap_extent("city")

grid_pop_filtered <- st_crop(grid_pop, st_bbox(st_transform(ext, crs = st_crs(grid_pop))))
write_rds(grid_pop_filtered, here("data", "z22-grid-pop-koeln.rds"))

grid_pop_filtered_shape <- st_intersection(grid_pop_filtered, st_transform(ext, crs = st_crs(grid_pop)))


koelnmap_pal$bg <- "#F6F6F6"
color_null <- "black"
p <- grid_pop_filtered_shape |> 
  ggplot() +
  geom_sf(
    aes(fill = cat_0 == 0),
    shape = 22, col = "white", stroke = 0.1
  ) +
  scale_fill_manual(values = c("FALSE" = color_null, "TRUE" = "white")) +
  guides(fill = "none") +
  labs(
    title = "",
    subtitle = "Populated and unpopulated cells in a 100m grid",
    caption = "**Source:** Destatis, Census 2022 (via {z22} package)"
  ) +
  koelnmap_theme() +
  theme(
    plot.subtitle = element_textbox(margin = margin(t = 20)),
    plot.caption = element_textbox(margin = margin(t = 0, b = 0))
  )
koelnmap_save(p, here("plots", "18-NULL.png"))


ragg::agg_png(here("plots", "18-NULL.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal$bg)
  p

  st <- classic_style(
    body_font = "Instrument Sans",
    base_size = 20,
    color = "black"
  ) |>
  modify_style("unpopulated",
    background    = "white",
    color         = "grey95",
    outline = "black",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.15)),
    border = "grey30",
    border_radius = 5,
    border_width = trbl(1),
    border_type = "solid"
  ) |>
  modify_style("populated",
    background    = "black",
    color         = "white",
    weight        = "bold",
    padding       = trbl(em(0.02), em(0.1)),
    border_radius = 5
  )

  grid.draw(
    marquee_grob(
      "Where {.populated people} live in Cologne 
        and where {.unpopulated nobody} lives", st,
      x = 0.02, y = 0.98,
      width = 0.98
    )
  )

  # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2)
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal)
dev.off()
