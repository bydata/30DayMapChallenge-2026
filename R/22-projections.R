library(tidyverse)
library(sf)
library(cartogram)
library(ggtext)
library(here)

#' Source: Stadt Köln, Statistischer Datenkatalog (residents' register),
#' https://offenedaten-koeln.de/dataset/statistischer-datenkatalog-koeln

source(here("R", "00-basemap.R"))

pal <- koelnmap_pal

# ---- Data -------------------------------------------------------------------

stadtteile <- read_sf(here("data", "stadtteile", "Stadtteil.shp")) |>
  st_transform(crs) |>
  st_make_valid() |>
  select(nummer, name, stbezirk)

# Population per Stadtteil from the Statistischer Datenkatalog
pop_year <- "2024"
filepath_katalog <- here("data", "Stadt_Koeln_Statistischer_Datenkatalog_0.xlsx")
if (!file.exists(filepath_katalog)) {
  download.file(
    "https://www.offenedaten-koeln.de/sites/default/files/uploaded_resources/Stadt_K%C3%B6ln_Statistischer%20Datenkatalog_0.xlsx",
    filepath_katalog, mode = "wb")
}
stadtteile_pop <- readxl::read_excel(filepath_katalog, sheet = "Daten") |>
  filter(Raumebene == "Stadtteile", Jahr == pop_year) |>
  transmute(
    nummer = str_extract(Raum, "^\\d+"),
    pop = `A0025A - Einwohner*innen, gesamt`
  )

stadtteile <- stadtteile |>
  left_join(stadtteile_pop, by = "nummer") |>
  mutate(
    area_km2 = as.numeric(st_area(geometry)) / 1e6,
    density = pop / area_km2
  )

stopifnot(!anyNA(stadtteile$pop))
message("Total population: ", format(sum(stadtteile$pop), big.mark = ","))

# ---- Dorling cartogram ------------------------------------------------------

dorling <- cartogram_dorling(
  stadtteile, weight = "pop", k = 2, m_weight = 0.25,
  itermax = 2000)

dorling <- dorling |>
  mutate(r = sqrt(as.numeric(st_area(geometry)) / pi))

# ---- Labels -----------------------------------------------------------------

# Approximate page scale: available panel size (mm) / extent of the circles (m)
bb <- st_bbox(dorling)
mm_per_m <- min(170 / (bb["xmax"] - bb["xmin"]), 165 / (bb["ymax"] - bb["ymin"]))

# Labels sized to fit their circle
dorling_labels <- dorling |>
  st_centroid() |>
  mutate(
    name_full = name,
    name = recode_values(
      name,
      "Bayenthal" ~ "Bayen-\nthal",
      "Bickendorf" ~ "Bicken-\ndorf",
      "Bilderstöckchen" ~ "Bilder-\nstöckchen",
      "Blumenberg" ~ "Blumen-\nberg",
      "Braunsfeld" ~ "Brauns-\nfeld",
      "Buchforst" ~ "Buch-\nforst",
      "Buchheim" ~ "Buch-\nheim",
      "Chorweiler" ~ "Chor-\nweiler",
      "Dellbrück" ~ "Dell-\nbrück",
      "Dünnwald" ~ "Dünn-\nwald",
      "Ehrenfeld" ~ "Ehren-\nfeld",
      "Elsdorf" ~ "Els-\ndorf",
      "Ensen" ~ "En-\nsen",
      "Finkenberg" ~ "Finken-\nberg",
      "Flittard" ~ "Flit-\ntard",
      "Fühlingen" ~ "Füh-\nlingen",
      "Godorf" ~ "Go-\ndorf",
      "Gremberghoven" ~ "Gremberg-\nhoven",
      "Grengel" ~ "Gren-\ngel",
      "Hahnwald" ~ "Hahn-\nwald",
      "Heimersdorf" ~ "Heimers-\ndorf",
      "Höhenberg" ~ "Höhen-\nberg",
      "Höhenhaus" ~ "Höhen-\nhaus",
      "Holweide" ~ "Hol-\nweide",
      "Immendorf" ~ "Immen-\ndorf",
      "Junkersdorf" ~ "Junkers-\ndorf",
      "Klettenberg" ~ "Kletten-\nberg",
      "Langel" ~ "Lan-\ngel",
      "Libur" ~ "Li-\nbur",
      "Lindenthal" ~ "Linden-\nthal",
      "Lindweiler" ~ "Lind-\nweiler",
      "Longerich" ~ "Longe-\nrich",
      "Lövenich" ~ "Löve-\nnich",
      "Marienburg" ~ "Marien-\nburg",
      "Mauenheim" ~ "Mauen-\nheim",
      "Merheim" ~ "Mer-\nheim",
      "Merkenich" ~ "Merke-\nnich",
      "Meschenich" ~ "Mesche-\nnich",
      "Mülheim" ~ "Mül-\nheim",
      "Müngersdorf" ~ "Müngers-\ndorf",
      "Neubrück" ~ "Neu-\nbrück",
      "Neuehrenfeld" ~ "Neu-\nehrenfeld",
      "Ossendorf" ~ "Ossen-\ndorf",
      "Ostheim" ~ "Ost-\nheim",
      "Raderberg" ~ "Rader-\nberg",
      "Raderthal" ~ "Rader-\nthal",
      "Rodenkirchen" ~ "Roden-\nkirchen",
      "Rondorf" ~ "Ron-\ndorf",
      "Seeberg" ~ "See-\nberg",
      "Stammheim" ~ "Stamm-\nheim",
      "Urbach" ~ "Ur-\nbach",
      "Vogelsang" ~ "Vogel-\nsang",
      "Wahnheide" ~ "Wahn-\nheide",
      "Weiden" ~ "Wei-\nden",
      "Weidenpesch" ~ "Weiden-\npesch",
      "Westhoven" ~ "West-\nhoven",
      "Widdersdorf" ~ "Widders-\ndorf",
      "Worringen" ~ "Wor-\nringen",
      "Zollstock" ~ "Zoll-\nstock",
      "Zündorf" ~ "Zün-\ndorf",
      default = name
    ),
    name_lines = str_replace(name, "/", "/\n"),
    label = paste0(name_lines, "\n", scales::number(pop / 1000, accuracy = 1), "k"),
    n_chars = map_int(str_split(name_lines, "\n"), \(x) max(nchar(x))),
    n_lines = str_count(label, "\n") + 1,
    d_mm = 2 * r * mm_per_m * 0.78,
    size = pmin(d_mm / (0.62 * n_chars), d_mm / (1.3 * n_lines), 4.2),
    inside = size >= 1.3
  ) 

# Bubbles too small for an inside label get an outside label with a leader
# line. All other bubbles get an empty label so the repelled labels avoid them.
dorling_labels_outside <- dorling_labels |>
  mutate(
    label = ifelse(
      inside, "",
      paste0(name_full, " ", scales::number(pop / 1000, accuracy = 1), "k")),
    point_size = 2 * r * mm_per_m * 1.4,
    nudge_x = if_else(name_full == "Gremberghoven", 1800, 0),
    nudge_y = 0
  )
dorling_labels <- filter(dorling_labels, inside)


p <- ggplot() +
  geom_sf(
    data = dorling,
    aes(fill = density),
    col = pal$bg, linewidth = 0.4) +
  geom_sf_text(
    data = dorling_labels,
    aes(
      label = label, size = size,
      col = density < 4000
    ),
    family = paste(font, "SemiBold"), lineheight = 0.85) +
  ggrepel::geom_text_repel(
    data = dorling_labels_outside,
    aes(
      label = label, geometry = geometry, point.size = point_size
    ),
    stat = "sf_coordinates",
    size = 2.1, col = pal$ink, family = paste(font, "SemiBold"),
    segment.size = 0.2, segment.color = pal$ink,
    min.segment.length = 0, box.padding = 0.25, point.padding = 0.15,
    bg.color = pal$bg, bg.r = 0.12,
    nudge_x = dorling_labels_outside$nudge_x,
    nudge_y = dorling_labels_outside$nudge_y,
    force = 3, force_pull = 0.5, max.overlaps = Inf, seed = 22
  )+
  scale_size_identity() +
  scale_fill_viridis_c(
    option = "D", begin = 0.05, end = 0.9,
    trans = "sqrt", breaks = c(500, 2500, 5000, 10000, 15000),
    labels = scales::label_number(big.mark = ","),
    name = "Population density (inhabitants per km<sup>2</sup>, log scale)",
    guide = guide_colorbar(title.position = "top")
  ) +
  scale_colour_manual(
    values = c("TRUE" = "white", "FALSE" = pal$ink),
    guide = "none"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Population Bubbles",
    subtitle = paste0("Each of Cologne's 86 districts is a circle sized by its population
    (", pop_year, ")"),
    caption = "**Source:** Stadt Köln, Amt für Stadtentwicklung und Statistik
    (Statistischer Datenkatalog, Stadtteile)"
  ) +
  koelnmap_theme(pal = pal) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.4, 0.95),
    legend.direction = "horizontal",
    legend.key.width = unit(16, "mm"),
    legend.key.height = unit(2.5, "mm"),
    legend.title = element_markdown(size = 10),
    # plot.subtitle = element_textbox(margin = margin(t = 6, b = 20)),
    plot.caption = element_textbox(margin = margin(t = 0, b = 20))
  )
koelnmap_save(p, here("plots", "22-projections.png"))
