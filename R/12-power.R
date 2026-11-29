library(tidyverse)
library(sf)
library(here)
library(terra)
library(osmdata)

wms_url <- "https://www.wms.nrw.de/geobasis/wms_nw_dop"
layer <- "nw_dop_rgb"
bbox <- c(xmin = 6.25, ymin = 50.70, xmax = 7.20, ymax = 51.20)
res_m    <- 10
out_file <- "dop_nrw.tif"

bbox_utm <- st_bbox(
  st_transform(st_as_sfc(st_bbox(bbox, crs = 4326)), 25832)
)
# Snap to the pixel grid so pixels align with the source data
bbox_utm[c("xmin", "ymin")] <- floor(bbox_utm[c("xmin", "ymin")] / res_m) * res_m
bbox_utm[c("xmax", "ymax")] <- ceiling(bbox_utm[c("xmax", "ymax")] / res_m) * res_m

size_x <- round((bbox_utm["xmax"] - bbox_utm["xmin"]) / res_m)
size_y <- round((bbox_utm["ymax"] - bbox_utm["ymin"]) / res_m)

# ---- GDAL WMS service description -------------------------------------------
xml <- sprintf('
<GDAL_WMS>
  <Service name="WMS">
    <Version>1.3.0</Version>
    <ServerUrl>%s?</ServerUrl>
    <CRS>EPSG:25832</CRS>
    <ImageFormat>image/png</ImageFormat>
    <Layers>%s</Layers>
    <Styles></Styles>
  </Service>
  <DataWindow>
    <UpperLeftX>%f</UpperLeftX>
    <UpperLeftY>%f</UpperLeftY>
    <LowerRightX>%f</LowerRightX>
    <LowerRightY>%f</LowerRightY>
    <SizeX>%d</SizeX>
    <SizeY>%d</SizeY>
  </DataWindow>
  <Projection>EPSG:25832</Projection>
  <BandsCount>3</BandsCount>
  <BlockSizeX>1024</BlockSizeX>
  <BlockSizeY>1024</BlockSizeY>
  <MaxConnections>4</MaxConnections>
  <ZeroBlockHttpCodes>204,404</ZeroBlockHttpCodes>
</GDAL_WMS>',
  wms_url, layer,
  bbox_utm["xmin"], bbox_utm["ymax"], bbox_utm["xmax"], bbox_utm["ymin"],
  as.integer(size_x), as.integer(size_y)
)

# GDAL only recognises the file if it *starts* with <GDAL_WMS>,
# so strip the leading newline/whitespace.
xml <- trimws(xml)

xml_file <- tempfile(fileext = ".xml")
writeLines(xml, xml_file)

# ---- Download & write GeoTIFF -------------------------------------------------

gdal_utils(
  "translate", source = xml_file, destination = out_file,
  options = c("-of", "GTiff",
              "-co", "COMPRESS=DEFLATE", "-co", "TILED=YES",
              "-co", "BIGTIFF=IF_SAFER")
)
if (!file.exists(out_file)) {
  stop("GDAL did not write ", out_file,
       ". Try terra::rast(xml_file) to see the GDAL error message.")
}

r <- rast(out_file)


# Get mines from OSM
mines <- opq(bbox, timeout = 600) |>
  add_osm_feature(key = "landuse", value = "quarry") |>
  osmdata_sf()

mines_polys <- dplyr::bind_rows(
  mines$osm_polygons,
  st_cast(mines$osm_multipolygons, "MULTIPOLYGON")
) |>
  st_transform(25832)

# keep only the large ones
mines_polys$area_km2 <- as.numeric(st_area(mines_polys)) / 1e6
mines_polys_large <- mines_polys |> 
  filter(area_km2 > 5 | str_detect(name, "Tagebau"))
mines_polys_large |> 
  select(name, area_km2)

ggplot(mines_polys_large) + geom_sf()

# Transform to SpatVector 
mines_polys_large_v <- vect(mines_polys_large) |>
  project(crs(r)) |>
  crop(ext(r))


koeln_shape <- koelnmap_extent("city")
st_area(koeln_shape) / 1000^2


# Map
ragg::agg_png(here("plots", "12-power.png"), width = 1080 * 2, height = 1350 * 2,
                res = 150 * 2, background = koelnmap_pal_grey$bg)
  plotRGB(r)
  

  plot(mines_polys_large_v, add = TRUE, col = NA, 
    border = "#f2e600", # koelnmap_pal$cat[2], 
    lwd = 2)
  # text(centroids(v), 
  #   labels = str_remove(mines_polys_large_v$name, "Braunkohle-Tagebau"),
  #   col = "black", halo = TRUE, cex = 1.2, family = "Instrument Sans", font = 2
  # )
  plot(koeln_shape, add = TRUE, col = NA, border = "#19f7f4", lwd = 2)
  
   # Footer
  grid.lines(
    x = c(0.05, 0.95), y = unit(40 / 150, "in"),
    gp = gpar(lwd = 0.2)
  )
  koelnmap_draw_footer(koelnmap_footer, y = unit(20 / 150, "in"), pal = koelnmap_pal_grey)

dev.off()
