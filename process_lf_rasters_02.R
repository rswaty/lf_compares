
# Notes ----
# Process already downloaded LANDFIRE rasters-clip/mask, build sttribute tables, write to 'outputs' subdirectory
# Randy Swaty for Christina Dennis
# Used EPA Level 4 Ecoregion 'Southeastern Wisconsin Savannah and Till Plain' for this example
# May 20, 2026
# This gets long and messy, but should run quickly
# Note-I crop and mask stacked raster so it retains CONUS for each input raster until each file is written out-can be confusing.  


# Dependencies ----

# load packages
library(foreign)
library(maps)
library(sf)
library(terra)
library(tidyverse)

# read in and quick plot AOI shapefile
shp <- st_read("inputs/wi_sav_till_plains.shp") |> 
  st_transform(crs = 5070) |>
  st_union() |>
  st_sf()

vect(shp)

us <- st_as_sf(map("state", plot = FALSE, fill = TRUE))
us <- st_transform(us, 5070)

plot(st_geometry(us), col = "#cdcfd4", border = "white")
plot(shp, add = TRUE, col = "#405e9c", border = "#405e9c", lwd = 2)

# load conus-wide LANDFIRE attribute tables for joining later

bps_url <- "https://landfire.gov/sites/default/files/CSV/LF2016/LF16_BPS.csv" # will likely get warning, but it's OK
bps_conus_atts <- read.csv(bps_url)

evt_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVT.csv" # will likely get warning, but it's OK
evt_conus_atts <- read.csv(evt_url)

scl_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_SClass.csv"
scl_conus_atts <- read.csv(scl_url)

# Read in, crop/mask and split downloaded LANDFIRE data ----

# load in downloaded LANDFIRE tif
stacked_rasters <- rast("inputs/landfire_data.tif")

clip_mask_stack <- stacked_rasters |>
  crop(shp) |>
  mask(shp)

# "split" downloaded raster into separate layers
for(lyr in names(clip_mask_stack)) assign(lyr, clip_mask_stack[[lyr]])

# plot one for fun, kinda meaningless as is
plot(LF2020_BPS_CONUS)

# Build Attribute Table and write files for BpS data ----

# terra stuff :)
levels(LF2020_BPS_CONUS)[[1]] <- bps_conus_atts
activeCat(LF2020_BPS_CONUS) <- "VALUE"

# build attribute table for AOI
bps_aoi_atts <- as.data.frame(freq(LF2020_BPS_CONUS)) |>
  filter(!is.na(value)) |>
  mutate(value = as.integer(value)) |>
  rename(VALUE = value, Freq = count) |>
  left_join(cats(LF2020_BPS_CONUS)[[1]], by = "VALUE") |>
  mutate(
    ACRES = round((Freq * 900 / 4046.86), 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 3)
  ) |>
  arrange(desc(REL_PERCENT))

# write raster and supporting files
writeRaster(LF2020_BPS_CONUS, "outputs/bps_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),
            datatype = "INT2S",
            overwrite = T)

write.dbf(bps_aoi_atts, "outputs/bps_aoi.tif.vat.dbf")

write.csv(bps_aoi_atts, "outputs/bps_aoi_attributes.csv")

# QGIS color file for charts and map legend

summary_bps_name <- bps_aoi_atts |>
  subset(BPS_NAME != "Open Water" & BPS_NAME != "Barren-Rock/Sand/Clay") |>
  group_by(BPS_NAME) |>
  summarise(bps_name_totals = sum(REL_PERCENT)) |>
  ungroup()

top_groups <- summary_bps_name |>
  filter(bps_name_totals >= 1)

filtered_bps_name_groups <- bps_aoi_atts |>
  filter(BPS_NAME %in% top_groups$BPS_NAME)

bps_color_file <- filtered_bps_name_groups |>
  add_column(z = 255) |>
  dplyr::select(
    VALUE,
    R,
    G,
    B,
    z,
    BPS_NAME)  |>
  arrange(BPS_NAME) 

## way to remove geographies to shorten names-just example.  May not be complete for this AOI.

geographies <- c(
  "Boreal ",
  "Central Interior and Appalachian ",
  "Great Lakes ",
  "Laurentian ",
  "Laurentian-Acadian ",
  "North-Central Interior ")

bps_color_file$BPS_NAME <- gsub(paste(geographies, collapse = "|"), "", bps_color_file$BPS_NAME)

# write for use in QGIS
write.table(bps_color_file, file = "outputs/bps_color_file.txt", sep = ",",
            row.names = FALSE, col.names = FALSE, quote = FALSE)


# Build Attribute Table and write files for EVT data ----

levels(LF2024_EVT_CONUS)[[1]] <- evt_conus_atts
activeCat(LF2024_EVT_CONUS) <- "VALUE"

evt_aoi_atts <- values(LF2024_EVT_CONUS, dataframe = T, na.rm = T) |>
  table(dnn = "VALUE") |>
  as.data.frame() |>
  mutate_all(as.character) |>
  mutate_all(as.integer) |>
  left_join(cats(LF2024_EVT_CONUS)[[1]], by = "VALUE") |>
  filter(Freq != 0) |>
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100) 

# write raster and supporting files
writeRaster(LF2024_EVT_CONUS, "outputs/evt_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),
            datatype = "INT2S",
            overwrite = TRUE)
write.dbf(evt_aoi_atts, "outputs/evt_aoi.tif.vat.dbf")

write.csv(evt_aoi_atts, "outputs/evt_aoi_attributes.csv")


##  color file for use in QGIS    
evt_color_file <- evt_aoi_atts |>
  subset(EVT_NAME != "Open Water" & EVT_NAME != "Barren-Rock/Sand/Clay") |>
  top_n(n = 10, wt = REL_PERCENT) |>
  add_column(z = 255) |>
  dplyr::select(VALUE,
                R,
                G,
                B,
                z,
                EVT_NAME)

write.table(evt_color_file , file = "outputs/evt_color_file .txt", sep = ",",
            row.names = FALSE, col.names = FALSE, quote = FALSE)   


# Build Attribute Table and write files for Succession Class data ----

levels(LF2024_SClass_CONUS)[[1]] <- scl_conus_atts
activeCat(LF2024_SClass_CONUS) <- "VALUE"

scls_aoi_atts <- values(LF2024_SClass_CONUS, dataframe = T, na.rm = T) |>
  table(dnn = "VALUE") |>
  as.data.frame() |>
  mutate_all(as.character) |>
  mutate_all(as.integer) |>
  left_join(cats(LF2024_SClass_CONUS)[[1]], by = "VALUE") |>
  filter(Freq != 0) |>
  mutate(ACRES = round((Freq * 900 / 4046.86), 0),
         REL_PERCENT = round((Freq / sum(Freq)), 3) * 100) 

# write raster and supporting files

writeRaster(LF2024_SClass_CONUS, "outputs/scls_aoi.tif",
            gdal = c("COMPRESS=NONE", "TFW=YES"),
            datatype = "INT2S",
            overwrite = T)
write.dbf(scls_aoi_atts, "outputs/scls_aoi.tif.vat.dbf")

write.csv(scls_aoi_atts, "outputs/scls_aoi_attributes.csv")



