
# Notes ----
# Set up script and initial data download for comparing past to present with LANDFIRE data
# Randy Swaty for Christina Dennis
# Used EPA Level 4 Ecoregion 'Southeastern Wisconsin Savannah and Till Plain' for this example
# May 20, 2026


# Dependencies ----

# load packages

library(maps)
library(rlandfire)
library(sf)
library(terra)
library(tidyverse)

# read in and quick plot AOI shapefile
shp <- st_read("inputs/wi_sav_till_plains.shp") %>% 
  st_transform(crs = 5070) %>%
  st_union() %>%
  st_sf()

vect(shp)

us <- st_as_sf(map("state", plot = FALSE, fill = TRUE))
us <- st_transform(us, 5070)

plot(st_geometry(us), col = "#cdcfd4", border = "white")
plot(shp, add = TRUE, col = "#405e9c", border = "#405e9c", lwd = 2)


# Download LANDFIRE Biophysical Settings, Succession Class and Existing Vegetation Type data for AOI ----

aoi <- getAOI(shp)

products <-  c("LF2020_BPS", "LF2024_SClass", "LF2024_EVT")  
projection <- 5070  
resolution <- 30
email <- "rswaty@tnc.org" # REPLACE WITH YOUR E-MAIL ADDRESS PLEASE! 

# R specific arguments
save_file <- tempfile(fileext = ".zip")

# call API
ncal <- landfireAPIv2(
  products, 
  aoi, 
  projection, 
  resolution, 
  path = save_file,
  email = email)


# Manage that downloaded data.  Will likely land in a temp folder somewhere.  We want it in the 'inputs' subdirectory. ----

# define the destination path
dest_file <- file.path("inputs", "landfire_data.zip")

# move and rename the file
file.rename(save_file, dest_file)

# create a temporary directory for unzipping
temp_dir <- tempfile()
dir.create(temp_dir)

# unzip the file into the temporary directory
unzip(dest_file, exdir = temp_dir)

# get the list of unzipped files
unzipped_files <- list.files(temp_dir, full.names = TRUE)

# rename each unzipped file to "landfire_data" with its full original extension
for (file in unzipped_files) {
  file_name <- basename(file)
  file_extension <- sub("^[^.]*", "", file_name)  # Extract the full extension
  new_file_path <- file.path("inputs", paste0("landfire_data", file_extension))
  file.rename(file, new_file_path)
}

# clean up the temporary directory
unlink(temp_dir, recursive = TRUE)


# Check ----

# there should be a 'landfire_data.zip" in your 'inputs' subdirectory.  If not, good luck :)




