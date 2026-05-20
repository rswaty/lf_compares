


library(sf)
library(terra)
library(tidyverse)

# rasters
bps_aoi <- rast("outputs/bps_aoi.tif")
evt_aoi <- rast("outputs/evt_aoi.tif")

# raw attribute tables
bps_att <- read.csv("outputs/bps_aoi_attributes.csv")
evt_att <- read.csv("outputs/evt_aoi_attributes.csv")

# crosstab
r <- c(bps_aoi, evt_aoi)

tab <- as.data.frame(crosstab(r, long = TRUE))
colnames(tab) <- c("BPS_MODEL", "EVT_NAME", "freq")

# ---- 1. BPS_NAME x EVT_NAME ----

bps_evt_name <- tab |>
  left_join(
    bps_att |>
      select(BPS_MODEL, BPS_NAME),
    by = "BPS_MODEL")  |>
  group_by(BPS_NAME, EVT_NAME) |>
  summarize(freq = sum(freq), .groups = "drop") |>
  rename(COUNT = freq) |>
  mutate(ACRES = round(COUNT*0.22239))

# ---- 2. GROUPVEG x EVT_PHYS ----

bps_evt_grouped <- tab |>
  left_join(
    bps_att |>
      select(BPS_MODEL, GROUPVEG),
    by = "BPS_MODEL") |>
  left_join(
    evt_att |>
      select(EVT_NAME, EVT_PHYS),
    by = "EVT_NAME") |>
  rename(COUNT = freq) |>
  mutate(
    GROUPVEG = paste("BPS", GROUPVEG),
    EVT_PHYS = paste("EVT", EVT_PHYS),
    ACRES = round(COUNT * 900 / 4046.8564224)) |>
  drop_na(GROUPVEG, EVT_PHYS) |>
  group_by(GROUPVEG, EVT_PHYS) |>
  summarize(
    COUNT = sum(COUNT),
    ACRES = sum(ACRES),
    .groups = "drop")

# write
write.csv(bps_evt_name, "outputs/bps_evt_name.csv", row.names = FALSE)
write.csv(bps_evt_grouped, "outputs/bps_evt_grouped.csv", row.names = FALSE)





