
# Notes ----
# Gotta have a graph
# Randy Swaty for Christina Dennis
# Used EPA Level 4 Ecoregion 'Southeastern Wisconsin Savannah and Till Plain' for this example
# May 20, 2026
# This code is not very reproducible with the colors


library(chorddiag)
library(htmlwidgets)
library(igraph)
library(tidygraph)
library(tidyverse)

# read in data (your new grouped table)
chord_df <- read_csv("outputs/bps_evt_grouped.csv")

# standardize names 
chord_df <- chord_df %>%
  rename(from = GROUPVEG,
         to = EVT_PHYS,
         weight = ACRES)

chord_df <- chord_df %>%
  mutate(
    to = if_else(str_detect(to, "Developed"),
                       "EVT Developed",
                       to)
  ) %>%
  filter(from != "BPS Open Water")

chord_df <- chord_df %>%
  group_by(from, to) %>%
  summarize(
    COUNT = sum(COUNT),
    ACRES = sum(weight),
    .groups = "drop"
  )

# build graph
g <- as_tbl_graph(chord_df, directed = TRUE)

# adjacency matrix (weights = acres)
matrix_df <- as.matrix(as_adjacency_matrix(g, attr = "ACRES"))

# OPTIONAL: reorder rows/cols so BPS on left, EVT on right
# ensures bipartite layout behaves
bps_nodes <- unique(chord_df$from)
evt_nodes <- unique(chord_df$to)

matrix_df <- matrix_df[bps_nodes, evt_nodes, drop = FALSE]

# color palette (you will likely tweak ordering now)
groupColors <- c(
  "#1d4220", # BPS conifer 
  "#fc9d03", # BPS grassland
  "#56bf5f", # BPS hardwood
  "#397d3f", # BPS hardwood-conifer 
  "#7db7c7", # BPS riparian 
  #"#6e4f1e", # BPS shrubland
  
  "#f5e942", # EVT agricultural
  "#397d3f", # EVT conifer-hardwood
  "#7db7c7", # EVT riparian
  "#1d4220", # EVT conifer
  "#b0af9e", # EVT developed
  "#eb4034", # EVT exotic herbaceous
  "#132117", #EVT exotic Tree-shrub
  "#fc9d03", # EVT grassland
  "#56bf5f"
)

# chord diagram
chord <- chorddiag(
  matrix_df,
  type = "bipartite",
  groupColors = groupColors,
  groupnamePadding = 10,
  groupPadding = 3,
  groupnameFontsize = 12,
  showTicks = FALSE,
  margin = 130,
  tooltipGroupConnector = "    &#x25B6;    ",
  chordedgeColor = "#363533"
)

chord

# save
htmlwidgets::saveWidget(
  chord,
  "outputs/chord.html",
  background = "white",
  selfcontained = TRUE
)
