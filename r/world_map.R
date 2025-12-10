################################################################################
# POLI 281 — World Human Rights Map
# Script: world_map.R
# Author: Lindsey Torres
# Purpose: Creates a world map of human rights scores using the 
#          CIRIGHTS data set, filtered to 2022
# Data: data/CIRIGHTS.csv
################################################################################

########################################
# Packages -----------------------------
########################################

# Install packages once (in the console only):
# install.packages(c("maps", "tidyverse"))

library(maps)
library(tidyverse)

########################################
# Load & Prepare Data ------------------
########################################

# Assumes repo structure:
# POLI281-Portfolio/
#   data/CIRIGHTS.csv
#   R/world_map.R

dat <- read.csv("data/CIRIGHTS.csv")

# Filter to the year 2022
dat2 <- dat %>%
  filter(year == 2022)

# Load world polygon data
world_map <- map_data("world")

########################################
# Initial Map (Base Version) -----------
########################################

ggplot(dat2) +
  geom_map(aes(map_id = country, fill = overall), map = world_map) +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    color = "black",
    fill = NA
  ) +
  coord_fixed()

########################################
# Remove Background Grid ---------------
########################################

ggplot(dat2) +
  geom_map(aes(map_id = country, fill = overall), map = world_map) +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    color = "black",
    fill = NA
  ) +
  coord_fixed() +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.background = element_blank()
  )

########################################
# Legend at Bottom ---------------------
########################################

ggplot(dat2) +
  geom_map(aes(map_id = country, fill = overall), map = world_map) +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    color = "black",
    fill = NA
  ) +
  coord_fixed() +
  theme_void() +
  labs(fill = "Human Rights Score") +
  theme(legend.position = "bottom")

########################################
# Remove Country Outlines --------------
########################################

ggplot(dat2) +
  geom_map(aes(map_id = country, fill = overall), map = world_map) +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    color = NA,
    fill = NA
  ) +
  coord_fixed() +
  theme_void() +
  labs(fill = "Human Rights Score") +
  theme(legend.position = "bottom")

########################################
# Adds Color Scheme (Final Map) --------
########################################

ggplot(dat2) +
  geom_map(aes(map_id = country, fill = overall), map = world_map) +
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    color = NA,
    fill = NA
  ) +
  coord_fixed() +
  theme_void() +
  labs(fill = "Human Rights Score") +
  theme(legend.position = "bottom") +
  scale_fill_gradient(
    low = "#FFE0EC",   
    high = "#C2185B", 
    na.value = "grey80"
  )

