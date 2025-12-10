################################################################################
# POLI 281 — Data Visualization
# Script: data_visualization.R
# Author: Lindsey Torres
# Purpose: Create histograms and scatterplots for corruption, taxation, and income
#          using 2015 cross-national data.
# Data: data/Crossnational.csv
################################################################################

########################################
# Packages -----------------------------
########################################

# If needed, install:
# install.packages(c("dplyr", "ggplot2"))

library(dplyr)
library(ggplot2)

#### Load the Data ####
# Assumes your repo is structured like:
# POLI281-Portfolio/
#   data/Crossnational.csv
#   R/data_visualization.R

xnat <- read.csv("data/Crossnational.csv")

# Filter for 2015
xnat_2015 <- xnat %>% 
  filter(year == 2015)

########################################
# 1. Histogram of Corruption -----------
########################################

ggplot(xnat_2015, aes(x = corruption)) +
  geom_histogram(
    bins = 10,
    color = "black",
    fill  = "#F48FB1"   
  ) +
  labs(
    title = "Distribution of Corruption Scores (2015)",
    x     = "Corruption Index",
    y     = "Number of Countries"
  ) +
  theme_bw() +
  theme(panel.grid = element_blank())

# Interpretation:
# Most countries are above 0.5, indicating moderate or higher levels of corruption.

########################################
# 2. Scatterplot: Taxation vs Corruption
########################################

ggplot(xnat_2015, aes(x = tax_togdp, y = corruption)) +
  geom_point(
    color = "#D81B60",  
    size  = 4           
  ) +
  labs(
    title = "Taxation and Corruption (2015)",
    x     = "Taxation (% of GDP)",
    y     = "Corruption Index"
  ) +
  xlim(0, 36) +
  theme_bw() +
  theme(panel.grid = element_blank())

# Interpretation:
# Countries with higher taxation tend to be less corrupt.

########################################
# 3. Scatterplot With Regions & Income --
########################################

# A. Subset to remove NA income values
xnat_2015_short <- xnat_2015 %>%
  filter(!is.na(income))

# B. Convert income to an ordered factor
xnat_2015_short <- xnat_2015_short %>%
  mutate(income = factor(
    income,
    levels  = c("Low", "Lower middle", "Upper middle", "High"),
    ordered = TRUE
  ))

# C. Scatterplot with region-specific color

ggplot(xnat_2015_short,
       aes(x = tax_togdp, y = corruption, color = region)) +
  geom_point(size = 3) +
  labs(
    title = "Taxation and Corruption by Region (2015)",
    x     = "Taxation (% of GDP)",
    y     = "Corruption Index",
    color = "Region"
  ) +
  coord_cartesian(xlim = c(0, 36)) +
  theme_bw() +
  theme(panel.grid = element_blank())


# Interpretation:
# Regional patterns emerge—especially European countries,
# which appear less corrupt overall.
