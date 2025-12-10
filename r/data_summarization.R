################################################################################
# POLI 281 — Data Summarization
# Script: data_summarization.R
# Author: Lindsey Torres
# Purpose: Use dplyr/tidyverse to summarize traffic stop data by race, year,
#          and officer, focusing on search rates and disparities.
# Data: data/Stops.csv
################################################################################

########################################
# Packages -----------------------------
########################################

# If needed, install:
# install.packages("tidyverse")

library(tidyverse)

#### Load the Data ####
# Assumes your repo is structured like:
# POLI281-Portfolio/
#   data/FullANES.csv
#   R/advanced_regression.R

stops <- read.csv("data/Stops.csv")

# Ensure searchoccur is numeric (0/1 indicator)
stops <- stops %>%
  mutate(searchoccur = as.numeric(searchoccur))

############################################################################
# Part 1: Summarizing Stop Types by Race ----------------------------------
############################################################################

# 1A. Filter data for white and Black drivers
white_stops <- stops %>%
  filter(race == "White")

black_stops <- stops %>%
  filter(race == "Black")

# 1B. Group by stop purpose
white_stops <- white_stops %>%
  group_by(purpose)

black_stops <- black_stops %>%
  group_by(purpose)

# 1C. Summarize average probability of a search (mean of 0/1)
white_stops <- white_stops %>%
  summarise(white_pct = mean(searchoccur, na.rm = TRUE))

black_stops <- black_stops %>%
  summarise(black_pct = mean(searchoccur, na.rm = TRUE))

# 2. Join white and Black stop summaries
combined <- full_join(white_stops, black_stops, by = "purpose")

# 4. Ratio of Black search rate to white search rate
combined <- combined %>%
  mutate(ratio = black_pct / white_pct)

############################################################################
# Part 2: Summarizing Stops by Year and Race ------------------------------
############################################################################

# 5. Summarize stops by year and race (Black or White only)
by_year <- stops %>%
  filter(race %in% c("White", "Black")) %>%
  group_by(year, race) %>%
  summarise(rate = mean(searchoccur, na.rm = TRUE), .groups = "drop")

# 6. Dimensions of by_year (for reference)
dim(by_year)   # e.g., 24 rows, 3 columns

############################################################################
# Part 3: Summarizing Stops by Officer ------------------------------------
############################################################################

# 7A. White drivers: officers included in Figure 3
by_officer_w <- stops %>%
  filter(InFigure3 == TRUE, race == "White") %>%
  group_by(officerid) %>%
  summarise(pct_w = mean(searchoccur, na.rm = TRUE), .groups = "drop")

# 7B. Black drivers: officers included in Figure 3
by_officer_b <- stops %>%
  filter(InFigure3 == TRUE, race == "Black") %>%
  group_by(officerid) %>%
  summarise(pct_b = mean(searchoccur, na.rm = TRUE), .groups = "drop")

# 8. Combine white and Black summaries by officer
combined2 <- full_join(by_officer_w, by_officer_b, by = "officerid")

# 9. Keep officers where at least one rate is non-zero
combined3 <- combined2 %>%
  filter(pct_w != 0 | pct_b != 0)

# 10. Flag officers with large racial discrepancies in search rates
combined3 <- combined3 %>%
  mutate(discrepant = (pct_w / pct_b > 2) | (pct_b / pct_w > 2))

# `discrepant` == TRUE for officers whose search rate for one race is
# more than twice the rate for the other race.
