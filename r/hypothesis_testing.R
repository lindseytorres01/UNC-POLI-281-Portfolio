################################################################################
# POLI 281 — Human Rights Hypothesis Testing
# Script: hypothesis_testing.R
# Author: Lindsey Torres
# Purpose: Conduct variance tests, paired t-tests, ANOVA, and visualizations 
#          to analyze human rights scores across time and region using CIRIGHTS data.
# Data: data/CIRIGHTS.csv
################################################################################

########################################
# Packages and Data --------------------
########################################

# If tidyverse isn't installed yet, run this once in the console:
# install.packages("tidyverse")

library(tidyverse)

# Load dataset
  #   Assumes your repo is structured like:
  #   POLI281-Portfolio/
  #   data/CIRIGHTS.csv
  #   R/hypothesis_testing.R

cirights <- read.csv("data/CIRIGHTS.csv")

# Remove countries with duplicate rows in the source data
cirights <- cirights %>%
  filter(!country %in% c("Kosovo", "Montenegro", "Serbia", "South Sudan"))

########################################
# Question 1 — Variance Test -----------
########################################

# Research question:
# Have overall human rights practices changed from 2005 to 2022?

ciri522 <- cirights %>%
  filter(year %in% c(2005, 2022))

# Variance test
var_test <- var.test(overall ~ factor(year), data = ciri522)
var_test
# If p-value > .05 → var.equal = TRUE in t-test
# If p-value < .05 → var.equal = FALSE

########################################
# Question 2 — Data Prep for Paired Test
########################################

# Create 2005 dataset
ciri2005 <- cirights %>%
  filter(year == 2005) %>%
  select(country, overall) %>%
  rename(overall2005 = overall)

# Create 2022 dataset
ciri2022 <- cirights %>%
  filter(year == 2022) %>%
  select(country, overall) %>%
  rename(overall2022 = overall)

# Merge into one dataset for paired test
ciri <- full_join(ciri2005, ciri2022, by = "country")

########################################
# Question 3 — Paired T-test -----------
########################################

t_test_results <- t.test(
  ciri$overall2005,
  ciri$overall2022,
  paired    = TRUE,
  var.equal = TRUE   # from variance test result above
)

t_test_results
# If p < .05 → significant change over time.

########################################
# Question 4 — Histogram Comparison ----
########################################

ciri522$year <- as.factor(ciri522$year)

ggplot(ciri522, aes(x = overall, fill = year)) +
  geom_histogram(
    position = "dodge",
    color    = "white",
    bins     = 20
  ) +
  scale_fill_manual(values = c("2005" = "#F48FB1", "2022" = "#D81B60")) +
  labs(
    title = "Distribution of Human Rights Scores in 2005 vs 2022",
    x     = "Overall Human Rights Score",
    y     = "Count",
    fill  = "Year"
  ) +
  theme_minimal(base_size = 14)

########################################
# Question 5 — Human Rights by Region --
########################################

cirights2022 <- cirights %>%
  filter(year == 2022) %>%
  mutate(region = as.factor(region))

########################################
# Question 6 — ANOVA -------------------
########################################

anova_results <- aov(overall ~ region, data = cirights2022)
summary(anova_results)
# If p < .05 → at least one region differs significantly.

########################################
# Question 7 — Bar Graph by Region -----
########################################

overall_by_region <- cirights2022 %>%
  group_by(region) %>%
  summarise(mean_overall = mean(overall, na.rm = TRUE))

ggplot(overall_by_region,
       aes(x = reorder(region, mean_overall), y = mean_overall)) +
  geom_col(fill = "#F06292") +             
  coord_flip() +
  geom_text(
    aes(label = round(mean_overall, 2)),
    hjust = -0.1,
    size  = 4
  ) +
  expand_limits(y = max(overall_by_region$mean_overall) * 1.1) +
  labs(
    title = "Average Human Rights Score by Region (2022)",
    x     = "Region",
    y     = "Average Human Rights Score"
  ) +
  theme_minimal(base_size = 14)

