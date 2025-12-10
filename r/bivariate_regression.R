################################################################################
# POLI 281 — Bivariate Regression
# Script: bivariate_regression.R
# Author: Lindsey Torres
# Purpose: Explore bivariate relationships between feeling thermometers for 
#          liberals, conservatives, and the United Nations using ANES 2020 data.
# Data: data/FullANES.csv
################################################################################

########################################
# Packages and Data --------------------
########################################

#### Packages ####

# If you don't have tidyverse installed yet, run this once in the console:
# install.packages("tidyverse")

library(tidyverse)

#### Data ####
# Assumes repo structure:
# POLI281-Portfolio/
#   data/FullANES.csv
#   R/bivariate_regression.R

anes2020 <- read.csv("data/FullANES.csv")

# Create a subset called `anes` with only the feeling thermometer variables:
# - Liberals (V202161)
# - Conservatives (V202164)
# - Big business (V202163)
# - Scientists (V202173)
# - United Nations (V202177)

anes <- anes2020 %>%
  select(
    ft_liberal  = V202161,
    ft_conserv  = V202164,
    ft_bigbiz   = V202163,
    ft_science  = V202173,
    ft_un       = V202177
  ) %>%
  # Code any values < 0 or > 100 to NA for all selected variables
  mutate(across(everything(), ~ ifelse(.x < 0 | .x > 100, NA, .x)))

########################################
# Question 1 ---------------------------
########################################

# Research Question:
# Are people who like liberals more also more supportive of the United Nations?

# Step 1: Hypotheses
# H0 (Null): There is no relationship between liking liberals and support for the UN.
# H1 (Alt): There is a relationship between liking liberals and support for the UN.

# Step 2: Scatterplot
# X: Liberal thermometer (ft_liberal)
# Y: UN thermometer (ft_un)

ggplot(anes, aes(x = ft_liberal, y = ft_un)) +
  geom_point(
    color = "#F06292",
    size  = 2,
    alpha = 0.6
  ) +
  labs(
    title = "Feeling Toward Liberals vs. United Nations",
    x     = "Feeling Toward Liberals (0–100)",
    y     = "Feeling Toward United Nations (0–100)"
  ) +
  theme_minimal(base_size = 14)

# Step 3: Bivariate regression
# DV: ft_un (UN thermometer)
# IV: ft_liberal (liberal thermometer)

model <- lm(ft_un ~ ft_liberal, data = anes)
summary(model)

# Interpretation:
# - Intercept: predicted UN feeling when liberal feeling = 0.
# - Slope: average change in UN feeling for a 1-point increase in liberal feeling.
# - R-squared: proportion of variation in UN feeling explained by liberal feeling.
# - N: number of observations used in the model.
# - If the p-value for ft_liberal < 0.05, we can reject H0.

# Step 4: Add regression line to scatterplot

intercept <- coef(model)[1]
slope     <- coef(model)[2]

ggplot(anes, aes(x = ft_liberal, y = ft_un)) +
  geom_point(
    color = "#F48FB1",
    size  = 2,
    alpha = 0.6
  ) +
  geom_abline(
    intercept = intercept,
    slope     = slope,
    color     = "#D81B60",  
    linewidth = 1
  ) +
  labs(
    title = "Regression of UN Feeling on Liberal Feeling Thermometer",
    x     = "Feeling Toward Liberals (0–100)",
    y     = "Feeling Toward United Nations (0–100)"
  ) +
  theme_minimal(base_size = 14)

########################################
# Question 2 ---------------------------
########################################

# Research Question:
# Are people who like conservatives more also more supportive of the United Nations?

# Step 1: Hypotheses
# H0 (Null): There is no relationship between feeling toward conservatives and
#            support for the UN.
# H1 (Alt): There is a relationship between feeling toward conservatives and
#           support for the UN.

# Step 2: Scatterplot
# X: Conservative thermometer (ft_conserv)
# Y: UN thermometer (ft_un)

ggplot(anes, aes(x = ft_conserv, y = ft_un)) +
  geom_point(
    color = "#F06292",
    size  = 2,
    alpha = 0.6
  ) +
  labs(
    title = "Feeling Toward Conservatives vs. United Nations",
    x     = "Feeling Toward Conservatives (0–100)",
    y     = "Feeling Toward United Nations (0–100)"
  ) +
  theme_minimal(base_size = 14)

# Step 3: Bivariate regression
# DV: ft_un
# IV: ft_conserv

model2 <- lm(ft_un ~ ft_conserv, data = anes)
summary(model2)

# Interpretation:
# - Same structure as model: interpret intercept, slope, R-squared, N.
# - Check p-value for ft_conserv to decide whether to reject H0.

# Step 4: Add regression line to scatterplot

interc2 <- coef(model2)[1]
slope2  <- coef(model2)[2]

ggplot(anes, aes(x = ft_conserv, y = ft_un)) +
  geom_point(
    color = "#F48FB1",
    size  = 2,
    alpha = 0.6
  ) +
  geom_abline(
    intercept = interc2,
    slope     = slope2,
    color     = "#D81B60",
    linewidth = 1
  ) +
  labs(
    title = "Regression of UN Feeling on Conservative Feeling Thermometer",
    x     = "Feeling Toward Conservatives (0–100)",
    y     = "Feeling Toward United Nations (0–100)"
  ) +
  theme_minimal(base_size = 14)

########################################
# Conclusions --------------------------
########################################

# For each relationship (liberals–UN, conservatives–UN), conclude:
# - Whether the slope is positive, negative, or ~0.
# - Whether the relationship is statistically significant.
# - How strong the relationship is (size of slope, R-squared).
# These results help answer whether support for the UN is associated more with
# positive feelings toward liberals, conservatives, or both.

