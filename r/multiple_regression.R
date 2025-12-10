################################################################################
# POLI 281 — Multiple Regression
# Script: multiple_regression.R
# Author: Lindsey Torres
# Purpose: Explore the relationship between regime type (Polity2) and corruption
#          using bivariate and multiple regression models with crossnational data.
# Data: data/Crossnational.csv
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
#   data/Crossnational.csv
#   R/multiple_regression.R

xnat <- read.csv("data/Crossnational.csv")

########################################
# Step 1: Subset to 2018 ---------------
########################################

# Create a subset data frame called xnat18 by filtering to year == 2018.
# Use xnat18 for all questions that follow.

xnat18 <- xnat %>%
  filter(year == 2018)

########################################
# Step 2: Causal Hurdles (Conceptual) --
########################################

# Research focus: explaining why countries have higher or lower corruption scores.
# Main explanatory variable: regime type (polity2).

# Credible Mechanism:
# Explain how regime type (democracy vs autocracy) might be linked to corruption.

# Reverse Causality:
# Consider whether changes in regime type lead to changes in corruption, or whether
# corruption could also affect regime type.

# Correlation:
# Do corruption and polity2 correlate?

cor.test(xnat18$polity2, xnat18$corruption)

# Interpretation:
# If the p-value is very small (e.g., p < 0.05), we reject the null of no correlation
# and conclude that more democratic countries tend to have different (typically lower)
# corruption scores.

########################################
# Step 3: Hypotheses -------------------
########################################

# Null hypothesis (H0):
# There is no relationship between corruption and regime type (polity2).

# Alternative hypothesis (H1):
# There is a relationship between corruption and regime type (polity2).

########################################
# Step 4: Scatterplot -----
########################################

# Create a scatterplot where corruption is on the y-axis and polity2 is on the x-axis.

ggplot(xnat18, aes(x = polity2, y = corruption)) +
  geom_point(
    color = "#F06292",  
    size  = 3,
    alpha = 0.7
  ) +
  geom_smooth(
    method    = "lm",
    se        = FALSE,
    color     = "#D81B60",
    linewidth = 1
  ) +
  labs(
    title = "Regime Type (Polity2) and Corruption, 2018",
    x     = "Polity2 Score (Higher = More Democratic)",
    y     = "Corruption Score"
  ) +
  theme_minimal(base_size = 14)

# Visual impression: the slope appears negative, suggesting that more democratic
# countries tend to have lower corruption.

########################################
# Step 5: Bivariate Regression ---------
########################################

# DV: corruption
# IV: polity2

mod1 <- lm(corruption ~ polity2, data = xnat18)
summary(mod1)

# Interpretation:
# - Are the results significant (p-value for polity2)?
# - Slope: how much corruption changes for a 1-unit increase in polity2.
# - Intercept: predicted corruption when polity2 = 0.

########################################
# Step 6: Multiple Regression ----------
########################################

# DV: corruption
# IVs: polity2 (main), gdp_pc (control)

mod2 <- lm(corruption ~ polity2 + gdp_pc, data = xnat18)
summary(mod2)

# Interpretation:
# - Are both predictors significant?
# - How does the coefficient for polity2 change relative to mod1?
# - Does democracy still predict lower corruption when controlling for GDP per capita?

########################################
# Step 7: Model Comparison -------------
########################################

# Compare mod1 and mod2:
# - Which has the higher R-squared?
# - Which model better fits the data?
# Mod2 will fit better because it includes an important control (gdp_pc).

########################################
# Step 8: Visualizing Both Models ------
########################################

# Extract intercepts and slopes for polity2 from both models.

int1   <- coef(mod1)[1]
slope1 <- coef(mod1)[2]

int2   <- coef(mod2)[1]
slope2 <- coef(mod2)[2]

# Plot both regression lines on the same scatter plot.

ggplot(xnat18, aes(x = polity2, y = corruption)) +
  geom_point(
    color = "#F48FB1",
    size  = 3,
    alpha = 0.7
  ) +
  geom_abline(
    aes(intercept = int1, slope = slope1, color = "Mod 1: Bivariate"),
    linewidth = 1.2
  ) +
  geom_abline(
    aes(intercept = int2, slope = slope2, color = "Mod 2: Controls Added"),
    linewidth = 1.2,
    linetype  = "dashed"
  ) +
  scale_color_manual(values = c(
    "Mod 1: Bivariate"      = "#D81B60",  
    "Mod 2: Controls Added" = "#F06292"   
  )) +
  labs(
    title = "Corruption vs. Regime Type, with Two Regression Lines",
    x     = "Polity2 Score (Higher = More Democratic)",
    y     = "Corruption Score",
    color = "Model"
  ) +
  theme_minimal(base_size = 14)

# Visual interpretation:
# - Both lines slope downward: more democratic countries tend to have lower corruption.
# - The line from mod2 may be flatter, indicating that some of the relationship between
#   regime type and corruption is accounted for by GDP per capita.

########################################
# Step 9: Conclusions ------------------
########################################

# Overall conclusion:
# - There is a meaningful negative relationship between regime type and corruption:
#   more democratic countries tend to have lower corruption.
# - This relationship remains once we control for GDP per capita, but the effect
#   size may shrink, suggesting that economic development also helps explain
#   patterns of corruption.
# - Potential confounders to consider include: education, inequality, state capacity,
#   media freedom, and regional context, all of which may influence both regime
#   type and corruption.

