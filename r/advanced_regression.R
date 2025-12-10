################################################################################
# POLI 281 — Advanced Regression
# Script: advanced_regression.R
# Author: Lindsey Torres
# Purpose: Clean ANES data, prepare variables, visualize ideology vs. free trade,
#          and run bivariate + multiple regression models.
# Data: data/FullANES.csv
################################################################################


########################################
# Packages and Data --------------------
########################################

#### Packages ####

# If you don't have tidyverse installed yet, run this once (in the console, not in the script):
# install.packages("tidyverse")

library(tidyverse)

#### Load the Data ####
# Assumes your repo is structured like:
# POLI281-Portfolio/
#   data/FullANES.csv
#   R/advanced_regression.R

anes_2020 <- read_csv("data/FullANES.csv")

# Make a smaller dataset with just the columns we need into a new dataframe called `anes`.
# Then give the variables more meaningful names.

anes <- anes_2020 %>%
  select(V202359, V202362, V202365, V201200, V201347) %>%
  rename(
    frtrade  = V202359,  # Favor/oppose free trade agreements
    tradeir  = V202362,  # Trade good/bad for international relationships
    tradejob = V202365,  # Trade increases/decreases jobs
    ideology = V201200,  # Ideology: 1 = extremely liberal, 7 = extremely conservative
    home     = V201347   # Agreement with “stay home” statement
  )

head(anes)

########################################
# Step 1: Data Cleaning ----------------
########################################

# A. frtrade: Favor (1) or oppose (2) free trade agreements.
#    Keep only 1 and 2, set others to NA.
#    Recode: favor = 0, oppose = 1.

anes <- anes %>%
  mutate(frtrade = case_when(
    frtrade == 1 ~ 0,
    frtrade == 2 ~ 1,
    TRUE ~ NA_real_
  ))

# B. tradeir: Is more trade good (1) or bad (2) for relationships?
#    Keep only 1 and 2, set others to NA.
#    Recode: good = 1, bad = 0.

anes <- anes %>%
  mutate(tradeir = case_when(
    tradeir == 1 ~ 1,   # good
    tradeir == 2 ~ 0,   # bad
    TRUE ~ NA_real_
  ))

# C. tradejob: Has trade increased (1) or decreased (2) jobs?
#    Keep only 1 and 2, set others to NA.
#    Recode: increased = 0, decreased = 1.

anes <- anes %>%
  mutate(tradejob = case_when(
    tradejob == 1 ~ 0,
    tradejob == 2 ~ 1,
    TRUE ~ NA_real_
  ))

# D. ideology: 1 (extremely liberal) to 7 (extremely conservative).
#    Set values outside that range to NA.

anes <- anes %>%
  mutate(ideology = ifelse(ideology < 1 | ideology > 7, NA, ideology))

# E. home: Agree/disagree that the U.S. should “stay home”.
#    Set anything less than 0 to NA.
#    Recode: 1 = agree, 2 = disagree → 1 stays 1, 2 becomes 0.

anes <- anes %>%
  mutate(home = case_when(
    home < 0 ~ NA_real_,
    home == 1 ~ 1,
    home == 2 ~ 0,
    TRUE ~ NA_real_
  ))

########################################
# Step 2: Hypotheses -------------------
########################################

# Research question:
# Does ideology explain whether or not people oppose free trade agreements?

# Null hypothesis (H0):
# Ideology does NOT explain whether people oppose free trade agreements.

# Alternative hypothesis (H1):
# Ideology DOES explain whether people oppose free trade agreements; a person’s
# ideological position is related to their probability of opposing free trade.

########################################
# Step 3: Visualize the Data ----------
########################################

# Scatterplot (with jitter) of ideology (x) and opposition to free trade (y, 0/1).

ggplot(anes, aes(x = ideology, y = frtrade)) +
  geom_jitter(
    width  = 0.2,
    height = 0.05,
    color  = "#D81B60",
    alpha  = 0.6,
    size   = 2
  ) +
  labs(
    title = "Ideology and Opposition to Free Trade Agreements",
    x     = "Ideology (1 = Liberal, 7 = Conservative)",
    y     = "Oppose Free Trade (1 = Oppose, 0 = Favor)"
  ) +
  theme_minimal(base_size = 14)

# Visual impression: there appears to be a positive relationship.

########################################
# Step 4: Regression Models -----------
########################################

# A. Bivariate regression:
#    DV: frtrade (0/1)
#    IV: ideology

mod1 <- lm(frtrade ~ ideology, data = anes)
summary(mod1)

# B. Multiple regression:
#    DV: frtrade
#    IVs: ideology, tradejob, tradeir, home

mod2 <- lm(frtrade ~ ideology + tradejob + tradeir + home, data = anes)
summary(mod2)

# C. Model comparison:
#    Compare R-squared values and interpret which model fits better.
#    Typically, mod2 will have a higher R-squared because it includes more predictors.

########################################
# Step 5: Visualize Model Results -----
########################################

# Extract intercepts and slopes for ideology from both models.

int1   <- coef(mod1)[1]
slope1 <- coef(mod1)[2]

int2   <- coef(mod2)[1]
slope2 <- coef(mod2)[2]

# Add both fitted lines to the original scatterplot.

ggplot(anes, aes(x = ideology, y = frtrade)) +
  geom_jitter(
    width  = 0.2,
    height = 0.05,
    color  = "#F06292", 
    alpha  = 0.6,
    size   = 2
  ) +
  
  geom_abline(
    aes(intercept = int1, slope = slope1, color = "Model 1: Bivariate"),
    linewidth = 1.2
  ) +
  
  geom_abline(
    aes(intercept = int2, slope = slope2, color = "Model 2: Controls Added"),
    linewidth = 1.2,
    linetype  = "dashed"
  ) +
  
  scale_color_manual(values = c(
    "Model 1: Bivariate"      = "#D81B60",  
    "Model 2: Controls Added" = "#F48FB1"   
  )) +
  
  labs(
    title = "Ideology and Opposition to Free Trade (Pink Color Scheme)",
    x     = "Ideology (1 = Liberal, 7 = Conservative)",
    y     = "Oppose Free Trade (1 = Oppose, 0 = Favor)",
    color = "Model"
  ) +
  theme_minimal(base_size = 14)

########################################
# Step 6: Conclusions ------------------
########################################

# The results suggest that ideology is a meaningful predictor of opposition
# to free trade agreements: as respondents become more conservative, they are
# more likely to oppose free trade. Additional predictors (tradejob, tradeir,
# and home) help explain further variation in opposition to free trade.
