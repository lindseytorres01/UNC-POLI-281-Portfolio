# UNC-POLI-281-Portfolio
A collection of data cleaning, visualization, and regression analysis projects completed for POLI 281 (Data in Politics) at the University of North Carolina at Chapel Hill. Includes R scripts, data, codebooks, and outputs demonstrating statistical analysis in R.

---

## Folder Structure

POLI281-Portfolio/
data/ # Raw datasets (not included; download links below)
codebooks/ # Documentation of all variables used
R/ # All R analysis scripts
outputs/ # Generated figures and visual results

All scripts use relative paths and assume this structure exactly.

---

## Scripts Included

### advanced_regression.R  
Multiple regression modeling with ANES data, including fitted lines and structured visual analysis.

### bivariate_regression.R  
Simple linear regression with clean scatterplots and line overlays.

### data_visualization.R  
Histograms and scatterplots using cross-national data, styled in soft, pale tones.

### hypothesis_testing.R  
Variance testing, paired t-tests, and ANOVA applied to human rights data, with gently styled comparative plots.

### multiple_regression.R  
Regression models predicting corruption using regime type and GDP per capita, with visual comparisons of slopes.

### world_map.R  
A pink-gradient world choropleth of human rights scores created using the maps package.

### data_summarization.R  
Tidyverse summarization of traffic stop data by race, year, and officer, identifying disparities in a clean and structured manner.

---

## Dataset Download Links  
Raw datasets are not included due to size constraints. Download them and place them in the `data/` folder before running scripts.

CIRIGHTS Human Rights Data  
https://www.cirightsdata.com/data  

ANES 2020 Time Series  
https://electionstudies.org/data-center/2020-time-series-study/  

Corruption Perceptions Index
https://www.transparency.org/en/cpi  

Polity IV Data  
https://www.systemicpeace.org/inscrdata.html  

World Bank Indicators  
https://data.worldbank.org/  

Raleigh Police Traffic Stops  
https://data-ral.opendata.arcgis.com/datasets/raleigh-police-traffic-stops  

World map used in `world_map.R` is provided through the `maps` package (`map_data("world")`).

---

## How to Run the Code

Install required packages:

```r
install.packages(c("tidyverse", "ggplot2", "maps"))
Place downloaded datasets into the data/ folder.
Open any script in the R/ folder to run it in R or RStudio.
Any figures may be saved into the outputs/ folder.
