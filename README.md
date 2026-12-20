# NYC Condominium Sale Price: Linear Regression in R

A statistical modelling project in R that examines how well the size of a condominium (gross square feet) explains its sale price in New York City, both across the city and within each of the five boroughs. This started as a Dataquest guided project, which I worked through to practise linear regression, regression diagnostics and the tidyverse "many models" workflow.

## What it does

- Loads NYC rolling property sales data for all five boroughs, cleans column names and filters to a single building class (R4, condominium units in elevator buildings), leaving about 7,900 records.
- Explores the relationship between size and price with `ggplot2` scatterplots, for the whole city and by borough, and investigates extreme outliers (including the roughly $238M penthouse that was, at the time, the most expensive home sale in the US).
- Identifies and removes **disguised multi-unit sales**, where one total transaction price was repeated across many units, using a grouped filter on identical sale price and date.
- Fits a bivariate linear regression (`sale_price ~ gross_square_feet`) and interprets the coefficients, t-statistics, p-values, confidence intervals, R² and residual standard error.
- Fits a separate model for each borough with the `broom`, `nest()` and `map()` workflow to compare coefficient estimates across boroughs.

## Key result

Data cleaning mattered more than anything else:

| Dataset | R² | t-statistic |
|---------|-----|------------|
| Original (with multi-unit sales) | 0.32 | 61.4 |
| Cleaned (multi-unit sales removed) | 0.62 | 113.0 |

Removing the disguised multi-unit sales nearly doubled R², from about 0.32 to 0.62, and roughly doubled the t-statistic. In both models the relationship between size and price was highly significant (p well below 0.05), but the cleaned model explains far more of the variation in price. At the borough level, Manhattan showed one of the strongest fits, with gross square feet explaining roughly two-thirds of the variation in sale price.

## How to run

Open `nyc_condo_regression.Rmd` in RStudio with `NYC_property_sales.csv` in the same folder and knit it. The rendered report is in `nyc_condo_regression.md`.

## Tech stack

R, tidyverse (`dplyr`, `tidyr`, `ggplot2`, `purrr`, `readr`, `stringr`), `broom`, `readxl`. Written in R Markdown.
