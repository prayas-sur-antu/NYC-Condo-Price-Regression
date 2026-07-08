# NYC Condominium Sale Price — Linear Regression (R)

A statistical modelling project in R that examines how well the size of a condominium (gross square feet) explains its sale price in New York City, both across the city and within each of the five boroughs. This started as a Dataquest guided project; I worked through it to practise linear regression, regression diagnostics, and the tidyverse "many models" workflow.

## What it does

- Loads and combines NYC rolling property-sales data from all five boroughs, cleans column names, and filters to a single building class (R4 — condominium units in elevator buildings), leaving ~7,900 records.
- Explores the size–price relationship with `ggplot2` scatterplots, overall and faceted by borough, and investigates extreme outliers (including the ~$238M penthouse that was, at the time, the most expensive home sale in the US).
- Identifies and removes **disguised multi-unit sales** — records where one total transaction price was repeated across many units — using a grouped filter on identical sale price and date.
- Fits a bivariate linear regression (`sale_price ~ gross_square_feet`) and interprets the coefficients, t-statistics, p-values, confidence intervals, R², and residual standard error.
- Fits a separate model per borough using the `broom` + `nest()` + `map()` workflow to compare coefficient estimates across boroughs.

## Key result

The most instructive part is how much data cleaning mattered:

| Dataset | R² | t-statistic |
|---------|-----|------------|
| Original (with multi-unit sales) | 0.32 | 61.4 |
| Cleaned (multi-unit sales removed) | 0.62 | 113.0 |

Removing the disguised multi-unit sales nearly doubled the R² — from about 0.32 to 0.62 — and roughly doubled the t-statistic. In both models the relationship between size and price was highly significant (p well below 0.05), but the cleaned model explains far more of the variation in price. At the borough level, Manhattan showed one of the strongest fits, with gross square feet explaining roughly two-thirds of the variation in sale price. The lesson is that identifying and handling data-integrity issues improved the model more than any change to the model itself would have.

## Tech stack

R, tidyverse (`dplyr`, `tidyr`, `ggplot2`, `purrr`, `readr`, `stringr`), `broom`, `readxl`. Written in R Markdown.

## How to run

1. Install packages:
   ```r
   install.packages(c("tidyverse", "broom", "readxl", "magrittr"))
   ```
2. Download the NYC rolling sales Excel files (linked in the notebook) into the working directory.
3. Open the `.Rmd` file in RStudio and knit it, or run the chunks in order. The first chunk (data assembly) is set to `eval=FALSE`; run it once to build the combined CSV, then the rest reads from that CSV.

## Notes

- The property-sales data is publicly available from the NYC Department of Finance and is not stored in this repo.
- The multi-unit-sale filter is a heuristic (same price and date across 3+ records) and isn't expected to be perfectly accurate, but it removes the clearest data-integrity problems.
