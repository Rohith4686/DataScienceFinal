# Where Work Pays

An interactive R Shiny data story examining geographic wage differences using official U.S. Bureau of Labor Statistics data. The app compares county wages in Tech, Finance, Mining, and Manufacturing with metro and national occupational wages.

## Files

- `app.R` - Shiny dashboard, data preparation, charts, hypothesis test, regression, and predictor.
- `fetch_bls_data.R` - downloads the source datasets into `data/`.
- `data/` - bundled QCEW and OEWS CSV files.
- `PROJECT_OUTLINE.md` - project implementation checklist.

## Run locally

R 4.1 or newer is required. Install the packages used by the project:

```r
install.packages(c(
  "httr2", "jsonlite", "tidyverse", "readxl", "scales",
  "broom", "shiny", "shinydashboard", "ggridges", "usmap"
))
```

From the project directory:

```r
shiny::runApp()
```

To regenerate the bundled CSV files:

```bash
Rscript fetch_bls_data.R
```

The fetch script uses the public BLS API. An optional `BLS_API_KEY` environment variable enables the higher-limit API v2 endpoint.

## Project scope

The three-tab dashboard includes:

- project context, research questions, and data audit;
- six interactive `ggplot2` visualizations;
- weighted versus unweighted geographic wage comparisons;
- a one-way ANOVA test;
- an `lm()` model with diagnostics and live 95% confidence intervals.

All data are sourced from the U.S. Bureau of Labor Statistics.
