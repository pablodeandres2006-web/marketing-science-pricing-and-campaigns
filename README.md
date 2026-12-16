# Pricing and campaign evaluation

This R analysis uses ordinary least squares and instrumental variables to estimate demand, then examines campaign effects with difference-in-differences, placebo checks, and advertising experiments. It is based on individual coursework for UCL Marketing Science (MSIN0041).

[analysis.R](analysis.R) contains the R chunks extracted from the coursework Quarto document. The script preserves the modelling logic and reads datasets from the repository folder and handles the optional title line in the coursework CSV files.

## Run locally

From this repository, start an interactive R session, where tables and plots are visible as you run the script:

```r
install.packages(c("AER", "ggplot2", "sandwich", "pwrss"))
source("analysis.R", echo = TRUE, print.eval = TRUE)
```

The full workflow expects these files from the coursework in the repository folder:

- `coffee_market.csv`
- `geo_campaign.csv`
- `ad_auction.csv`

The coursework datasets are excluded. With access to the original data, preserve the original file format and column names.
