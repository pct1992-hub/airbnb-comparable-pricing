# What Do Similar Listings Charge?

**Pricing Airbnb Homes from Comparables in Chicago and Austin**

Peter Thompson

Estimates from the 20 most similar listings came closer to an Airbnb home's asking rate than the neighborhood median did, in both Chicago and Austin. A harder-to-explain model wasn't accurate enough to justify using it.

Read the full report: [PDF](report/airbnb-comparable-pricing.pdf) or [HTML](report/airbnb-comparable-pricing.html) (download the HTML file and open it in a browser).

Explore the dashboard: [What Do Similar Listings Charge? on Tableau Public](https://public.tableau.com/app/profile/peter.thompson3425/viz/WhatDoSimilarListingsCharge/ComparablesMap). Click a listing to see its ten closest comparables, an estimate, and a range.

## The Business Question

What do comparable listings charge, how close is that estimate to the actual rate, and when shouldn't you trust it?

- **K-nearest neighbors (KNN)** shows what similar listings charge.
- **Linear regression** shows what each feature goes with, such as an extra bedroom or a hot tub.
- **Support vector regression (SVR)** tests how much accuracy is lost by keeping the methods explainable. It runs two ways: linear, whose weights can be read, and with an RBF kernel, whose estimates can't be traced to simple weights.

## Results

Average error on homes the models had never seen: 677 in Chicago and 853 in Austin.

| Model | Chicago | Austin |
|---|---|---|
| Neighborhood Median (Baseline) | $108 | $101 |
| KNN | $98 | $85 |
| Linear Regression | $92 | $90 |
| Linear SVR | $93 | $90 |
| RBF SVR | $94 | $85 |

- **Every model beat the baseline in both cities.**
- **The RBF model failed the rule I set before the test.** It needed an average error at least 5% lower than the better of KNN and the regression. It was 2.6% higher in Chicago and tied in Austin.
- **The estimates are a starting point.** About half miss by more than 20%, and they run far too low on expensive homes.

**Recommendation:** use KNN to show comparables and the regression to show what features go with. Have a person decide when the estimate is above $400, the comparables are a weak match, or the home has something the data can't see. I chose the $400 cutoff after seeing the test results, so it hasn't been tested on new listings.

## Limitations

- These are asking rates, not bookings. The estimates don't show what a listing should charge to earn the most.
- The results cover weeknights in entire homes, from $50 to $1,500 a night, in two cities at one point in time.
- Locations are approximate, and quality, photos, and views are mostly missing.
- The regression shows links, not causes.

The report covers these in full, including one large host that shapes the Chicago result.

## Get the Data

The data is publicly available from Inside Airbnb and isn't included here, because Inside Airbnb asks people not to republish it. Download each file once and save it in `data/raw/` under the name shown.

| City | File | Save As |
|---|---|---|
| Chicago | [listings.csv.gz](https://data.insideairbnb.com/united-states/il/chicago/2026-09-19/data/listings.csv.gz) | `chicago-2026-09-19-listings.csv.gz` |
| Austin | [listings.csv.gz](https://data.insideairbnb.com/united-states/tx/austin/2026-09-17/data/listings.csv.gz) | `austin-2026-09-17-listings.csv.gz` |

If a link has expired, look for the September 2026 files on the [Inside Airbnb data page](https://insideairbnb.com/get-the-data/). A different month will give different results.

## Run the Analysis

You need [R](https://www.r-project.org/) and [Quarto](https://quarto.org/). The PDF also needs LaTeX, which `quarto install tinytex` adds.

Install the R packages once:

```r
install.packages(c("dplyr", "readr", "stringr", "tidyr", "purrr", "jsonlite",
                   "ggplot2", "scales", "e1071", "sandwich", "knitr", "rmarkdown"))
```

Then run these from the project folder, in order:

```sh
Rscript R/01-check-data.R Chicago Austin
Rscript R/02-prepare-data.R
Rscript R/03-explore-and-baseline.R
Rscript R/04-tune-models.R
Rscript R/05-feature-values.R
Rscript R/06-price-range.R
Rscript R/07-final-test.R final
Rscript R/08-failure-analysis.R
Rscript R/09-worked-examples.R
Rscript R/10-export-dashboard.R
quarto render
```

Script 04 can take 10 to 20 minutes. Script 07 refuses to run a second time, so the test set can't be used to improve a model.

## What Each File Does

| File | Purpose |
|---|---|
| `R/01-check-data.R` | Checks how complete the prices are and counts usable listings |
| `R/02-prepare-data.R` | Applies the filters, builds the features, and splits the data by host |
| `R/03-explore-and-baseline.R` | Explores prices and scores the neighborhood median |
| `R/04-tune-models.R` | Chooses every model's settings, using training data only |
| `R/05-feature-values.R` | Shows what each feature goes with |
| `R/06-price-range.R` | Sets the price range and the weak-match warning |
| `R/07-final-test.R` | Scores the final models on the test set, once |
| `R/08-failure-analysis.R` | Finds where the estimates fail |
| `R/09-worked-examples.R` | Explains four estimates through their comparables |
| `R/10-export-dashboard.R` | Writes the files the Tableau dashboard reads to `data/processed/`, with new listing numbers |
| `R/load-listings.R`, `R/functions.R`, `R/models.R` | Code shared by the scripts above |
| `report/airbnb-comparable-pricing.qmd` | Source for the report |

## Data Credit

Inside Airbnb. (2026). *Chicago Airbnb listings data, September 2026* [Data set]. Housing Justice Data Lab. https://insideairbnb.com/get-the-data/

Inside Airbnb. (2026). *Austin Airbnb listings data, September 2026* [Data set]. Housing Justice Data Lab. https://insideairbnb.com/get-the-data/

Both are licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). I filtered the listings and rebuilt the nightly rates. This is an independent project and isn't affiliated with Inside Airbnb or Airbnb.
