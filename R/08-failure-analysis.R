# Find where the estimates miss, using the saved test results.
# Author: Peter Thompson
#
# Fits and changes nothing. Groups with few test listings are unreliable, so the
# cross-validated training results are shown beside them as a second look.
#
# Run from the project folder, after 07: Rscript R/08-failure-analysis.R

source("R/load-listings.R")
source("R/functions.R")

shown <- c("Neighborhood Median", "KNN", "Linear Regression", "RBF SVR")
results <- readRDS("data/interim/test-results.rds")

long_form <- function(d) {
  d |> pivot_longer(all_of(shown), names_to = "Model", values_to = "estimate") |>
    mutate(Model = factor(Model, shown), miss = estimate - nightly_rate,
           percent_miss = 100 * abs(estimate / nightly_rate - 1))
}
summarise_miss <- function(d, ...) {
  d |> group_by(..., Model) |>
    summarise(Listings = n(), Error = round(mean(abs(miss))), Bias = round(mean(miss)),
              Percent = round(median(percent_miss), 1), .groups = "drop") |>
    pivot_wider(names_from = Model, values_from = c(Error, Bias, Percent))
}

for (city in names(results)) {
  test <- results[[city]]$listings
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  cv <- readRDS(file.path("data/interim", paste0("tuning-", tolower(city), ".rds")))$cv |>
    filter(model %in% shown) |>
    pivot_wider(names_from = model, values_from = estimate) |>
    left_join(select(train, id, neighborhood, property_type, host_size, hot_tub, pool),
              by = "id")
  sets <- list(Test = test, Training = cv)
  for (set in names(sets)) {
    d <- long_form(sets[[set]]) |>
      mutate(Bedrooms = if_else(bedrooms >= 6, "6+", as.character(bedrooms)),
             Actual_Rate = cut(nightly_rate, c(0, 150, 250, 400, 800, 1500)),
             Host_Listings = cut(host_size, c(0, 1, 9, Inf), c("1", "2 to 9", "10+")))
    show(paste(city, set, "by Bedrooms"), summarise_miss(d, Bedrooms))
    show(paste(city, set, "by Actual Rate"), summarise_miss(d, Actual_Rate))
    show(paste(city, set, "by Host Size"), summarise_miss(d, Host_Listings))
    # What a manager can see beforehand: the estimate itself.
    show(paste(city, set, "KNN by Its Own Estimate"),
         filter(d, Model == "KNN") |>
           mutate(Estimate = cut(estimate, c(0, 150, 250, 400, 800, 1500))) |>
           group_by(Estimate) |>
           summarise(Listings = n(), Error = round(mean(abs(miss))),
                     Bias = round(mean(miss)), Percent = round(median(percent_miss), 1)))
    areas <- d |> filter(Model %in% c("KNN", "Linear Regression")) |>
      summarise_miss(neighborhood) |>
      filter(Listings >= if (set == "Test") 20 else 60) |> arrange(desc(Percent_KNN))
    show(paste(city, set, "Neighborhoods, Hardest and Easiest by Percent Error"),
         bind_rows(head(areas, 5), tail(areas, 5)))
  }
  # How much of the total dollar error comes from the worst tenth of listings?
  worst <- test |> mutate(miss = abs(KNN - nightly_rate)) |> arrange(desc(miss))
  top <- head(worst, ceiling(nrow(worst) / 10))
  show(paste(city, "Worst Tenth of KNN Misses, Test"),
       tibble(Listings = nrow(top),
              Percent_of_Total_Error = round(100 * sum(top$miss) / sum(worst$miss)),
              Percent_Too_Low = round(100 * mean(top$KNN < top$nightly_rate)),
              Median_Rate = round(median(top$nightly_rate)),
              Percent_Flagged = round(100 * mean(top$weak_match)),
              Percent_4_Plus_Bedrooms = round(100 * mean(top$bedrooms >= 4))))
}

# One host supplies 49 of Chicago's 677 test listings. Show how much that host
# moves the results. This check came after the test and replaces nothing.
test <- results$Chicago$listings
largest <- names(which.max(table(test$host_id)))
models <- c(shown[1:3], "Linear SVR", shown[4])
show("Chicago Test with and without Its Largest Host, Average Error in Dollars",
     bind_rows(lapply(c("All Test Listings", "Without Largest Host"), \(s) {
       d <- if (s == "All Test Listings") test else filter(test, host_id != largest)
       bind_cols(tibble(Listings_Used = s, Listings = nrow(d)),
                 as_tibble(lapply(d[models], \(e) round(mean(abs(e - d$nightly_rate)), 1))))
     })))
