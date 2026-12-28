# Write the four files the Tableau dashboard reads.
# Author: Peter Thompson
#
# Uses the saved test results. No model is fit and nothing is scored again. The
# only new numbers are bootstrap intervals for each model's own measures.
#
# Original listing IDs are replaced with new numbers in random order, coordinates
# are rounded to three decimals, and only the columns the dashboard needs are kept.
# People can download the data behind a public dashboard.
#
# Run from the project folder, after 05 and 07: Rscript R/10-export-dashboard.R

source("R/load-listings.R")
source("R/functions.R")

seed <- 2026
resamples <- 5000
shown <- 10        # comparables shown per listing; the estimate uses all 20
high_estimate <- 400
folder <- "data/processed"
dir.create(folder, recursive = TRUE, showWarnings = FALSE)

results <- readRDS("data/interim/test-results.rds")
trains <- lapply(c(Chicago = "Chicago", Austin = "Austin"), \(city) {
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  stopifnot(identical(train$id, results[[city]]$train_ids))
  train
})

# One row per listing and comparable, nearest first.
pairs <- bind_rows(lapply(names(results), \(city) {
  test <- results[[city]]$listings; train <- trains[[city]]
  near <- results[[city]]$neighbors
  bind_rows(lapply(seq_len(shown), \(rank) {
    comp <- train[near$index[, rank], ]
    tibble(id = test$id, City = city, comp_id = comp$id, Rank = rank,
           `Match Distance` = round(near$distance[, rank], 3),
           `Miles Away` = round(sqrt((comp$miles_north - test$miles_north)^2 +
                                       (comp$miles_east - test$miles_east)^2), 2),
           `Asking Rate` = round(comp$nightly_rate, 2),
           Neighborhood = comp$neighborhood, Bedrooms = comp$bedrooms,
           Guests = comp$guests, Bathrooms = comp$bathrooms,
           Latitude = round(comp$latitude, 3), Longitude = round(comp$longitude, 3))
  }))
}))

# New numbers, shared by both files.
tested <- bind_rows(lapply(results, \(r) r$listings))
set.seed(seed)
numbers <- tibble(id = sample(sort(unique(c(tested$id, pairs$comp_id))))) |>
  mutate(number = row_number())
renumber <- \(ids) numbers$number[match(ids, numbers$id)]

estimates <- tested |>
  transmute(Listing = renumber(id), City = city, Neighborhood = neighborhood,
            Latitude = round(latitude, 3), Longitude = round(longitude, 3),
            Bedrooms = bedrooms, Guests = guests, Bathrooms = bathrooms,
            `Asking Rate` = round(nightly_rate, 2), Estimate = round(KNN, 2),
            `Lower Range` = round(lower, 2), `Upper Range` = round(upper, 2),
            `Regression Estimate` = round(`Linear Regression`, 2),
            `Closest-Match Distance` = round(closest_distance, 3),
            Warning = case_when(weak_match ~ "Weak Match",
                                KNN > high_estimate ~ "Estimate above $400",
                                TRUE ~ "None")) |>
  arrange(Listing)

comparables <- pairs |>
  mutate(Listing = renumber(id), Comparable = renumber(comp_id)) |>
  select(Listing, City, Comparable, everything(), -id, -comp_id) |>
  arrange(Listing, Rank)

feature_values <- bind_rows(lapply(names(results), \(city) {
  saved <- readRDS(file.path("data/interim", paste0("features-", tolower(city), ".rds")))
  dollars <- \(percent) round(percent / 100 * saved$median_rate, 2)
  saved$values |>
    transmute(City = city, Feature, Percent = round(Percent, 2),
              `Lower Percent` = round(Lower, 2), `Upper Percent` = round(Upper, 2),
              Dollars = dollars(saved$values$Percent),
              `Lower Dollars` = dollars(Lower), `Upper Dollars` = dollars(Upper))
}))

explained <- c("Neighborhood Median" = "One Local Median",
               "KNN" = "Shows the Comparables",
               "Linear Regression" = "Shows What Each Feature Goes With",
               "Linear SVR" = "Weights Can Be Read",
               "RBF SVR" = "No Direct Explanation")
measure_names <- c("Average Error, Dollars", "Median Error, Percent", "Bias, Dollars",
                   "Percent of Estimates within 20%")

# Resample whole hosts, as the test did.
measure <- function(estimate, rate) {
  gap <- estimate - rate; share <- abs(estimate / rate - 1)
  c(mean(abs(gap)), 100 * median(share), mean(gap), 100 * mean(share <= 0.20))
}
model_comparison <- bind_rows(lapply(names(results), \(city) {
  test <- results[[city]]$listings
  rows <- split(seq_len(nrow(test)), test$host_id)
  set.seed(seed)
  picks <- replicate(resamples, unlist(rows[sample(length(rows), replace = TRUE)],
                                       use.names = FALSE), simplify = FALSE)
  bind_rows(lapply(names(explained), \(m) {
    draws <- vapply(picks, \(i) measure(test[[m]][i], test$nightly_rate[i]), numeric(4))
    limits <- apply(draws, 1, quantile, probs = c(0.025, 0.975), names = FALSE)
    tibble(City = city, Model = m, Explanation = explained[[m]], Measure = measure_names,
           Value = measure(test[[m]], test$nightly_rate),
           Lower = limits[1, ], Upper = limits[2, ])
  })) |>
    bind_rows(results[[city]]$versus_baseline |>
                transmute(City = city, Model, Explanation = unname(explained[Model]),
                          Measure = "Dollars Better than Baseline",
                          Value = Dollars_Better, Lower, Upper))
})) |>
  mutate(across(c(Value, Lower, Upper), \(v) round(v, 2)))

# Stop if a number is missing or repeated, or an original ID got through.
tables <- list(estimates = estimates, comparables = comparables,
               feature_values = feature_values, model_comparison = model_comparison)
hosts <- unique(c(tested$host_id, unlist(lapply(trains, \(t) t$host_id))))
stopifnot(!anyDuplicated(estimates$Listing), all(comparables$Listing %in% estimates$Listing),
          nrow(comparables) == shown * nrow(estimates),
          !any(comparables$Comparable %in% estimates$Listing),
          !any(vapply(tables, anyNA, logical(1))))
original <- c(numbers$id, hosts)
original <- original[nchar(original) >= 6]  # shorter ones could match by chance
stopifnot(!any(vapply(tables, \(t) any(as.character(unlist(t)) %in% original), logical(1))))

for (name in names(tables)) {
  write_csv(tables[[name]], file.path(folder, paste0(name, ".csv")))
  cat(name, ":", nrow(tables[[name]]), "rows\n")
}
