# Fit the regression on all training data and show what each feature goes with.
# Author: Peter Thompson
#
# Uses training data only. The values are associations with asking rates. They
# don't show that adding a feature would raise the rate.
#
# Run from the project folder, after 04: Rscript R/05-feature-values.R

source("R/load-listings.R")
source("R/functions.R")
source("R/models.R")
library(sandwich)

labels <- c(guests = "One More Guest", bedrooms_capped = "One More Bedroom, up to Five",
            bathrooms = "One More Bathroom", review_score = "Review Score, 0.1 Higher",
            free_parking = "Free On-Site Parking", gym = "Gym", pool = "Pool",
            washer = "Washer", dishwasher = "Dishwasher",
            patio_balcony = "Patio or Balcony", hot_tub = "Hot Tub")
units <- c(guests = 1, bedrooms_capped = 1, bathrooms = 1, review_score = 0.1)

for (city in c("Chicago", "Austin")) {
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  tuned <- readRDS(file.path("data/interim", paste0("tuning-", tolower(city), ".rds")))
  small <- tuned$settings$small
  fit <- fit_regression(train, small)
  middle_rate <- median(train$nightly_rate)

  # Listings from one host resemble each other, so cluster the errors by host.
  # yes/no inputs appear in the model as, for example, "gymTRUE".
  errors <- vcovCL(fit, cluster = train$host_id, type = "HC1")
  hosts <- n_distinct(train$host_id)
  term <- if_else(names(labels) %in% amenity_inputs, paste0(names(labels), "TRUE"),
                  names(labels))
  unit <- coalesce(units[names(labels)], 1)
  estimate <- coef(fit)[term] * unit
  margin <- qt(0.975, hosts - 1) * sqrt(diag(errors))[term] * unit
  percent <- \(x) 100 * (exp(x) - 1)

  # Overlap: how well the other inputs, neighborhoods included, predict each one.
  # 1 means no overlap. Above 5 is a common warning level.
  design <- model.matrix(fit)
  overlap <- vapply(term, \(t) {
    others <- lm.fit(design[, colnames(design) != t], design[, t])
    var(design[, t]) / var(others$residuals)
  }, numeric(1))

  # Linear SVR weights, turned back into the same units as the regression.
  s <- tuned$settings$linear
  x <- svr_inputs(train, train, small)
  svr <- fit_svr(x, train$log_rate, "linear", s$cost, s$epsilon)
  weights <- drop(t(svr$coefs) %*% svr$SV)
  spread <- vapply(train[c(size_inputs, "review_score")], sd, numeric(1))
  # A yes/no input moves from -1 to 1, which is two scaled units.
  per_unit <- c(weights[names(spread)] / spread, weights[amenity_inputs] * 2)

  values <- tibble(
    Feature = unname(labels), Percent = percent(estimate),
    Lower = percent(estimate - margin), Upper = percent(estimate + margin),
    Dollars = Percent / 100 * middle_rate,
    Overlap = overlap,
    Linear_SVR_Percent = percent(per_unit[names(labels)] * unit))
  show(paste0(city, ": Feature Values at the Median Rate of $", round(middle_rate)),
       mutate(values, across(where(is.double), \(v) round(v, 1))))
  cat("Hosts:", hosts, " R-squared:", round(summary(fit)$r.squared, 3),
      " Neighborhood rule:", small, "\n")

  # Does a straight-line effect fit? Average leftover by size, in percent.
  leftover <- train |> mutate(left = residuals(fit))
  show(paste0(city, ": Average Leftover by Bedrooms, Percent"),
       leftover |> mutate(Bedrooms = pmin(bedrooms, 7)) |> group_by(Bedrooms) |>
         summarise(Listings = n(), Leftover = round(percent(mean(left)), 1)))
  saveRDS(list(values = values, median_rate = middle_rate),
          file.path("data/interim", paste0("features-", tolower(city), ".rds")))
}
