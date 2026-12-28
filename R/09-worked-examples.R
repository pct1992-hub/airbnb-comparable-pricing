# Explain four test estimates through their comparables.
# Author: Peter Thompson
#
# The four listings are picked by fixed rules, not by hand, so they aren't chosen
# to flatter the method:
#   1. Chicago, typical: two bedrooms, no weak-match flag, percent error closest
#      to the city's median.
#   2. Austin, typical: the same rule with three bedrooms.
#   3. Austin, weak match: flagged, percent error closest to the flagged median.
#   4. Chicago, miss: not flagged, actual rate above the range, size of the miss
#      closest to the median of such misses.
# Listings are numbered 1 to 4. Real listing numbers go only to the screen when
# the script is run with "ids".
#
# Run from the project folder, after 07: Rscript R/09-worked-examples.R

source("R/load-listings.R")
source("R/functions.R")
source("R/models.R")

show_ids <- identical(commandArgs(trailingOnly = TRUE), "ids")
results <- readRDS("data/interim/test-results.rds")

city_data <- lapply(c(Chicago = "Chicago", Austin = "Austin"), \(city) {
  d <- results[[city]]$listings |>
    mutate(row = row_number(), miss = KNN - nightly_rate,
           percent_miss = abs(KNN / nightly_rate - 1))
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  stopifnot(identical(train$id, results[[city]]$train_ids))
  tuned <- readRDS(file.path("data/interim", paste0("tuning-", tolower(city), ".rds")))
  list(test = d, train = train, near = results[[city]]$neighbors,
       settings = tuned$settings)
})

nearest_to <- \(d, column, value) d |> arrange(abs(.data[[column]] - value), id) |> slice(1)
chi <- city_data$Chicago$test; aus <- city_data$Austin$test
flagged <- filter(aus, weak_match)
missed <- filter(chi, !weak_match, nightly_rate > upper)
picks <- list(
  list(city = "Chicago", why = "Typical Estimate", row = nearest_to(
    filter(chi, bedrooms == 2, !weak_match), "percent_miss", median(chi$percent_miss))$row),
  list(city = "Austin", why = "Typical Estimate", row = nearest_to(
    filter(aus, bedrooms == 3, !weak_match), "percent_miss", median(aus$percent_miss))$row),
  list(city = "Austin", why = "Weak Match", row = nearest_to(
    flagged, "percent_miss", median(flagged$percent_miss))$row),
  list(city = "Chicago", why = "Miss", row = nearest_to(
    missed, "miss", median(missed$miss))$row))

describe <- function(d) {
  yes <- vapply(amenity_inputs, \(a) d[[a]], logical(nrow(d)))
  yes <- matrix(yes, nrow = nrow(d), dimnames = list(NULL, amenity_inputs))
  apply(yes, 1, \(v) paste(gsub("_", " ", amenity_inputs[v]), collapse = ", "))
}

examples <- lapply(seq_along(picks), \(n) {
  p <- picks[[n]]; x <- city_data[[p$city]]
  one <- x$test[p$row, ]
  index <- x$near$index[p$row, ]; distance <- x$near$distance[p$row, ]
  weight <- 1 / (distance + 0.1)
  comps <- x$train[index, ] |>
    transmute(Rank = seq_along(index), Neighborhood = neighborhood,
              Miles_Away = round(sqrt((miles_north - one$miles_north)^2 +
                                        (miles_east - one$miles_east)^2), 1),
              Guests = guests, Bedrooms = bedrooms, Bathrooms = bathrooms,
              Score = review_score, Rate = round(nightly_rate),
              Weight_Percent = round(100 * weight / sum(weight), 1),
              Amenities = describe(x$train[index, ]), id, host_id)
  title <- paste0("Example ", n, ", ", p$city, ": ", p$why)
  show(title, one |> transmute(Neighborhood = neighborhood, Guests = guests,
    Bedrooms = bedrooms, Bathrooms = bathrooms, Score = review_score,
    Actual = round(nightly_rate), KNN = round(KNN), Low = round(lower), High = round(upper),
    Regression = round(`Linear Regression`), RBF = round(`RBF SVR`),
    Baseline = round(`Neighborhood Median`), Distance = round(closest_distance, 2)))
  cat("Amenities:", describe(one), "\n")
  show(paste0(title, ", Ten Closest of ", length(index)),
       comps |> head(10) |> select(-id, -host_id, -Amenities))
  cat("All comparables: hosts", n_distinct(comps$host_id), ", median rate",
      round(median(comps$Rate)), ", rates", min(comps$Rate), "to", max(comps$Rate), "\n")
  if (show_ids) cat("Listing", one$id, " comparables", head(comps$id, 5), "\n")
  list(title = title, listing = one, comparables = select(comps, -id, -host_id))
})

# For the first example, show how the regression builds its estimate: start from
# the typical training listing, then move one feature at a time.
one <- examples[[1]]$listing; x <- city_data[[picks[[1]]$city]]
fit <- fit_regression(x$train, x$settings$small)
new <- mutate(one, area = group_areas(x$train, one, x$settings$small))
terms_new <- predict(fit, new, type = "terms")
parts <- c("Location" = "area", "Guests" = "guests", "Bedrooms" = "bedrooms_capped",
           "Bathrooms" = "bathrooms", "Review Score" = "review_score")
steps <- tibble(Step = c("Typical Training Listing", names(parts), "Amenities"),
  effect = c(attr(terms_new, "constant"), terms_new[1, parts],
             sum(terms_new[1, amenity_inputs]))) |>
  mutate(Percent = if_else(row_number() == 1, NA, round(100 * (exp(effect) - 1), 1)),
         Running_Estimate = round(exp(cumsum(effect))))
show("Example 1: How the Regression Reaches Its Estimate", select(steps, -effect))
stopifnot(abs(exp(sum(steps$effect)) - one$`Linear Regression`) < 0.01)

saveRDS(list(examples = examples, regression_steps = steps), "data/interim/examples.rds")
