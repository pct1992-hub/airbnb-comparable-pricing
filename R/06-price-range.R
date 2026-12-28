# Set the rule for the price range and for flagging weak matches.
# Author: Peter Thompson
#
# Uses training data only. The range is the spread of the comparables' own
# rates, trimmed so that it held the actual rate about 80% of the time in
# cross-validation. A listing is flagged when its closest comparables are
# farther away than they are for 90% of training listings.
#
# Run from the project folder, after 04: Rscript R/06-price-range.R

source("R/load-listings.R")
source("R/functions.R")
source("R/models.R")

target <- 80
tails <- c(0, 0.01, 0.02, 0.03, 0.04, 0.05, 0.06, 0.08, 0.10, 0.12, 0.15, 0.20)
closest <- 5  # average distance to this many comparables decides the flag

for (city in c("Chicago", "Austin")) {
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  s <- readRDS(file.path("data/interim",
                         paste0("tuning-", tolower(city), ".rds")))$settings$knn
  found <- lapply(sort(unique(train$fold)), \(f) {
    a <- filter(train, fold != f); b <- filter(train, fold == f)
    near <- knn_neighbors(knn_parts(a, b), s$place, s$quality, s$k)
    list(actual = b$nightly_rate, bedrooms = b$bedrooms,
         estimate = knn_estimate(near, a$log_rate, s$k, s$closer),
         rates = matrix(a$nightly_rate[near$index], ncol = s$k),
         distance = rowMeans(near$distance[, seq_len(closest)]))
  })
  actual <- unlist(lapply(found, `[[`, "actual"))
  bedrooms <- unlist(lapply(found, `[[`, "bedrooms"))
  estimate <- unlist(lapply(found, `[[`, "estimate"))
  distance <- unlist(lapply(found, `[[`, "distance"))
  rates <- do.call(rbind, lapply(found, `[[`, "rates"))

  tried <- bind_rows(lapply(tails, \(p) {
    r <- comparables_range(rates, p)
    tibble(Tail = p, Percent_Inside = 100 * mean(actual >= r$lower & actual <= r$upper),
           Median_Width = median(r$upper - r$lower))
  }))
  tail <- tried$Tail[which.min(abs(tried$Percent_Inside - target))]
  far <- unname(quantile(distance, 0.90))
  saveRDS(list(tail = tail, closest = closest, far = far),
          file.path("data/interim", paste0("range-", tolower(city), ".rds")))

  show(paste0(city, ": Share of Actual Rates inside the Range, by Trim on Each Side"),
       mutate(tried, across(-Tail, \(v) round(v, 1))))
  chosen <- comparables_range(rates, tail)
  inside <- actual >= chosen$lower & actual <= chosen$upper
  show(paste0(city, ": Chosen Trim ", tail, ", by Bedrooms"),
       tibble(Bedrooms = pmin(bedrooms, 6), inside) |> group_by(Bedrooms) |>
         summarise(Listings = n(), Percent_Inside = round(100 * mean(inside), 1)))
  show(paste0(city, ": Weak-Match Flag, Closest Distance above ", round(far, 2)),
       tibble(Flagged = distance > far, estimate, nightly_rate = actual, inside) |>
         group_by(Flagged) |>
         summarise(Listings = n(),
                   Average_Error_Dollars = round(mean(abs(estimate - nightly_rate)), 1),
                   Median_Percent_Error =
                     round(100 * median(abs(estimate / nightly_rate - 1)), 1),
                   Percent_Inside_Range = round(100 * mean(inside), 1)))
}
