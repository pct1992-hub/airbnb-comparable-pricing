# Score every final model on the test set, once.
# Author: Peter Thompson
#
# Every setting was fixed on training data by scripts 04 to 06. This script fits
# each model on all training listings and scores it on the test listings. It
# refuses to run twice, so the test set can't be used to improve a model.
#
#   Rscript R/07-final-test.R rehearse   Practice run: the test set isn't read.
#                                        Fold 1 of the training data stands in.
#   Rscript R/07-final-test.R final      The one real test.

source("R/load-listings.R")
source("R/functions.R")
source("R/models.R")

mode <- commandArgs(trailingOnly = TRUE)
if (!identical(mode, "rehearse") && !identical(mode, "final")) {
  stop("Say 'rehearse' or 'final'.")
}
result_file <- "data/interim/test-results.rds"
if (mode == "final" && file.exists(result_file)) {
  stop("The test has already been run. Its results are in ", result_file)
}

models <- c("Neighborhood Median", "KNN", "Linear Regression", "Linear SVR", "RBF SVR")
explainable <- c("KNN", "Linear Regression")
resamples <- 5000
bar <- 5  # percent that RBF must beat the better explainable model by

score_city <- function(city) {
  data <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds")))
  if (mode == "final") {
    train <- filter(data, split == "train"); new <- filter(data, split == "test")
  } else {
    data <- filter(data, split == "train")
    train <- filter(data, fold != 1); new <- filter(data, fold == 1)
  }
  stopifnot(!any(new$host_id %in% train$host_id))
  s <- readRDS(file.path("data/interim", paste0("tuning-", tolower(city), ".rds")))$settings
  range_rule <- readRDS(file.path("data/interim", paste0("range-", tolower(city), ".rds")))

  new$row <- seq_len(nrow(new))
  base <- baseline_estimate(train, new)
  near <- knn_neighbors(knn_parts(train, new), s$knn$place, s$knn$quality, s$knn$k)
  x <- svr_inputs(train, train, s$small); x_new <- svr_inputs(train, new, s$small)
  svr <- \(kernel, p) unname(exp(predict(
    fit_svr(x, train$log_rate, kernel, p$cost, p$epsilon, p$gamma), x_new)))
  estimates <- list(
    base$estimate[order(base$row)],
    knn_estimate(near, train$log_rate, s$knn$k, s$knn$closer),
    predict_regression(fit_regression(train, s$small), train, new, s$small),
    svr("linear", s$linear), svr("radial", s$rbf))
  names(estimates) <- models

  rates <- matrix(train$nightly_rate[near$index], ncol = s$knn$k)
  range <- comparables_range(rates, range_rule$tail)
  distance <- rowMeans(near$distance[, seq_len(range_rule$closest)])
  listings <- bind_cols(new, as_tibble(estimates), range) |>
    mutate(closest_distance = distance, weak_match = distance > range_rule$far)

  # Resample whole hosts, because listings from one host aren't independent.
  errors <- vapply(estimates, \(e) abs(e - new$nightly_rate), numeric(nrow(new)))
  by_host <- rowsum(cbind(errors, n = 1), new$host_id)
  set.seed(bootstrap_seed)
  draws <- replicate(resamples, {
    total <- colSums(by_host[sample(nrow(by_host), replace = TRUE), , drop = FALSE])
    total[models] / total[["n"]]
  })
  interval <- \(v) unname(quantile(v, c(0.025, 0.975)))
  versus_baseline <- bind_rows(lapply(models[-1], \(m) {
    gap <- draws["Neighborhood Median", ] - draws[m, ]
    tibble(Model = m,
           Dollars_Better = mean(errors[, "Neighborhood Median"]) - mean(errors[, m]),
           Lower = interval(gap)[1], Upper = interval(gap)[2])
  }))
  best <- names(which.min(colMeans(errors)[explainable]))
  # The better explainable model is chosen again in every resample.
  gain_draws <- 100 * (1 - draws["RBF SVR", ] / pmin(draws[explainable[1], ],
                                                     draws[explainable[2], ]))
  gain <- 100 * (1 - mean(errors[, "RBF SVR"]) / mean(errors[, best]))
  verdict <- tibble(Best_Explainable = best, Percent_Better = gain,
                    Lower = interval(gain_draws)[1], Upper = interval(gain_draws)[2],
                    RBF_Worth_It = gain >= bar && interval(gain_draws)[1] > 0)

  long <- listings |> select(id, host_id, neighborhood, bedrooms, nightly_rate, weak_match,
                             all_of(models)) |>
    pivot_longer(all_of(models), names_to = "Model", values_to = "estimate") |>
    mutate(Model = factor(Model, models))
  tidy <- \(t) mutate(t, across(where(is.double), \(v) round(v, 1)))
  title <- paste0(city, if (mode == "rehearse") " (Rehearsal, Not the Test)" else " (Test Set)")
  measures <- long |> group_by(Model) |> error_measures()
  show(paste0(title, ": Results"), tidy(measures))
  show(paste0(title, ": Average Error Compared with the Baseline"), tidy(versus_baseline))
  show(paste0(title, ": Is RBF Worth It?"), tidy(verdict))
  inside <- with(listings, nightly_rate >= lower & nightly_rate <= upper)
  show(paste0(title, ": Price Range"),
       tibble(Percent_Inside = 100 * mean(inside),
              Median_Width = median(listings$upper - listings$lower)) |> tidy())
  show(paste0(title, ": Average Error by Bedrooms"),
       long |> mutate(Bedrooms = pmin(bedrooms, 6)) |> group_by(Bedrooms, Model) |>
         summarise(e = round(mean(abs(estimate - nightly_rate)), 1), Listings = n(),
                   .groups = "drop") |>
         pivot_wider(names_from = Model, values_from = e))
  show(paste0(title, ": KNN by Weak-Match Flag"),
       long |> filter(Model == "KNN") |> group_by(weak_match) |> error_measures() |> tidy())
  list(listings = listings, measures = measures, versus_baseline = versus_baseline,
       verdict = verdict, neighbors = near, train_ids = train$id)
}

bootstrap_seed <- 2026
results <- lapply(c(Chicago = "Chicago", Austin = "Austin"), score_city)
if (mode == "final") saveRDS(results, result_file)
