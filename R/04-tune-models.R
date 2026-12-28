# Tune KNN, the regression, and both SVRs with the same five host-based folds.
# Author: Peter Thompson
#
# Uses training data only and picks settings by the lowest average dollar error.
# Saves the chosen settings and cross-validated estimates to data/interim/.
# The test set is not used here.
#
# Run from the project folder, after 02. Allow 10 to 20 minutes:
#   Rscript R/04-tune-models.R            (both cities)
#   Rscript R/04-tune-models.R Austin     (one city)

source("R/load-listings.R")
source("R/functions.R")
source("R/models.R")
library(parallel)

cities <- commandArgs(trailingOnly = TRUE)
if (length(cities) == 0) cities <- c("Chicago", "Austin")
workers <- max(1, min(8, detectCores() - 1))
if (Sys.getenv("TUNE_WORKERS") != "") workers <- as.integer(Sys.getenv("TUNE_WORKERS"))

dollar_error <- function(estimate, actual) mean(abs(estimate - actual))

# Warn when the best setting sits at the edge of what was tried, because a
# better one might lie outside.
edges <- function(best, grid) {
  hit <- vapply(names(grid), \(n) length(grid[[n]]) > 2 && is.numeric(grid[[n]]) &&
                  best[[n]] %in% range(grid[[n]]), logical(1))
  if (any(hit)) paste(names(grid)[hit], collapse = ", ") else "none"
}

tune_city <- function(city, cluster) {
  train <- readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train")
  stopifnot(!any(train$split == "test"))
  folds <- sort(unique(train$fold))
  actual <- train$nightly_rate
  rows <- lapply(folds, \(k) which(train$fold == k))
  # Put each fold's estimates back in the original row order.
  gather <- function(parts) { out <- numeric(nrow(train)); out[unlist(rows)] <- unlist(parts); out }

  # Baseline
  baseline <- gather(lapply(folds, \(k) {
    new <- mutate(train[rows[[k]], ], row = row_number())
    est <- baseline_estimate(train[-rows[[k]], ], new)
    est$estimate[order(est$row)]
  }))

  # Regression: the only choice is how to group small neighborhoods.
  regression <- lapply(c(other = "other", nearest = "nearest"), \(small)
    gather(lapply(folds, \(k) {
      a <- train[-rows[[k]], ]
      predict_regression(fit_regression(a, small), a, train[rows[[k]], ], small)
    })))
  small <- names(which.min(vapply(regression, dollar_error, numeric(1), actual)))

  # KNN
  grid_knn <- list(place = c(0.5, 1, 2, 3, 4, 6, 8), quality = c(0, 0.25, 0.5, 0.75, 1, 1.5),
                   k = c(5, 8, 10, 12, 15, 20, 25, 30, 40, 60), closer = c(FALSE, TRUE))
  parts <- lapply(folds, \(k) knn_parts(train[-rows[[k]], ], train[rows[[k]], ]))
  pairs <- expand_grid(place = grid_knn$place, quality = grid_knn$quality)
  clusterExport(cluster, c("parts", "train", "rows", "pairs", "folds", "gather",
                           "grid_knn", "actual"), envir = environment())
  knn <- bind_rows(clusterApplyLB(cluster, seq_len(nrow(pairs)), \(i) {
    near <- lapply(folds, \(f) knn_neighbors(parts[[f]], pairs$place[i],
                                             pairs$quality[i], max(grid_knn$k)))
    expand_grid(pairs[i, ], k = grid_knn$k, closer = grid_knn$closer) |>
      rowwise() |>
      mutate(error = mean(abs(gather(lapply(folds, \(f)
        knn_estimate(near[[f]], train$log_rate[-rows[[f]]], k, closer))) - actual))) |>
      ungroup()
  }))
  best_knn <- slice_min(knn, error, n = 1, with_ties = FALSE)
  knn_cv <- gather(lapply(folds, \(f)
    knn_estimate(knn_neighbors(parts[[f]], best_knn$place, best_knn$quality, best_knn$k),
                 train$log_rate[-rows[[f]]], best_knn$k, best_knn$closer)))

  # SVR
  inputs <- lapply(folds, \(k) {
    a <- train[-rows[[k]], ]
    list(a = svr_inputs(a, a, small), b = svr_inputs(a, train[rows[[k]], ], small),
         y = a$log_rate)
  })
  # Same inputs plus miles north and east, only to see what the RBF version would
  # gain from exact location.
  with_miles <- lapply(folds, \(k) {
    a <- train[-rows[[k]], ]; b <- train[rows[[k]], ]
    miles <- c("miles_north", "miles_east")
    spread <- sqrt(mean(vapply(a[miles], var, numeric(1)))); mid <- colMeans(a[miles])
    add <- \(x) sweep(as.matrix(x[miles]), 2, mid) / spread
    list(a = cbind(inputs[[k]]$a, add(a)), b = cbind(inputs[[k]]$b, add(b)), y = a$log_rate)
  })
  clusterExport(cluster, c("inputs", "with_miles"), envir = environment())
  svr_errors <- function(grid, kernel, data = "inputs") {
    jobs <- expand_grid(grid, fold = folds)
    est <- clusterApplyLB(cluster, seq_len(nrow(jobs)), \(i, jobs, kernel, data) {
      j <- jobs[i, ]; d <- get(data)[[j$fold]]
      unname(exp(predict(fit_svr(d$a, d$y, kernel, j$cost, j$epsilon, j$gamma), d$b)))
    }, jobs, kernel, data)
    split_est <- split(est, rep(seq_len(nrow(grid)), each = length(folds)))
    list(table = mutate(grid, error = vapply(split_est, \(p) dollar_error(gather(p), actual),
                                             numeric(1))),
         estimates = lapply(split_est, gather))
  }
  grid_linear <- list(cost = c(0.0003, 0.001, 0.003, 0.01, 0.03, 0.1),
                      epsilon = c(0.02, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5), gamma = 1)
  linear <- svr_errors(expand_grid(!!!grid_linear), "linear")
  grid_rbf <- list(cost = c(0.25, 0.5, 1, 2, 4, 8),
                   gamma = c(0.0025, 0.005, 0.01, 0.02, 0.04),
                   epsilon = c(0.05, 0.1, 0.2, 0.3))
  rbf <- svr_errors(expand_grid(!!!grid_rbf), "radial")
  pick <- \(x) which.min(x$table$error)
  best_linear <- linear$table[pick(linear), ]
  best_rbf <- rbf$table[pick(rbf), ]
  rbf_miles <- svr_errors(expand_grid(cost = c(0.5, 1, 2, 4),
                                      gamma = c(0.005, 0.01, 0.02, 0.04),
                                      epsilon = best_rbf$epsilon), "radial", "with_miles")

  estimates <- list("Neighborhood Median" = baseline, "KNN" = knn_cv,
                    "Linear Regression" = regression[[small]],
                    "Linear SVR" = linear$estimates[[pick(linear)]],
                    "RBF SVR" = rbf$estimates[[pick(rbf)]],
                    "RBF SVR with Miles (Check Only)" = rbf_miles$estimates[[pick(rbf_miles)]])
  cv <- bind_rows(lapply(names(estimates), \(m) tibble(
    model = m, id = train$id, host_id = train$host_id, fold = train$fold,
    bedrooms = train$bedrooms, nightly_rate = actual, estimate = estimates[[m]])))
  settings <- list(small = small, knn = best_knn, linear = best_linear, rbf = best_rbf)
  saveRDS(list(settings = settings, cv = cv, knn_grid = knn, linear_grid = linear$table,
               rbf_grid = rbf$table, rbf_miles_grid = rbf_miles$table),
          file.path("data/interim", paste0("tuning-", tolower(city), ".rds")))

  tidy <- \(x) mutate(x, across(where(is.double), \(v) round(v, 4)))
  show(paste0(city, ": Regression Error by Small-Neighborhood Rule"),
       tibble(Rule = names(regression),
              Error = round(vapply(regression, dollar_error, numeric(1), actual), 2)))
  show(paste0(city, ": Best KNN Settings (Edge: ", edges(best_knn, grid_knn), ")"),
       knn |> arrange(error) |> head(6) |> tidy())
  show(paste0(city, ": KNN, Best Error by Setting"),
       bind_rows(lapply(names(grid_knn), \(n) knn |> group_by(value = as.numeric(.data[[n]])) |>
         summarise(error = round(min(error), 2)) |> mutate(setting = n, .before = 1))))
  show(paste0(city, ": Best Linear SVR Settings (Edge: ", edges(best_linear, grid_linear), ")"),
       linear$table |> arrange(error) |> head(5) |> tidy())
  show(paste0(city, ": Best RBF SVR Settings (Edge: ", edges(best_rbf, grid_rbf), ")"),
       rbf$table |> arrange(error) |> head(5) |> tidy())
  show(paste0(city, ": RBF SVR with Miles, Check Only"),
       rbf_miles$table |> arrange(error) |> head(3) |> tidy())
  show(paste0(city, ": Cross-Validated Results, Training Data"),
       cv |> mutate(model = factor(model, names(estimates))) |> group_by(model) |>
         error_measures() |> mutate(across(where(is.double), \(v) round(v, 1))))
  show(paste0(city, ": Average Error in Dollars by Fold"),
       cv |> mutate(model = factor(model, names(estimates))) |> group_by(model, fold) |>
         summarise(e = round(mean(abs(estimate - nightly_rate)), 1), .groups = "drop") |>
         pivot_wider(names_from = fold, values_from = e, names_prefix = "Fold_"))
}

cluster <- makePSOCKcluster(workers)
invisible(clusterEvalQ(cluster, {
  suppressPackageStartupMessages({source("R/load-listings.R"); source("R/functions.R")
                                  source("R/models.R")})
  NULL
}))
for (city in cities) tune_city(city, cluster)
stopCluster(cluster)
