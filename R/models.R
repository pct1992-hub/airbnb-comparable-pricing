# The four models, written so that everything learned from data (scales, area
# groups, medians) comes from the training rows passed in.
# Author: Peter Thompson

library(e1071)

size_inputs <- c("guests", "bedrooms_capped", "bathrooms")
amenity_inputs <- c("free_parking", "gym", "pool", "washer", "dishwasher",
                    "patio_balcony", "hot_tub")
min_area <- 30  # fewest training listings a neighborhood needs of its own

# --- Shared preparation ----------------------------------------------------

# Give every neighborhood with enough training listings its own group. Small or
# unseen ones either share one "Other" group or join the nearest large one.
group_areas <- function(train, new, small = c("other", "nearest")) {
  small <- match.arg(small)
  big <- train |> count(neighborhood) |> filter(n >= min_area) |> pull(neighborhood)
  if (small == "other") {
    return(if_else(new$neighborhood %in% big, new$neighborhood, "Other"))
  }
  middle <- train |> filter(neighborhood %in% big) |> group_by(neighborhood) |>
    summarise(north = median(miles_north), east = median(miles_east))
  nearest <- vapply(seq_len(nrow(new)), \(i) middle$neighborhood[which.min(
    (middle$north - new$miles_north[i])^2 + (middle$east - new$miles_east[i])^2)],
    character(1))
  if_else(new$neighborhood %in% big, new$neighborhood, nearest)
}

# Counts and scores are divided by their training spread. Yes/no inputs are all
# divided by 0.5, so a rare amenity doesn't count more just for being rare.
scaled_inputs <- function(train, new) {
  numeric <- c(size_inputs, "review_score")
  middle <- vapply(train[numeric], mean, numeric(1))
  spread <- vapply(train[numeric], sd, numeric(1))
  cbind(scale(as.matrix(new[numeric]), center = middle, scale = spread),
        (as.matrix(new[amenity_inputs]) * 1 - 0.5) / 0.5)
}

# --- KNN -------------------------------------------------------------------

# Squared distance between every new listing and every training listing, kept in
# three parts so that each part can be weighted. Location is in miles, divided by
# one spread for both directions, so a mile north equals a mile east.
knn_parts <- function(train, new) {
  squared <- function(a, b) pmax(outer(rowSums(a^2), rowSums(b^2), "+") - 2 * a %*% t(b), 0)
  a <- scaled_inputs(train, new); b <- scaled_inputs(train, train)
  miles <- c("miles_north", "miles_east")
  spread <- sqrt(mean(vapply(train[miles], var, numeric(1))))
  quality <- c("review_score", amenity_inputs)
  list(size = squared(a[, size_inputs], b[, size_inputs]),
       place = squared(as.matrix(new[miles]) / spread, as.matrix(train[miles]) / spread),
       quality = squared(a[, quality], b[, quality]))
}

# The k closest training listings for each new one, nearest first.
knn_neighbors <- function(parts, place_weight, quality_weight, k) {
  distance <- sqrt(parts$size + place_weight^2 * parts$place +
                     quality_weight^2 * parts$quality)
  index <- t(apply(distance, 1, \(d) order(d)[seq_len(k)]))
  list(index = index,
       distance = matrix(distance[cbind(rep(seq_len(nrow(index)), k), c(index))],
                         ncol = k))
}

# Average the neighbors' log rates, equally or with closer ones counting more.
knn_estimate <- function(neighbors, log_rate, k, closer_counts_more) {
  rates <- matrix(log_rate[neighbors$index[, seq_len(k)]], ncol = k)
  weights <- if (closer_counts_more) 1 / (neighbors$distance[, seq_len(k)] + 0.1) else
    matrix(1, nrow(rates), k)
  exp(rowSums(rates * weights) / rowSums(weights))
}

# --- Regression and SVR ----------------------------------------------------

fit_regression <- function(train, small) {
  train$area <- group_areas(train, train, small)
  lm(reformulate(c(size_inputs, "review_score", amenity_inputs, "area"), "log_rate"),
     data = train)
}
predict_regression <- function(fit, train, new, small) {
  new$area <- group_areas(train, new, small)
  exp(unname(predict(fit, new)))
}

# The same scaled inputs plus one yes/no column per neighborhood group.
svr_inputs <- function(train, new, small) {
  groups <- sort(unique(group_areas(train, train, small)))
  area <- outer(group_areas(train, new, small), groups, "==") * 1
  colnames(area) <- paste0("area_", groups)
  cbind(scaled_inputs(train, new), (area - 0.5) / 0.5)
}
fit_svr <- function(x, log_rate, kernel, cost, epsilon, gamma = 1) {
  svm(x, log_rate, type = "eps-regression", kernel = kernel, scale = FALSE,
      cost = cost, epsilon = epsilon, gamma = gamma, cachesize = 400)
}
