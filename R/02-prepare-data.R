# Filter the listings, build the features, and split each city by host.
# Author: Peter Thompson
#
# Writes one file per city to data/interim/. Those files hold listing-level data,
# so keep the folder out of GitHub.
#
# Run from the project folder: Rscript R/02-prepare-data.R

source("R/load-listings.R")

cities <- c("Chicago", "Austin")
split_seed <- 2026
test_share <- 0.20
n_folds <- 5

# City centers for measuring miles east and north: State and Madison, and the
# Texas State Capitol.
centers <- list(Chicago = c(lat = 41.8820, lon = -87.6278),
                Austin = c(lat = 30.2747, lon = -97.7404))

# One pattern per approved amenity, matched against one amenity at a time.
amenity_patterns <- c(
  free_parking = "^free .*on premises",
  gym = "\\bgym\\b(?!.*nearby)",
  pool = "\\bpool\\b(?! (table|view|toys|cover))",
  washer = "\\bwasher\\b",
  dishwasher = "\\bdishwasher\\b",
  patio_balcony = "\\b(patio|balcony)\\b",
  hot_tub = "\\bhot tub\\b"
)

amenity_items <- function(text) {
  lapply(text, \(x) str_to_lower(unlist(fromJSON(x, simplifyVector = FALSE))))
}

add_features <- function(data, city) {
  center <- centers[[city]]
  items <- amenity_items(data$amenities)
  for (name in names(amenity_patterns)) {
    data[[name]] <- vapply(items, \(x) any(str_detect(x, amenity_patterns[[name]])),
                           logical(1))
  }
  data |>
    mutate(
      # "Half-bath" has no digit. Everything else starts with a number.
      bathrooms = if_else(str_detect(bathrooms_text, regex("^half", ignore_case = TRUE)),
                          0.5, suppressWarnings(parse_number(bathrooms_text))),
      # Blank bedrooms are one-room places such as tiny homes, so count them as
      # studios, which Airbnb records as zero bedrooms.
      bedrooms_blank = is.na(bedrooms),
      bedrooms = coalesce(bedrooms, 0),
      # Rates level off in large homes, so the models count bedrooms only up to
      # five. The baseline still uses the full count.
      bedrooms_capped = pmin(bedrooms, 5),
      # Convert degrees to miles so north and east count equally.
      miles_north = (latitude - center[["lat"]]) * 69.05,
      miles_east = (longitude - center[["lon"]]) * 69.17 *
        cos(center[["lat"]] * pi / 180),
      log_rate = log(nightly_rate)
    ) |>
    select(id, host_id, city, neighborhood = neighbourhood_cleansed,
           property_type, nightly_rate, log_rate, guests = accommodates,
           bedrooms, bedrooms_capped, bedrooms_blank, bathrooms,
           review_score = review_scores_rating, all_of(names(amenity_patterns)),
           latitude, longitude, miles_north, miles_east, checkin, quote_nights)
}

# Split by host, so no host is in both training and test, or in two folds.
# Hosts are grouped by size first, so large and small hosts land in every part.
split_by_host <- function(data) {
  set.seed(split_seed)
  hosts <- data |>
    count(host_id, name = "host_size") |>
    mutate(size_group = cut(host_size, c(0, 1, 3, 9, 24, Inf))) |>
    arrange(host_id) |>
    slice_sample(prop = 1) |>
    group_by(size_group) |>
    mutate(in_test = row_number() <= round(n() * test_share)) |>
    group_by(size_group, in_test) |>
    mutate(fold = if_else(in_test, NA_integer_,
                          (row_number() - 1L) %% n_folds + 1L)) |>
    ungroup() |>
    mutate(split = if_else(in_test, "test", "train"))
  left_join(data, select(hosts, host_id, host_size, split, fold), by = "host_id")
}

dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)

for (city in cities) {
  raw <- load_city(files[[city]], city)
  steps <- filter_steps(raw)
  show(paste0(city, ": Listings Remaining after Each Filter"), steps)

  prepared <- raw |> apply_filters() |> add_features(city) |> split_by_host()

  # Stop if anything a model needs is missing, or if a host crosses the split.
  inputs <- c("log_rate", "guests", "bedrooms", "bathrooms", "review_score",
              names(amenity_patterns), "miles_north", "miles_east", "neighborhood")
  stopifnot(!anyNA(prepared[inputs]), !anyDuplicated(prepared$id))
  crossing <- prepared |> distinct(host_id, split, fold) |> count(host_id)
  stopifnot(all(crossing$n == 1))

  show(paste0(city, ": Split by Host"),
       prepared |> mutate(Part = if_else(split == "test", "Test",
                                         paste("Training Fold", fold))) |>
         group_by(Part) |>
         summarise(Listings = n(), Hosts = n_distinct(host_id),
                   Largest_Host = max(host_size)) |>
         mutate(Percent_of_Listings = round(100 * Listings / sum(Listings), 1)))
  show(paste0(city, ": Listings with Blank Bedrooms, Counted as Studios"),
       prepared |> filter(bedrooms_blank) |> count(property_type))

  saveRDS(prepared, file.path("data/interim", paste0(tolower(city), ".rds")))
  saveRDS(steps, file.path("data/interim", paste0("filters-", tolower(city), ".rds")))
}
