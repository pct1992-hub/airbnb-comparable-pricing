# Load and filter Inside Airbnb listings. Every script uses this file, so the
# filters are the same everywhere.
# Author: Peter Thompson

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
  library(purrr)
  library(jsonlite)
})

files <- c(
  Boston  = "data/raw/boston-2026-09-19-listings.csv.gz",
  Chicago = "data/raw/chicago-2026-09-19-listings.csv.gz",
  Nashville = "data/raw/nashville-2026-09-19-listings.csv.gz",
  Austin = "data/raw/austin-2026-09-17-listings.csv.gz",
  `San Diego` = "data/raw/san-diego-2026-09-20-listings.csv.gz"
)
needed <- c(
  "id", "host_id", "last_scraped", "source", "price", "room_type",
  "property_type", "neighbourhood_cleansed", "latitude", "longitude",
  "accommodates", "bedrooms", "beds", "bathrooms", "bathrooms_text",
  "amenities", "minimum_nights", "has_availability", "availability_365",
  "number_of_reviews", "number_of_reviews_ltm", "last_review",
  "review_scores_rating", "calculated_host_listings_count",
  "price_quote_checkin_date", "price_quote_checkout_date", "price_quote_raw"
)

# Approved rules. Change them here and rerun every script.
max_nights  <- 7     # longest minimum stay and longest quoted stay to keep
max_lead    <- 60    # furthest check-in date to keep, in days after collection
price_low   <- 50    # lowest nightly rate to keep, in dollars
price_high  <- 1500  # highest nightly rate to keep, in dollars
not_a_home  <- "hotel|aparthotel|boat|camper|rv|campsite|tent|tipi"

# The price column is the total for one quoted stay divided by its nights.
# Some quotes add tax and some subtract a discount, so read the line items and
# recover the nightly rate before both.
read_quote <- function(text) {
  if (is.na(text)) {
    return(list(rate_total = NA_real_, tax = NA_real_, discount = NA_real_,
                monthly = NA))
  }
  quote <- fromJSON(text, simplifyVector = FALSE)$quote
  items <- quote$raw_price_line_items
  type <- vapply(items, \(x) x$item_type, character(1))
  amount <- as.numeric(vapply(items, \(x) as.character(x$amount), character(1)))
  list(
    rate_total = if (any(type == "nightly_subtotal"))
      sum(amount[type == "nightly_subtotal"]) else NA_real_,
    tax = sum(amount[type == "taxes"]),
    discount = -sum(amount[type == "discount_amount"]),
    monthly = isTRUE(quote$is_monthly_priced)
  )
}

# Everything is read as text first, so no value is silently turned into NA.
load_city <- function(path, city) {
  raw <- read_csv(path, col_types = cols(.default = col_character()),
                  progress = FALSE)
  missing_cols <- setdiff(needed, names(raw))
  if (length(missing_cols) > 0) {
    stop(city, " is missing columns: ", paste(missing_cols, collapse = ", "))
  }
  if (anyDuplicated(raw$id) > 0) stop(city, " has duplicate listing ids")

  raw |>
    select(all_of(needed)) |>
    bind_cols(bind_rows(lapply(raw$price_quote_raw, read_quote))) |>
    mutate(
      city = city,
      price_text = price,
      price = parse_number(price, na = c("", "NA", "N/A")),
      across(c(latitude, longitude, accommodates, bedrooms, beds, bathrooms,
               minimum_nights, availability_365, number_of_reviews,
               number_of_reviews_ltm, review_scores_rating,
               calculated_host_listings_count), as.numeric),
      last_review = as.Date(last_review),
      last_scraped = as.Date(last_scraped),
      checkin = as.Date(price_quote_checkin_date),
      quote_nights = as.integer(as.Date(price_quote_checkout_date) - checkin),
      lead_days = as.integer(checkin - last_scraped),
      nightly_rate = rate_total / quote_nights,
      # Night 0 is the check-in night. %u is 5 for Friday and 6 for Saturday.
      weekend_quote = map2_lgl(checkin, quote_nights, \(start, n)
        !is.na(start) && any(format(start + seq_len(n) - 1, "%u") %in% c("5", "6"))),
      weeknight = !is.na(checkin) & !weekend_quote,
      fresh = coalesce(source, "") != "previous scrape",
      has_price = !is.na(price) & price > 0,
      recent_review = coalesce(number_of_reviews_ltm, 0) >= 1,
      short_stay = !is.na(minimum_nights) & minimum_nights < 30,
      nightly_stay = coalesce(minimum_nights <= max_nights &
                                quote_nights <= max_nights & !monthly, FALSE),
      near_date = coalesce(lead_days <= max_lead, FALSE),
      entire_home = room_type == "Entire home/apt" &
        !str_detect(property_type, regex(paste0("\\b(", not_a_home, ")\\b|houseboat"),
                                         ignore_case = TRUE)),
      has_rate = !is.na(nightly_rate),
      price_ok = coalesce(between(nightly_rate, price_low, price_high), FALSE)
    )
}


# The approved filters, in order.
filters <- c(
  "Has a Price" = "has_price",
  "Collected This Time, Not Carried Over" = "fresh",
  "Review in Last 12 Months" = "recent_review",
  "Entire Homes Only" = "entire_home",
  "Nightly Stays (7 Nights or Fewer)" = "nightly_stay",
  "Check-In within 60 Days" = "near_date",
  "Weeknight Quote (Sunday to Thursday)" = "weeknight",
  "Nightly Rate Can Be Read" = "has_rate",
  "Nightly Rate $50 to $1,500" = "price_ok"
)

# Each filter is applied in order, so "Removed" depends on the order.
filter_steps <- function(data) {
  out <- tibble(Step = "All Listings", Remaining = nrow(data),
                Hosts = n_distinct(data$host_id))
  for (label in names(filters)) {
    data <- data[data[[filters[[label]]]], ]
    out <- add_row(out, Step = label, Remaining = nrow(data),
                   Hosts = n_distinct(data$host_id))
  }
  mutate(out, Removed = lag(Remaining) - Remaining, .after = Remaining)
}

apply_filters <- function(data) data[rowSums(!data[filters]) == 0, ]

show <- function(title, table) {
  cat("\n## ", title, "\n\n", sep = "")
  print(as.data.frame(table), row.names = FALSE)
}
