# Check the listings in five cities before choosing two.
# Author: Peter Thompson
#
# Reports how complete the price column is and counts how many listings survive
# each filter. Fits no models. The filters live in R/load-listings.R.
#
# Run from the project folder. Name one or more cities, or none for all five:
#   Rscript R/01-check-data.R
#   Rscript R/01-check-data.R Chicago "San Diego"

source("R/load-listings.R")

chosen <- commandArgs(trailingOnly = TRUE)
if (length(chosen) > 0) {
  unknown <- setdiff(chosen, names(files))
  if (length(unknown) > 0) stop("Unknown city: ", paste(unknown, collapse = ", "))
  files <- files[chosen]
}

listings <- bind_rows(Map(load_city, files, names(files)))

share_priced <- function(data, ...) {
  data |>
    group_by(city, ...) |>
    summarise(Listings = n(), Priced = sum(has_price),
              Percent_Priced = round(100 * mean(has_price), 1),
              .groups = "drop")
}

show("Price Completeness by City", share_priced(listings))
show("Collection Dates", listings |> group_by(city) |>
       summarise(First = min(last_scraped), Last = max(last_scraped)))
show("Unparsed Price Text", listings |>
       filter(!is.na(price_text), is.na(price)) |> count(city, price_text))
show("Price Completeness by Recent Reviews", share_priced(listings, recent_review))
show("Price Completeness by Short Stay", share_priced(listings, short_stay))
show("Price Completeness by Room Type", share_priced(listings, room_type))
show("Price Completeness by Source", share_priced(listings, source))
show("Price Completeness by Availability Flag",
     share_priced(listings, has_availability))
show("Price Completeness by Recent Reviews, Short Stay and Entire Home",
     share_priced(listings, recent_review, short_stay, entire_home))

show("Listings Remaining after Each Filter",
     listings |> group_by(city) |> group_modify(~ filter_steps(.x)) |> ungroup())

before_weeknight_rule <- filter(listings, has_price, fresh, recent_review,
                                entire_home, nightly_stay, near_date, has_rate)

show("Weekend vs. Weeknight Quotes, Median Nightly Rate",
     before_weeknight_rule |> filter(bedrooms %in% 1:3) |>
       group_by(city, bedrooms, weekend_quote) |>
       summarise(Listings = n(), Rate = round(median(nightly_rate)),
                 .groups = "drop"))

before_price_rule <- filter(before_weeknight_rule, weeknight)

show("What the Raw Price Contains, before the Price Rule",
     before_price_rule |> group_by(city) |>
       summarise(Listings = n(), Percent_with_Tax = round(100 * mean(tax > 0), 1),
                 Percent_Discounted = round(100 * mean(discount > 0), 1),
                 Median_Raw_Price = median(price),
                 Median_Nightly_Rate = median(nightly_rate),
                 Differs_Over_10_Percent =
                   round(100 * mean(abs(price / nightly_rate - 1) > .1), 1)))

show("Quoted Stay Length in Nights", before_price_rule |> count(city, quote_nights) |>
       pivot_wider(names_from = city, values_from = n, values_fill = 0L) |>
       arrange(quote_nights))

show("Candidate Price Limits", before_price_rule |> group_by(city) |>
       summarise(Under_50 = sum(nightly_rate < 50), Under_75 = sum(nightly_rate < 75),
                 Over_1000 = sum(nightly_rate > 1000),
                 Over_1500 = sum(nightly_rate > 1500),
                 Over_2000 = sum(nightly_rate > 2000)))

usable <- filter(before_price_rule, price_ok)

show("Nightly Rate Percentiles, Usable Listings", usable |> group_by(city) |>
       reframe(Percentile = c(0, 1, 5, 25, 50, 75, 95, 99, 100),
               Rate = round(quantile(nightly_rate, Percentile / 100))) |>
       pivot_wider(names_from = city, values_from = Rate))

show("Missing Values among Usable Listings", usable |> group_by(city) |>
       summarise(across(c(bedrooms, beds, bathrooms, bathrooms_text, amenities,
                          review_scores_rating, latitude, accommodates),
                        ~ sum(is.na(.x)))))

show("Bedrooms, Usable Listings", usable |> count(city, bedrooms) |>
       pivot_wider(names_from = city, values_from = n, values_fill = 0L))

show("Host Concentration, Usable Listings", usable |> count(city, host_id) |>
       group_by(city) |>
       summarise(Hosts = n(), Listings = sum(n), Largest_Host = max(n),
                 Top_10_Hosts_Percent =
                   round(100 * sum(head(sort(n, decreasing = TRUE), 10)) / sum(n), 1),
                 Percent_from_Hosts_with_10_Plus =
                   round(100 * sum(n[n >= 10]) / sum(n), 1)))

show("Neighborhood Coverage, Usable Listings",
     usable |> count(city, neighbourhood_cleansed) |> group_by(city) |>
       summarise(Neighborhoods = n(), Median_Listings = median(n),
                 With_Under_10 = sum(n < 10), With_30_Plus = sum(n >= 30)))

show("Baseline Cells (Neighborhood by Bedrooms)",
     usable |> count(city, neighbourhood_cleansed, bedrooms) |> group_by(city) |>
       summarise(Cells = n(), Cells_Under_5 = sum(n < 5),
                 Percent_Listings_in_Cells_Under_5 =
                   round(100 * sum(n[n < 5]) / sum(n), 1)))

amenity_words <- c(Parking = "parking", Free_On_Site_Parking = "free.*(driveway|garage|carport|on premises)",
  Free_Street_Parking = "free street parking",
  Pool = "\\bpool\\b(?! table)", Gym = "\\bgym\\b", Washer = "\\bwasher\\b",
  Air_Conditioning = "air conditioning|\\bac\\b", Elevator = "elevator",
  Hot_Tub = "hot tub", Kitchen = "\\bkitchen\\b", Wifi = "wifi",
  Pets_Allowed = "pets allowed", Waterfront = "waterfront",
  Dishwasher = "dishwasher", Workspace = "dedicated workspace",
  Patio_or_Balcony = "patio|balcony")
# Test each amenity on its own, so a match can't run across two amenities.
has_amenity <- function(text, pattern) {
  items <- str_extract_all(str_to_lower(coalesce(text, "")), '"(?:[^"\\\\]|\\\\.)*"')
  vapply(items, \(x) any(str_detect(x, pattern)), logical(1))
}
amenity_share <- lapply(names(amenity_words), \(a) usable |>
  mutate(hit = has_amenity(amenities, amenity_words[[a]])) |>
  group_by(city) |>
  summarise(Amenity = a, Percent = round(100 * mean(hit), 1), .groups = "drop"))
show("Amenity Share, Usable Listings", bind_rows(amenity_share) |>
       pivot_wider(names_from = city, values_from = Percent))
