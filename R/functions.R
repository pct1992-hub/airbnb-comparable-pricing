# Baseline, error measures, and chart style shared by the later scripts.
# Author: Peter Thompson

library(ggplot2)

min_group <- 5  # fewest training listings a baseline group needs

# Median rate for the same neighborhood and bedroom count. Thin groups use the
# citywide median for that bedroom count. If even that has fewer than five
# listings, which happens only for very large homes, use the citywide median for
# the nearest bedroom count that has enough.
baseline_estimate <- function(train, new) {
  local <- train |>
    group_by(neighborhood, bedrooms) |>
    summarise(local_n = n(), local_median = median(nightly_rate), .groups = "drop") |>
    filter(local_n >= min_group)
  citywide <- train |>
    group_by(bedrooms) |>
    summarise(city_n = n(), city_median = median(nightly_rate)) |>
    filter(city_n >= min_group)
  nearest <- vapply(new$bedrooms, \(b) which.min(abs(citywide$bedrooms - b)), integer(1))
  new |>
    left_join(local, by = c("neighborhood", "bedrooms")) |>
    mutate(
      estimate = coalesce(local_median, citywide$city_median[nearest]),
      source = case_when(
        !is.na(local_median) ~ "Neighborhood and Bedrooms",
        citywide$bedrooms[nearest] == bedrooms ~ "Citywide, Same Bedrooms",
        TRUE ~ "Citywide, Nearest Bedroom Count")
    )
}

# Bias is the average of estimate minus actual, so negative means too low.
error_measures <- function(data) {
  data |>
    summarise(
      Listings = n(),
      Average_Error_Dollars = mean(abs(estimate - nightly_rate)),
      Median_Percent_Error = 100 * median(abs(estimate / nightly_rate - 1)),
      Bias_Dollars = mean(estimate - nightly_rate),
      Percent_within_20 = 100 * mean(abs(estimate / nightly_rate - 1) <= 0.20),
      .groups = "drop")
}

ink <- "#191919"
muted <- "#666666"
blue <- "#257de0"

theme_report <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", color = ink, size = 14),
          plot.title.position = "plot",
          plot.subtitle = element_text(color = muted),
          plot.caption = element_text(color = muted, hjust = 0),
          plot.caption.position = "plot",
          axis.title = element_text(color = muted), axis.text = element_text(color = muted),
          strip.text = element_text(face = "bold", color = ink, hjust = 0),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#e6e6e6", linewidth = 0.3),
          plot.background = element_rect(fill = "white", color = NA))
}

# The low and high end of the comparables' own rates, trimmed by `tail` on each
# side. `rates` has one row per listing and one column per comparable.
comparables_range <- function(rates, tail) {
  ends <- t(apply(rates, 1, quantile, probs = c(tail, 1 - tail), names = FALSE))
  tibble(lower = ends[, 1], upper = ends[, 2])
}
