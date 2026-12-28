# Explore prices and score the neighborhood median baseline.
# Author: Peter Thompson
#
# Uses training data only. The test set is dropped on the first line that reads
# the data, and stays unopened until every model is final.
#
# Run from the project folder, after 02: Rscript R/03-explore-and-baseline.R

source("R/load-listings.R")
source("R/functions.R")

train <- bind_rows(lapply(c("Chicago", "Austin"), \(city)
  readRDS(file.path("data/interim", paste0(tolower(city), ".rds"))) |>
    filter(split == "train"))) |>
  mutate(city = factor(city, c("Chicago", "Austin")))
stopifnot(!any(train$split == "test"))

# --- Explore ---------------------------------------------------------------

by_bedrooms <- train |>
  mutate(Bedrooms = factor(if_else(bedrooms >= 6, "6+", as.character(bedrooms)),
                           c(0:5, "6+"), c("Studio", 1:5, "6+"))) |>
  group_by(city, Bedrooms) |>
  summarise(Listings = n(), Lower_Quarter = quantile(nightly_rate, .25),
            Median = median(nightly_rate), Upper_Quarter = quantile(nightly_rate, .75),
            .groups = "drop")
show("Weeknight Rate by Bedrooms, Training Data",
     mutate(by_bedrooms, across(where(is.double), round)))

# Compare each listing with the city median for its bedroom count, so that a
# neighborhood of large homes doesn't look expensive only because of size.
relative <- train |>
  group_by(city, bedrooms) |>
  filter(n() >= min_group) |>
  mutate(relative = nightly_rate / median(nightly_rate)) |>
  ungroup()
by_area <- relative |>
  group_by(city, neighborhood) |>
  summarise(Listings = n(), Hosts = n_distinct(host_id),
            Rate_vs_City = round(median(relative), 2), .groups = "drop") |>
  filter(Listings >= 30)
for (c in levels(train$city)) {
  one <- by_area |> filter(city == c) |> arrange(desc(Rate_vs_City))
  show(paste0(c, ": Highest and Lowest Areas, Compared with Homes of the Same Size"),
       bind_rows(head(one, 5), tail(one, 5)))
}

dir.create("figures", showWarnings = FALSE)

price_plot <- ggplot(by_bedrooms, aes(Bedrooms, Median)) +
  geom_linerange(aes(ymin = Lower_Quarter, ymax = Upper_Quarter),
                 color = "#9dc8f7", linewidth = 3) +
  geom_point(color = blue, size = 3) +
  geom_text(aes(y = Upper_Quarter, label = scales::dollar(Median, accuracy = 1)),
            vjust = -0.8, size = 3.4, color = ink) +
  facet_wrap(~city) +
  scale_y_continuous(labels = scales::dollar, limits = c(0, NA),
                     expand = expansion(mult = c(0, .08))) +
  labs(title = "Weeknight Asking Rates Rise with Bedrooms",
       subtitle = "Dots and labels are medians. Bars cover the middle half of listings.",
       x = "Bedrooms", y = "Nightly Rate before Tax and Discounts",
       caption = "Source: Inside Airbnb, September 2026. Training data only.") +
  theme_report()
ggsave("figures/rate-by-bedrooms.png", price_plot, width = 9, height = 4.8, dpi = 150)

# --- Baseline --------------------------------------------------------------

# Score each fold with medians taken from the other four, so no listing helps
# set its own estimate and no host is on both sides.
cross_validate <- function(data) {
  bind_rows(lapply(sort(unique(data$fold)), \(k)
    baseline_estimate(filter(data, fold != k), filter(data, fold == k))))
}
scored <- train |> group_split(city) |> lapply(cross_validate) |> bind_rows()
stopifnot(nrow(scored) == nrow(train), !anyNA(scored$estimate))

rounded <- function(x) mutate(x, across(where(is.double), \(v) round(v, 1)))
show("Baseline, Cross-Validated on Training Data",
     scored |> group_by(city) |> error_measures() |> rounded())
show("Baseline by Fold", scored |> group_by(city, fold) |> error_measures() |> rounded())
show("Baseline by Source of Estimate",
     scored |> group_by(city, source) |> error_measures() |> rounded())
show("Baseline by Bedrooms", scored |>
       mutate(Bedrooms = if_else(bedrooms >= 6, "6+", as.character(bedrooms))) |>
       group_by(city, Bedrooms) |> error_measures() |> rounded())

# How much does the neighborhood add over bedrooms alone?
city_only <- train |> group_split(city) |>
  lapply(\(d) cross_validate(mutate(d, neighborhood = "All"))) |> bind_rows()
show("Bedrooms Only, for Comparison",
     city_only |> group_by(city) |> error_measures() |> rounded())
