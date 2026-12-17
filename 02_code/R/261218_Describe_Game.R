# =============================================================================
# Script: 261218_Describe_Game.R
# Purpose: Answer Task 4 basic description questions about Terraria.
#          Stores each answer in named objects for transparency and printing,
#          and generates report-ready figures following Assignment Guidelines.
# Team: 005 | Game: Terraria (gameid = 105600)
# Inputs:  01_data/raw/top100.RData
#          01_data/raw/gamedetails.RData
#          01_data/raw/gamesummary.RData
#          01_data/reviews_final.RData
# Outputs: 03_report/graphs/playtime_at_review_hist.png
#          03_report/graphs/reviews_over_time.png
# =============================================================================

# Load required packages
library(dplyr)      # data manipulation
library(ggplot2)    # plotting

# -----------------------------------------------------------------------------
# 0. Load all four datasets from Task 2 and Task 3
# -----------------------------------------------------------------------------
load("01_data/raw/top100.RData")        # top 100 Steam games (dataframe `top100`)
load("01_data/raw/gamedetails.RData")   # Terraria details (list `details`)
load("01_data/raw/gamesummary.RData")   # Terraria summary (dataframe `gamesummary`)
load("01_data/reviews_final.RData")     # cleaned reviews (dataframe `reviews_final`)

# -----------------------------------------------------------------------------
# 1. Basic game information (from `details` list)
# -----------------------------------------------------------------------------
game.name        <- details$name
game.genre       <- paste(details$genres$description, collapse = ", ")
game.developer   <- paste(details$developers, collapse = ", ")
game.publisher   <- paste(details$publishers, collapse = ", ")
game.release     <- details$release_date$date
game.age         <- details$required_age
game.description <- details$short_description

# -----------------------------------------------------------------------------
# 2. Price information (from `gamesummary` dataframe)
# -----------------------------------------------------------------------------
# gamesummary$price_final was computed in Task 2 as price_overview$final / 100
# because Steam returns price in cents (e.g. 999 = 9.99 USD).
game.price.final    <- gamesummary$price_final[1]
game.price.currency <- gamesummary$price_currency[1]
game.is.free        <- gamesummary$is_free[1]

# Format price nicely for printing
if (is.na(game.price.final)) {
  game.price.formatted <- "Price not available"
} else if (isTRUE(game.is.free)) {
  game.price.formatted <- "Free to play"
} else {
  game.price.formatted <- paste0(game.price.final, " ", game.price.currency)
}

# -----------------------------------------------------------------------------
# 3. Owner count (from `top100` SteamSpy data)
# -----------------------------------------------------------------------------
# SteamSpy reports owners as a range string, e.g. "20,000,000 .. 50,000,000".
# We look up Terraria (appid 105600) in the top100 dataframe.
owners_row <- top100[top100$appid == 105600, ]
if (nrow(owners_row) == 0) {
  owners_from_top100 <- NA
} else {
  owners_from_top100 <- owners_row$owners[1]
}

# -----------------------------------------------------------------------------
# 4. Review counts and dates (from `reviews_final`)
# -----------------------------------------------------------------------------
n.reviews.collected <- nrow(reviews_final)

# voted_up is logical TRUE for recommended reviews, FALSE for not recommended
n.reviews.positive   <- sum(reviews_final$voted_up == TRUE, na.rm = TRUE)
n.reviews.negative   <- sum(reviews_final$voted_up == FALSE, na.rm = TRUE)
pct.reviews.positive <- n.reviews.positive / n.reviews.collected

# First and last review timestamps in our collected sample
first.review.date <- min(reviews_final$timestamp_created, na.rm = TRUE)
last.review.date  <- max(reviews_final$timestamp_created, na.rm = TRUE)

# Total positive/negative counts for the whole game from the API
# (NA if the appdetails endpoint did not return recommendations for Terraria)
total_positive_api <- gamesummary$positive[1]
total_negative_api <- gamesummary$negative[1]

# -----------------------------------------------------------------------------
# 5. Playtime statistics
# -----------------------------------------------------------------------------
# author.playtime_forever    = total minutes the user has played the game
# author.playtime_at_review  = minutes played when the review was written
# Convert to hours for readability.
playtime_forever_hours   <- reviews_final$author.playtime_forever / 60
playtime_at_review_hours <- reviews_final$author.playtime_at_review / 60

# Median is more informative than mean for skewed playtime distributions
playtime.forever.median   <- median(playtime_forever_hours, na.rm = TRUE)
playtime.at.review.median <- median(playtime_at_review_hours, na.rm = TRUE)

# Summary statistics (min, quartiles, median, mean, max)
playtime.forever.summary   <- summary(playtime_forever_hours)
playtime.at.review.summary <- summary(playtime_at_review_hours)

# -----------------------------------------------------------------------------
# 6. Print all answers to the console for copy into the report
# -----------------------------------------------------------------------------
cat("===== TASK 4: BASIC DESCRIPTION OF TERRARIA =====\n")
cat("Game name           :", game.name, "\n")
cat("Genre(s)            :", game.genre, "\n")
cat("Developer           :", game.developer, "\n")
cat("Publisher           :", game.publisher, "\n")
cat("Release date        :", game.release, "\n")
cat("Age rating          :", game.age, "\n")
cat("Short description   :", game.description, "\n")
cat("Price               :", game.price.formatted, "\n")
cat("Owners (SteamSpy)   :", owners_from_top100, "\n")
cat("Reviews collected   :", n.reviews.collected, "\n")
cat("Positive reviews    :", n.reviews.positive,
    sprintf("(%.1f%%)", pct.reviews.positive * 100), "\n")
cat("Negative reviews    :", n.reviews.negative, "\n")
cat("Total positive (API):", total_positive_api, "\n")
cat("Total negative (API):", total_negative_api, "\n")
cat("First review date   :", format(first.review.date), "\n")
cat("Last review date    :", format(last.review.date), "\n")
cat("Median playtime ever (h)     :", round(playtime.forever.median, 1), "\n")
cat("Median playtime at review (h):", round(playtime.at.review.median, 1), "\n")

# Print summary tables
cat("\n--- Playtime forever summary (hours) ---\n")
print(round(playtime.forever.summary, 1))

cat("\n--- Playtime at review summary (hours) ---\n")
print(round(playtime.at.review.summary, 1))

# -----------------------------------------------------------------------------
# 7. Report-ready plots (Guidelines-compliant)
# -----------------------------------------------------------------------------

# Standard theme for all report figures
# base_size = 13 -> readable when printed on A4
# legend.position = "bottom" -> never hides data
theme_report <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(size = 15, face = "bold", hjust = 0.5),
      plot.subtitle    = element_text(size = 11, hjust = 0.5),
      axis.title       = element_text(size = 12),
      axis.text        = element_text(size = 11),
      legend.text      = element_text(size = 11),
      legend.title     = element_text(size = 12),
      legend.position  = "bottom",
      panel.grid.minor = element_blank()
    )
}

# -----------------------------------------------------------------------------
# Figure 1: Playtime at review (hours, log10 offset by +0.1 for zeros)
# -----------------------------------------------------------------------------
# playtime_at_review can be 0 minutes; log10(0) = -Inf.
# We add 0.1 h (~6 min) so zeros appear on the log axis and relabel tick 0.1 -> "0".
p_playtime <- ggplot(
  reviews_final,
  aes(x = (author.playtime_at_review / 60) + 0.1)
) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  scale_x_log10(breaks = c(0.1, 1, 10, 100, 1000),
                labels = c("0", "1", "10", "100", "1000")) +
  labs(
    title    = "Playtime before writing a review (Terraria)",
    subtitle = "Log10 scale; 0-hour reviews shown at 0",
    x        = "Playtime at review (hours, log scale)",
    y        = "Number of reviews"
  ) +
  theme_report()

ggsave("03_report/graphs/playtime_at_review_hist.png",
       p_playtime, width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# Figure 2: Weekly review volume
# -----------------------------------------------------------------------------
# Weekly bins keep bars readable; dates angled 45 degrees so they do not overlap.
reviews_weekly <- reviews_final %>%
  mutate(week = as.Date(cut(timestamp_created, breaks = "week"))) %>%
  count(week)

p_time <- ggplot(reviews_weekly, aes(x = week, y = n)) +
  geom_col(fill = "steelblue", width = 0.8) +
  labs(
    title    = "Weekly number of collected Terraria reviews",
    subtitle = paste0("Sample span: ",
                      format(min(reviews_final$timestamp_created), "%Y-%m-%d"),
                      " to ",
                      format(max(reviews_final$timestamp_created), "%Y-%m-%d")),
    x        = "Week",
    y        = "Number of reviews"
  ) +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("03_report/graphs/reviews_over_time.png",
       p_time, width = 6.5, height = 4, dpi = 300)

cat("\nSaved plots to 03_report/graphs/\n")