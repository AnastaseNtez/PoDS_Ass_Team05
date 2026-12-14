#*******************************************************************************
#* Loop to collect more game reviews
#*
#*******************************************************************************

# clear workspace
rm(list = ls())

# load necessary packages
library(httr)
library(jsonlite)
library(lubridate)

# gameid of CSGO - you can change it!
gameid <- 730

# Maximum number of requests (each returns up to 100 reviews)
n <- 10

# pre-allocate a list to collect results efficiently
rev.list <- vector("list", n)

# initialise cursor
cursor <- "*"

for (i in 1:n) {
  
  # build input_json parameter for the new API
  input_json <- toJSON(list(
    appid        = gameid,
    filter       = 1L,
    languages    = list("english"),
    cursor       = cursor,
    num_per_page = 100L
  ), auto_unbox = TRUE)
  
  # run the API query for batch i
  rev.request <- GET(
    url   = "https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/",
    query = list(input_json = input_json)
  )
  
  # check for HTTP errors (e.g. 429 rate limit, 500 server error)
  if (http_error(rev.request)) {
    message("HTTP error: ", status_code(rev.request), " on iteration ", i, ". Stopping.")
    break
  }
  
  # convert response to string and parse JSON
  reviews.raw  <- content(rev.request, as = "text", encoding = "UTF-8")
  reviews.list <- fromJSON(reviews.raw)
  reviews      <- reviews.list$response$reviews
  
  # if the API returns no reviews, stop the loop
  if (is.null(reviews)) {
    message("No further reviews returned on iteration ", i, ". Stopping.")
    break
  }
  
  # unnest author nested data frame
  reviews <- do.call("data.frame", reviews)
  
  # check if reviews contain expected column; break if exhausted
  if (!('recommendationid' %in% names(reviews))) {
    message("No further recent reviews available for App ID #", gameid,
            ". Query ", i, " of ", n, " aborted.")
    break
  }
  
  # fix data types
  reviews$recommendationid    <- as.character(reviews$recommendationid)
  reviews$weighted_vote_score <- as.numeric(reviews$weighted_vote_score)
  
  # convert Unix timestamps to date-time format
  reviews$timestamp_created  <- as_datetime(reviews$timestamp_created)
  reviews$timestamp_updated  <- as_datetime(reviews$timestamp_updated)
  reviews$author.last_played <- as_datetime(reviews$author.last_played)
  
  # align columns with previous batches to avoid rbind failures
  if (i > 1) {
    collected_cols <- names(rev.list[[which(!sapply(rev.list, is.null))[1]]])
    shared_cols    <- intersect(collected_cols, names(reviews))
    rev.list       <- lapply(rev.list, function(x) if (!is.null(x)) x[, shared_cols, drop = FALSE] else NULL)
    reviews        <- reviews[, shared_cols, drop = FALSE]
  }
  
  # store result in pre-allocated list
  rev.list[[i]] <- reviews
  
  # extract cursor for next page
  cursor <- reviews.list$response$cursor
  
  # print progress
  message("Iteration ", i, " of ", n, " — ", i * 100, " reviews collected so far.")
  
  # respect API rate limit of 1 request per second
  Sys.sleep(1)
  
}

# combine all results into one data frame
game.rev <- do.call(rbind, rev.list)

# remove duplicates
game.rev <- game.rev[!duplicated(game.rev), ]

save(game.rev, file = "gamerev.RData")



##### Some ideas from the AI



# =============================================================================
# Steam Review Analysis — CS:GO (App ID 730)
# Covers 7 analyses: playtime/sentiment, time series, funny vs helpful,
# hardware segmentation, reviewer experience, text length,
# refund analysis
# =============================================================================

library(dplyr)
library(ggplot2)
library(lubridate)

load("gamerev.RData")


# -----------------------------------------------------------------------------
# 1. PLAYTIME vs. SENTIMENT
# Do people who played longer rate the game differently?
# -----------------------------------------------------------------------------

game.rev %>%
  mutate(
    # convert playtime from minutes to hours, cap extreme outliers
    hours = pmin(author.playtime_at_review / 60, 2000),
    # create log-spaced buckets so short sessions aren't swamped
    bucket = cut(hours,
                 breaks = c(0, 1, 5, 20, 100, 500, Inf),
                 labels = c("<1h", "1-5h", "5-20h", "20-100h", "100-500h", ">500h"),
                 right  = FALSE)
  ) %>%
  filter(!is.na(bucket)) %>%
  group_by(bucket) %>%
  summarise(pct_positive = mean(voted_up) * 100, n = n()) %>%
  ggplot(aes(bucket, pct_positive)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 3) +
  labs(title  = "Positive review rate by playtime at review",
       x      = "Hours played before review",
       y      = "% positive reviews") +
  theme_minimal()

## playtimes are grouped into bins to make them easier to compare visually
## ggplot2 is used to show the plot


# -----------------------------------------------------------------------------
# 2. REVIEW VOLUME OVER TIME
# Count reviews per week — spikes reveal game events/controversies
# -----------------------------------------------------------------------------

game.rev %>%
  mutate(week = floor_date(timestamp_created, "week")) %>%
  count(week) %>%
  ggplot(aes(week, n)) +
  geom_line(colour = "steelblue") +
  labs(title = "Review volume over time (weekly)",
       x     = "Week",
       y     = "Number of reviews") +
  theme_minimal()


# -----------------------------------------------------------------------------
# 3. FUNNY vs. HELPFUL VOTES — do negative reviews get more "funny" votes?
# -----------------------------------------------------------------------------

game.rev %>%
  filter(votes_up + votes_funny > 0) %>%          # keep only voted-on reviews
  mutate(sentiment = ifelse(voted_up, "Positive", "Negative")) %>%
  group_by(sentiment) %>%
  summarise(avg_helpful = mean(votes_up),
            avg_funny   = mean(votes_funny)) %>%
  tidyr::pivot_longer(-sentiment, names_to = "type", values_to = "avg_votes") %>%
  ggplot(aes(sentiment, avg_votes, fill = type)) +
  geom_col(position = "dodge") +
  labs(title = "Average helpful vs. funny votes by sentiment",
       x     = NULL, y = "Average votes", fill = NULL) +
  theme_minimal()


# -----------------------------------------------------------------------------
# 4. HARDWARE SEGMENTATION — do low-spec players rate more negatively?
# -----------------------------------------------------------------------------

game.rev %>%
  mutate(ram = as.numeric(hardware.system_ram)) %>%        # convert first
  filter(!is.na(ram), ram > 0) %>%
  mutate(ram_tier = cut(ram,
                        breaks = c(0, 4000, 8000, 16000, 32000, Inf), ##* see note below
                        labels = c("≤4 GB", "4-8 GB", "8-16 GB", "16-32 GB", ">32GB"),
                        right  = TRUE)) %>%
  group_by(ram_tier) %>%
  summarise(pct_positive = mean(voted_up) * 100, n = n()) %>%
  ggplot(aes(ram_tier, pct_positive)) +
  geom_col(fill = "coral") +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 3) +
  labs(title = "Positive review rate by system RAM",
       x     = "System RAM", y = "% positive reviews") +
  theme_minimal()

##* RAM is given in MB not GB thats why we use 4000 instead of 4 here.. 
##* THis conversion is not 100% correct because 1GB = 1024MB. But good 
##* The AI did not know this because I only gave it the column names "names(game.rev)"
##* The AI made some assumptions on what the data will look like
##* A good prompt should include the data types and structure (e.g. min, max, mean,...)
##* Or just upload your data (if possible) to the AI environment. 

# -----------------------------------------------------------------------------
# 5. REVIEWER EXPERIENCE — do prolific reviewers skew more negative?
# -----------------------------------------------------------------------------

game.rev %>%
  mutate(experience = cut(author.num_reviews,
                          breaks = c(0, 1, 5, 20, 50, Inf),
                          labels = c("1 review", "2-5", "6-20", "21-50", "50+"),
                          right  = TRUE)) %>%
  filter(!is.na(experience)) %>%
  group_by(experience) %>%
  summarise(pct_positive = mean(voted_up) * 100, n = n()) %>%
  ggplot(aes(experience, pct_positive)) +
  geom_col(fill = "mediumpurple") +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 3) +
  labs(title = "Positive review rate by reviewer experience",
       x     = "Total reviews written by author",
       y     = "% positive reviews") +
  theme_minimal()


# -----------------------------------------------------------------------------
# 6. TEXT LENGTH vs. HELPFULNESS
# Do longer reviews earn more helpful votes?
# -----------------------------------------------------------------------------

game.rev %>%
  mutate(review_len = nchar(review)) %>%
  filter(review_len > 0, votes_up + votes_funny > 2) %>%  # filter noise
  # bin into deciles for a clean chart
  mutate(len_decile = ntile(review_len, 10)) %>%
  group_by(len_decile) %>%
  summarise(avg_helpful  = mean(votes_up),
            avg_len_chars = mean(review_len)) %>%
  ggplot(aes(avg_len_chars, avg_helpful)) +
  geom_point(size = 3, colour = "steelblue") +
  labs(title = "Review length vs. average helpful votes (by length decile)",
       x     = "Average review length (characters)",
       y     = "Average helpful votes") +
  theme_minimal()


# -----------------------------------------------------------------------------
# 7. REFUND ANALYSIS — what share of refunded reviews are negative?
# -----------------------------------------------------------------------------

##* this analysis makes no sense because the game is free2play. So there are no refunds.
##* The AI does not know which game I am analyzing.
##* If you use AI, make sure to supply all information that are relevant for the analysis. 

game.rev %>%
  filter(!is.na(refunded)) %>%
  mutate(refunded  = ifelse(refunded,  "Refunded",     "Not refunded"),
         sentiment = ifelse(voted_up,  "Positive", "Negative")) %>%
  count(refunded, sentiment) %>%
  group_by(refunded) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(refunded, pct, fill = sentiment)) +
  geom_col() +
  scale_fill_manual(values = c(Negative = "tomato", Positive = "steelblue")) +
  labs(title = "Review sentiment by refund status",
       x     = NULL, y = "% of reviews", fill = NULL) +
  theme_minimal()