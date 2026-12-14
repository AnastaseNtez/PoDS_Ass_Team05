# load the packages 
library(httr) # HTTP request to API
library(lubridate) # working with dates is easier
library(jsonlite) # working JSON data

# binary data
top100.requests <- GET(url = "https://steamspy.com/api.php?request=top100forever")

# transform JSON
top100.raw <- content(top100.requests, as = "text", encoding = "UTF-8")

# transform to list of list from JSON
top100.list <- fromJSON(top100.raw)

# convert list of lists to df
top100.list <- lapply(top100.list, FUN = as.data.frame)

# bind the dfs together
top100.df <- do.call("rbind",top100.list)




# How to get the first gameid in our df

## visual inspection spreadsheet browser
## head command to inspect the first row
top100.df$appid[1]
top100.df[1,1]

library(dplyr)
top100.df %>%
  select(appid) %>%
  slice_head(n=1)




# Task 3

library(httr)
library(jsonlite)

gameid <- c(730)

# 1. Store the base URL
details.url <- "http://store.steampowered.com/api/appdetails/?"

# 2. Query list
query.list <- list(appids = gameid)

# 3. GET request
details.request <- GET(url = details.url, query = query.list)

# 4. Convert to character string
details.raw <- content(details.request, as = "text", encoding = "UTF-8")

# 5. Parse JSON to list
details.list <- fromJSON(details.raw)

# 6. Extract game details
details <- details.list[[1]]$data

# 7. Answer the questions
details$release_date$date        # When was the game released?
details$genres$description       # To which genre does the game belong?
details$required_age             # What age is required?
details$short_description        # Short description?


# Task 4
library(httr)
library(jsonlite)
library(lubridate)

# 1. Build input_json
input_json <- toJSON(list(
  appid        = gameid,
  filter       = 1L,
  languages    = list("english"),
  cursor       = "*",
  num_per_page = 100L
), auto_unbox = TRUE)

# 2. GET request
rev.request <- GET(
  url   = "https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/",
  query = list(input_json = input_json)
)

# 3. Convert to character string
reviews.raw <- content(rev.request, as = "text", encoding = "UTF-8")

# 4. Parse JSON to list
reviews.list <- fromJSON(reviews.raw)

# 5. Extract reviews
reviews <- reviews.list$response$reviews

# 6. Inspect
names(reviews)
summary(reviews)

# 7. Unnest author column
reviews <- do.call("data.frame", reviews)
names(reviews)

# 8. Fix data types
reviews$recommendationid         <- as.character(reviews$recommendationid)
reviews$weighted_vote_score      <- as.numeric(reviews$weighted_vote_score)
reviews$voted_up                 <- as.logical(reviews$voted_up)
reviews$votes_up                 <- as.integer(reviews$votes_up)
reviews$votes_funny              <- as.integer(reviews$votes_funny)
reviews$timestamp_created        <- as_datetime(reviews$timestamp_created)
reviews$timestamp_updated        <- as_datetime(reviews$timestamp_updated)
reviews$author.playtime_forever          <- as.integer(reviews$author.playtime_forever)
reviews$author.playtime_last_two_weeks   <- as.integer(reviews$author.playtime_last_two_weeks)
reviews$author.playtime_at_review        <- as.integer(reviews$author.playtime_at_review)
reviews$author.num_reviews               <- as.integer(reviews$author.num_reviews)
reviews$author.last_played               <- as_datetime(reviews$author.last_played)