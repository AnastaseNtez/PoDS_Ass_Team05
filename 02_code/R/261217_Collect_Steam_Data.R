# =============================================================================
# Script: 261217_Collect_Steam_Data.R
# Purpose: Collect Steam top 100 games, Terraria game details, game summary,
#          and recent user reviews via Steam Web API & SteamSpy API.
# Team: 005 | Game: Terraria (gameid = 105600)
# =============================================================================

# Load required packages
library(httr)
library(jsonlite)
library(lubridate)

# Define paths relative to project root
raw_dir <- "01_data/raw"

# Define Steam Application ID for Terraria
gameid <- 105600

# Helper functions to safely extract nested values without causing length mismatch
safe_scalar <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA)
  x[[1]]
}

safe_val <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA)
  paste(unlist(x), collapse = "; ")
}

# =============================================================================
# 1. Collect Top 100 Games of All Time (SteamSpy API)
# =============================================================================
message("Collecting top 100 games...")

top100.request <- GET(url = "https://steamspy.com/api.php?request=top100forever")
top100.raw     <- httr::content(top100.request, as = "text", encoding = "UTF-8")
top100.list    <- fromJSON(top100.raw)

# Convert list of lists to list of data frames, then bind into one dataframe
top100.list1 <- lapply(top100.list, FUN = as.data.frame)
top100       <- do.call("rbind", top100.list1)

# Fix data types (price/initialprice are in cents -> convert to dollars; discount in %)
top100$price        <- as.numeric(top100$price) * 0.01
top100$initialprice <- as.numeric(top100$initialprice) * 0.01
top100$discount     <- as.numeric(top100$discount)

# Reset row names to 1..100
rownames(top100) <- NULL

# Save top100
save(top100, file = file.path(raw_dir, "top100.RData"))
message("Saved top100.RData")

# =============================================================================
# 2. Collect Game Details (Steam appdetails API) -> gamedetails.RData
#    and Game Summary dataframe -> gamesummary.RData
# =============================================================================
message("Collecting game details for gameid ", gameid, "...")

details.url     <- "http://store.steampowered.com/api/appdetails/?"
query.list      <- list(appids = gameid)
details.request <- GET(url = details.url, query = query.list)
details.raw     <- httr::content(details.request, as = "text", encoding = "UTF-8")
details.list    <- fromJSON(details.raw)

# Extract the details list for our game
details <- details.list[[1]]$data

# Save as gamedetails.RData (list)
save(details, file = file.path(raw_dir, "gamedetails.RData"))
message("Saved gamedetails.RData")

# Build flat dataframe gamesummary safely
gamesummary <- data.frame(
  appid              = safe_scalar(details$steam_appid),
  name               = safe_scalar(details$name),
  type               = safe_scalar(details$type),
  is_free            = safe_scalar(details$is_free),
  short_description  = safe_scalar(details$short_description),
  developers         = safe_val(details$developers),
  publishers         = safe_val(details$publishers),
  release_date       = safe_val(details$release_date$date),
  coming_soon        = safe_scalar(details$release_date$coming_soon),
  required_age       = safe_scalar(details$required_age),
  genres             = safe_val(details$genres$description),
  categories         = safe_val(details$categories$description),
  positive           = safe_scalar(details$recommendations$total_positive),
  negative           = safe_scalar(details$recommendations$total_negative),
  metacritic_score   = safe_scalar(details$metacritic$score),
  price_final        = if (is.null(details$price_overview$final)) NA else details$price_overview$final / 100,
  price_currency     = safe_scalar(details$price_overview$currency),
  owners             = NA,
  stringsAsFactors   = FALSE
)

save(gamesummary, file = file.path(raw_dir, "gamesummary.RData"))
message("Saved gamesummary.RData")

# =============================================================================
# 3. Collect Recent User Reviews (n = 100 requests) -> gamereviews.RData
# =============================================================================
message("Collecting recent user reviews (n = 100 requests)...")

n <- 100
rev.list <- vector("list", n)
cursor   <- "*"

for (i in 1:n) {
  input_json <- toJSON(list(
    appid        = gameid,
    filter       = 1L,
    languages    = list("english"),
    cursor       = cursor,
    num_per_page = 100L
  ), auto_unbox = TRUE)
  
  rev.request <- GET(
    url   = "https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/",
    query = list(input_json = input_json)
  )
  
  if (http_error(rev.request)) {
    message("HTTP error: ", status_code(rev.request), " on iteration ", i, ". Stopping.")
    break
  }
  
  reviews.raw  <- httr::content(rev.request, as = "text", encoding = "UTF-8")
  reviews.list <- fromJSON(reviews.raw)
  reviews      <- reviews.list$response$reviews
  
  if (is.null(reviews) || length(reviews) == 0) {
    message("No further reviews returned on iteration ", i, ". Stopping.")
    break
  }
  
  reviews <- do.call("data.frame", reviews)
  
  if (!("recommendationid" %in% names(reviews))) {
    message("No further recent reviews available on iteration ", i, ". Stopping.")
    break
  }
  
  # Fix data types
  reviews$recommendationid    <- as.character(reviews$recommendationid)
  reviews$weighted_vote_score <- as.numeric(reviews$weighted_vote_score)
  reviews$voted_up            <- as.logical(reviews$voted_up)
  reviews$votes_up            <- as.integer(reviews$votes_up)
  reviews$votes_funny         <- as.integer(reviews$votes_funny)
  
  reviews$timestamp_created   <- as_datetime(reviews$timestamp_created)
  reviews$timestamp_updated   <- as_datetime(reviews$timestamp_updated)
  reviews$author.last_played  <- as_datetime(reviews$author.last_played)
  
  reviews$author.playtime_forever        <- as.integer(reviews$author.playtime_forever)
  reviews$author.playtime_last_two_weeks <- as.integer(reviews$author.playtime_last_two_weeks)
  reviews$author.playtime_at_review      <- as.integer(reviews$author.playtime_at_review)
  reviews$author.num_reviews             <- as.integer(reviews$author.num_reviews)
  
  # Align columns across batches to avoid rbind failures
  if (i == 1) {
    first_cols <- names(reviews)
  } else {
    shared_cols <- intersect(first_cols, names(reviews))
    # Trim previously stored batches to shared_cols
    for (j in seq_len(i - 1)) {
      if (!is.null(rev.list[[j]])) {
        rev.list[[j]] <- rev.list[[j]][, shared_cols, drop = FALSE]
      }
    }
    first_cols <- shared_cols
    reviews    <- reviews[, shared_cols, drop = FALSE]
  }
  
  rev.list[[i]] <- reviews
  cursor        <- reviews.list$response$cursor
  
  message("Iteration ", i, " of ", n, " completed. Cursor: ", cursor)
  Sys.sleep(1)
}

gamereviews <- do.call(rbind, rev.list)
gamereviews <- gamereviews[!duplicated(gamereviews$recommendationid), ]
rownames(gamereviews) <- NULL

save(gamereviews, file = file.path(raw_dir, "gamereviews.RData"))
message("Saved gamereviews.RData with ", nrow(gamereviews), " reviews.")