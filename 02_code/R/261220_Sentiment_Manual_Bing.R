# =============================================================================
# Script: 261220_Sentiment_Manual_Bing.R
# Purpose: Task 5.1 — Manual sentiment analysis using Bing positive/negative
#          word lists, with "not" negation flipping and normalized score.
# Team: 005 | Game: Terraria (gameid = 105600)
# Input:  01_data/reviews_final.RData
#         01_data/raw/positive-words.txt
#         01_data/raw/negative-words.txt
# Output: 01_data/sentiment_manual_bing.RData (object: reviews_sent)
# =============================================================================

# Load packages
library(stringr)   # str_split, str_squish
library(tm)        # stopwords("english")

# -----------------------------------------------------------------------------
# 0. Load cleaned reviews
# -----------------------------------------------------------------------------
load("01_data/reviews_final.RData")
message("Loaded reviews_final with ", nrow(reviews_final), " reviews.")

# -----------------------------------------------------------------------------
# 1. Load Bing word lists (with encoding cleanup from Step 6)
# -----------------------------------------------------------------------------
# Files contain comment lines starting with ";" and a problematic byte on line 3043
# (na<ef>ve). iconv(..., sub = "") removes invalid bytes, then we drop comments
# and empty lines.
pos_raw <- readLines("01_data/raw/positive-words.txt")
neg_raw <- readLines("01_data/raw/negative-words.txt")

pos_raw <- iconv(pos_raw, from = "", to = "UTF-8", sub = "")
neg_raw <- iconv(neg_raw, from = "", to = "UTF-8", sub = "")

pos_words <- pos_raw[!grepl("^;", pos_raw) & nzchar(trimws(pos_raw))]
neg_words <- neg_raw[!grepl("^;", neg_raw) & nzchar(trimws(neg_raw))]

# Lowercase to match lowercased reviews
pos_words <- tolower(pos_words)
neg_words <- tolower(neg_words)

message("Bing positive words: ", length(pos_words))
message("Bing negative words: ", length(neg_words))

# -----------------------------------------------------------------------------
# 2. Stopwords (remove all EXCEPT "not")
# -----------------------------------------------------------------------------
# Assignment says: delete all stopwords except "not".
# tm::stopwords("english") gives a large list; we remove "not" from it.
# Note: Task 3 already lowercased reviews, so matching is lower-case.
stop_eng <- stopwords("english")
stop_eng <- stop_eng[stop_eng != "not"]

# -----------------------------------------------------------------------------
# 3. Define the manual Bing sentiment function
# -----------------------------------------------------------------------------
# Input: a single review string
# Output: numeric sentiment score in [-1, 1], rounded to 2 decimals
#
# Algorithm per review:
#   1) Split review into tokens by whitespace
#   2) Remove stopwords except "not"
#   3) Iterate over tokens; if token is in pos_words, polarity = +1;
#      if in neg_words, polarity = -1; else skip
#   4) Negation check: if the token immediately before the opinion word is "not",
#      flip polarity (multiply by -1)
#   5) Count resulting N_pos and N_neg
#   6) If N_pos + N_neg == 0, return 0
#   7) Else return (N_pos - N_neg)/(N_pos + N_neg), rounded to 2 decimals
bing_sentiment <- function(review_text) {
  # Split into words
  tokens <- unlist(str_split(review_text, "\\s+"))
  tokens <- tokens[nzchar(tokens)]                 # remove empty tokens
  tokens <- tokens[!(tokens %in% stop_eng)]        # drop stopwords but not "not"
  
  n_pos <- 0
  n_neg <- 0
  
  for (i in seq_along(tokens)) {
    w <- tokens[i]
    
    # Determine base polarity: +1, -1, or 0 (not an opinion word)
    pol <- 0
    if (w %in% pos_words) pol <- 1
    if (w %in% neg_words) pol <- -1
    
    if (pol == 0) next    # not an opinion word -> skip
    
    # Check preceding token for "not" -> flip polarity
    if (i > 1 && tokens[i - 1] == "not") {
      pol <- -pol
    }
    
    # Count corrected polarity
    if (pol == 1)  n_pos <- n_pos + 1
    if (pol == -1) n_neg <- n_neg + 1
  }
  
  total <- n_pos + n_neg
  if (total == 0) {
    return(0)                                  # no opinion words -> neutral
  }
  
  score <- (n_pos - n_neg) / total
  return(round(score, 2))
}

# -----------------------------------------------------------------------------
# 4. Apply the function to every review
# -----------------------------------------------------------------------------
# sapply returns a numeric vector with one score per review.
# This may take a few seconds for 9,213 reviews; message before/after helps.
message("Scoring ", nrow(reviews_final), " reviews...")
reviews_sent <- reviews_final
reviews_sent$sent_manual <- sapply(reviews_sent$review, bing_sentiment)
message("Done. sent_manual computed.")

# -----------------------------------------------------------------------------
# 5. Quick sanity checks and distribution
# -----------------------------------------------------------------------------
cat("\nSummary of sent_manual:\n")
print(summary(reviews_sent$sent_manual))

cat("\nDistribution (rounded to 2 decimals):\n")
print(table(reviews_sent$sent_manual))

# Check how many reviews got score 0 (no opinion words or balanced)
cat("\nReviews with sent_manual == 0:", sum(reviews_sent$sent_manual == 0), "\n")

# Check consistency with voted_up
cat("\nContingency table: sent_manual > 0 vs voted_up\n")
print(table(sent = reviews_sent$sent_manual > 0,
            voted_up = reviews_sent$voted_up))

# -----------------------------------------------------------------------------
# 6. Save result object
# -----------------------------------------------------------------------------
save(reviews_sent, file = "01_data/sentiment_manual_bing.RData")
message("Saved sentiment_manual_bing.RData with object reviews_sent.")