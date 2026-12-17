# =============================================================================
# Script: 261220_Sentiment_NRC.R
# Purpose: Task 5.3 — NRC sentiment and emotion analysis for Terraria reviews
# Team: 005 | Game: Terraria (gameid = 105600)
# Input:  01_data/sentiment_syuzhet_bing.RData (object: reviews_sent)
# Output: 01_data/sentiment_nrc.RData          (object: reviews_sent, updated)
#         01_data/sentiment_nrc_summary.RData  (emotion summaries)
# =============================================================================

# Load packages
library(syuzhet)   # get_nrc_sentiment()
library(dplyr)

# -----------------------------------------------------------------------------
# 0. Load previous results (has sent_manual + sent_syuzhet_bing)
# -----------------------------------------------------------------------------
load("01_data/sentiment_syuzhet_bing.RData")
message("Loaded reviews_sent with ", nrow(reviews_sent), " reviews.")

# -----------------------------------------------------------------------------
# 1. Run NRC sentiment scoring
# -----------------------------------------------------------------------------
# get_nrc_sentiment returns 10 columns in THIS order:
#   anger, anticipation, disgust, fear, joy, sadness, surprise, trust,
#   negative, positive
# WATCH OUT: "negative" comes BEFORE "positive"!
# Never rename by position — use the actual column names via dplyr::rename.
message("Running get_nrc_sentiment() on all reviews...")
nrc_raw <- get_nrc_sentiment(reviews_sent$review)
message("Done. NRC matrix dimension: ", nrow(nrc_raw), " x ", ncol(nrc_raw))
cat("Columns returned by get_nrc_sentiment():\n")
print(names(nrc_raw))

# Rename using dplyr::rename_all so every column name gets a clear "nrc_" prefix
# and we never rely on column order.
nrc_raw <- nrc_raw %>%
  rename_with(~ paste0("nrc_", .x))

cat("\nRenamed columns:\n")
print(names(nrc_raw))

# -----------------------------------------------------------------------------
# 2. Compute NRC sentiment score on the same [-1, 1] scale as manual Bing
# -----------------------------------------------------------------------------
# After renaming, columns are nrc_negative and nrc_positive (correct mapping).
nrc_total <- nrc_raw$nrc_positive + nrc_raw$nrc_negative
nrc_raw$sent_nrc <- ifelse(
  nrc_total == 0,
  0,
  round((nrc_raw$nrc_positive - nrc_raw$nrc_negative) / nrc_total, 2)
)

# -----------------------------------------------------------------------------
# 3. Attach NRC results back to reviews_sent
# -----------------------------------------------------------------------------
reviews_sent <- bind_cols(reviews_sent, nrc_raw)

# Save for later scripts
save(reviews_sent, file = "01_data/sentiment_nrc.RData")
message("Saved sentiment_nrc.RData.")

# -----------------------------------------------------------------------------
# 4. Summaries for the report
# -----------------------------------------------------------------------------
cat("\n===== NRC SENTIMENT SUMMARY =====\n")
cat("sent_nrc summary:\n")
print(summary(reviews_sent$sent_nrc))

cat("\nReviews with sent_nrc == 0:", sum(reviews_sent$sent_nrc == 0), "\n")

# -----------------------------------------------------------------------------
# 5. Emotion totals across all reviews
# -----------------------------------------------------------------------------
emotion_cols <- c(
  "nrc_anger", "nrc_anticipation", "nrc_disgust", "nrc_fear",
  "nrc_joy", "nrc_sadness", "nrc_surprise", "nrc_trust"
)

emotion_totals <- colSums(reviews_sent[, emotion_cols])
emotion_totals <- sort(emotion_totals, decreasing = TRUE)

cat("\n===== TOTAL EMOTION WORD COUNTS (all reviews) =====\n")
print(emotion_totals)

# -----------------------------------------------------------------------------
# 6. Emotion split by voted_up (recommended vs not recommended)
# -----------------------------------------------------------------------------
# Use an anonymous function inside across() to avoid the dplyr 1.1.0 warning.
emotion_by_voted_up <- reviews_sent %>%
  group_by(voted_up) %>%
  summarise(across(all_of(emotion_cols), \(x) sum(x, na.rm = TRUE)))

cat("\n===== EMOTION COUNTS BY voted_up =====\n")
print(as.data.frame(emotion_by_voted_up))

# -----------------------------------------------------------------------------
# 7. Agreement of NRC sentiment with manual Bing
# -----------------------------------------------------------------------------
agree_nrc_manual <- mean(
  (reviews_sent$sent_nrc > 0) == (reviews_sent$sent_manual > 0),
  na.rm = TRUE
)
cat("\nSign agreement NRC vs manual Bing: ", round(agree_nrc_manual, 3), "\n")

cor_nrc_manual <- cor(reviews_sent$sent_nrc,
                      reviews_sent$sent_manual,
                      use = "complete.obs")
cat("Correlation NRC vs manual Bing: ", round(cor_nrc_manual, 3), "\n")

# -----------------------------------------------------------------------------
# 8. Save summary objects
# -----------------------------------------------------------------------------
save(emotion_totals, emotion_by_voted_up,
     agree_nrc_manual, cor_nrc_manual,
     file = "01_data/sentiment_nrc_summary.RData")
message("Saved sentiment_nrc_summary.RData.")