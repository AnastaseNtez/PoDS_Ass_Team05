# =============================================================================
# Script: 261220_Sentiment_RoBERTa_API.R
# Purpose: Task 5.4-5.5 — Sentiment classification via AIDAHO RoBERTa API
# Team: 005 | Game: Terraria (gameid = 105600)
# Input:  01_data/sentiment_nrc.RData        (object: reviews_sent)
# Output: 01_data/sentiment_roberta.RData    (object: reviews_sent, updated)
# =============================================================================

# Load packages
library(httr2)     # modern HTTP client (req_body_json, req_perform, resp_body_json)
library(jsonlite)  # JSON parsing
library(dplyr)

# -----------------------------------------------------------------------------
# 0. Load previous results
# -----------------------------------------------------------------------------
load("01_data/sentiment_nrc.RData")
message("Loaded reviews_sent with ", nrow(reviews_sent), " reviews.")

# -----------------------------------------------------------------------------
# 1. API endpoint and batch size
# -----------------------------------------------------------------------------
url <- "https://aidaho-edu.uni-hohenheim.de/sentiment/predict"

# Choose batch size: 50 is a good compromise (fast but not too large per request).
# The API example says batch is preferred. 50-100 typically works fine.
batch_size <- 50

# Build index batches over all reviews
n_total   <- nrow(reviews_sent)
n_batches <- ceiling(n_total / batch_size)
message("Total reviews: ", n_total, " | batches: ", n_batches,
        " (size ", batch_size, ")")

# Pre-allocate result vectors
roberta_label <- vector("character", n_total)
roberta_score <- vector("numeric", n_total)

# -----------------------------------------------------------------------------
# 2. Loop over batches and send POST requests
# -----------------------------------------------------------------------------
# Why Sys.sleep: be polite to the AIDAHO server; 0.5s is small but avoids rapid
# bursts. If you see HTTP 429 errors, increase to 1s or 2s.
for (b in seq_len(n_batches)) {
  i_start <- (b - 1) * batch_size + 1
  i_end   <- min(b * batch_size, n_total)
  idx     <- i_start:i_end
  texts   <- reviews_sent$review[idx]
  
  # Build and perform request
  req <- request(url) |>
    req_body_json(list(text = texts)) |>
    req_perform()
  
  # Parse response JSON: list of {label, score} in same order as input texts
  resp <- resp_body_json(req)
  
  # Extract label and score for each item in batch
  batch_labels <- vapply(resp, function(x) as.character(x$label), character(1))
  batch_scores <- vapply(resp, function(x) as.numeric(x$score),  numeric(1))
  
  # Store results at correct positions
  roberta_label[idx] <- batch_labels
  roberta_score[idx] <- batch_scores
  
  message("Batch ", b, "/", n_batches,
          " done (rows ", i_start, "-", i_end, ")")
  
  # Small pause to avoid overloading the server
  Sys.sleep(0.5)
}

# -----------------------------------------------------------------------------
# 3. Attach results to reviews_sent
# -----------------------------------------------------------------------------
# Sanity check lengths before attaching
stopifnot(length(roberta_label) == nrow(reviews_sent))
stopifnot(length(roberta_score) == nrow(reviews_sent))

reviews_sent$roberta_label <- roberta_label
reviews_sent$roberta_score <- roberta_score

# Save updated object
save(reviews_sent, file = "01_data/sentiment_roberta.RData")
message("Saved sentiment_roberta.RData.")

# -----------------------------------------------------------------------------
# 4. Quick summary for the report
# -----------------------------------------------------------------------------
cat("\n===== RoBERTa SUMMARY =====\n")
cat("Label distribution:\n")
print(table(reviews_sent$roberta_label))

cat("\nScore summary (confidence, 0-1):\n")
print(summary(reviews_sent$roberta_score))

# Agreement with voted_up:
# 1) strict binary: positive vs voted_up TRUE
agree_roberta_votedup_binary <- mean(
  (reviews_sent$roberta_label == "positive") == reviews_sent$voted_up,
  na.rm = TRUE
)
# 2) exclude neutral predictions
non_neutral <- reviews_sent$roberta_label %in% c("positive", "negative")
agree_roberta_votedup_non_neutral <- mean(
  (reviews_sent$roberta_label[non_neutral] == "positive") ==
    reviews_sent$voted_up[non_neutral],
  na.rm = TRUE
)

cat("\nAgreement RoBERTa label vs voted_up (treating neutral as not positive): ",
    round(agree_roberta_votedup_binary, 3), "\n")
cat("Agreement RoBERTa vs voted_up (excluding neutral): ",
    round(agree_roberta_votedup_non_neutral, 3), "\n")

# Agreement with manual Bing (same two conventions)
non_neutral_manual <- reviews_sent$sent_manual > 0
agree_roberta_manual <- mean(
  (reviews_sent$roberta_label == "positive") == non_neutral_manual,
  na.rm = TRUE
)
cat("Agreement RoBERTa vs manual Bing (treating neutral as negative): ",
    round(agree_roberta_manual, 3), "\n")

# Cross-table
cat("\nCross-table: RoBERTa label vs voted_up\n")
print(table(roberta = reviews_sent$roberta_label,
            voted_up = reviews_sent$voted_up))

# Check average confidence by label
cat("\nMean RoBERTa confidence by label:\n")
print(tapply(reviews_sent$roberta_score, reviews_sent$roberta_label, mean))