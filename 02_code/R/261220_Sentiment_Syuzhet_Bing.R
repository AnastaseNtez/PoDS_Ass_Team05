# =============================================================================
# Script: 261220_Sentiment_Syuzhet_Bing.R
# Purpose: Task 5.2 — Run syuzhet's Bing method on the same reviews,
#          compare with manual Bing (Task 5.1), and open the syuzhet black box.
# Team: 005 | Game: Terraria (gameid = 105600)
# Input:  01_data/sentiment_manual_bing.RData (object: reviews_sent)
# Output: 01_data/sentiment_syuzhet_bing.RData (object: reviews_sent, updated)
# =============================================================================

# Load packages
library(syuzhet)   # get_sentiment() with Bing dictionary
library(dplyr)     # convenience for summaries

# -----------------------------------------------------------------------------
# 0. Load previous results (reviews_sent already contains sent_manual)
# -----------------------------------------------------------------------------
load("01_data/sentiment_manual_bing.RData")
message("Loaded reviews_sent with ", nrow(reviews_sent), " reviews.")

# -----------------------------------------------------------------------------
# 1. Run syuzhet Bing on every review
# -----------------------------------------------------------------------------
# method = "bing" uses the Bing positive/negative word list internally.
# Output is an integer sum of +1 (positive words) and -1 (negative words).
message("Running syuzhet::get_sentiment(method = 'bing') on all reviews...")
reviews_sent$sent_syuzhet_bing <- get_sentiment(
  reviews_sent$review,
  method = "bing"
)
message("Done. sent_syuzhet_bing computed.")

# Quick summary of syuzhet's raw scores
cat("\nSummary of sent_syuzhet_bing (raw sum, integers):\n")
print(summary(reviews_sent$sent_syuzhet_bing))

# -----------------------------------------------------------------------------
# 2. Normalize syuzhet's raw sum to the same scale as the manual score
# -----------------------------------------------------------------------------
# Manual score: (N_pos - N_neg) / (N_pos + N_neg), range [-1, 1]
# syuzhet raw: N_pos - N_neg, integer.
#
# To compare on sign only, we can simply use sign(syuzhet):
#   > 0 => positive, < 0 => negative, == 0 => neutral
# For a normalized comparison we'd need N_pos + N_neg, which syuzhet does not
# expose directly. So for comparison we use:
#   - sign agreement (syuzhet > 0 vs manual > 0)
#   - correlation between manual score and syuzhet raw sum
reviews_sent$syuzhet_sign <- sign(reviews_sent$sent_syuzhet_bing)

# Correlation between manual and syuzhet raw scores
cor_manual_syuzhet <- cor(reviews_sent$sent_manual,
                          reviews_sent$sent_syuzhet_bing,
                          use = "complete.obs")
cat("\nCorrelation manual vs syuzhet raw: ", round(cor_manual_syuzhet, 3), "\n")

# -----------------------------------------------------------------------------
# 3. Agreement analysis
# -----------------------------------------------------------------------------
# Sign agreement between manual (>0) and syuzhet (>0)
agree_vec <- (reviews_sent$sent_manual > 0) == (reviews_sent$sent_syuzhet_bing > 0)
syuzhet_agreement <- mean(agree_vec, na.rm = TRUE)
cat("\nSign agreement manual (>0) vs syuzhet (>0): ",
    round(syuzhet_agreement, 3), "\n")

# Cross-tabulation of signs
cat("\nCross-table: manual sign vs syuzhet sign\n")
print(table(manual = sign(reviews_sent$sent_manual),
            syuzhet = sign(reviews_sent$sent_syuzhet_bing)))

# -----------------------------------------------------------------------------
# 4. Disagreement focus: reviews containing "not"
# -----------------------------------------------------------------------------
# The key expected difference is that manual flips polarity after "not",
# while syuzhet does not. So we filter to reviews with "not" and look at
# where signs disagree.
not_idx <- grepl("\\bnot\\b", reviews_sent$review)
not_disagreement <- reviews_sent[not_idx & agree_vec == FALSE, ]

cat("\nReviews containing 'not': ", sum(not_idx), "\n")
cat("Among 'not' reviews, sign disagreements: ", nrow(not_disagreement), "\n")

# Show a few concrete examples for the report
cat("\nExample 'not' reviews with disagreement:\n")
print(head(not_disagreement[, c("review", "sent_manual", "sent_syuzhet_bing")], 5))

# -----------------------------------------------------------------------------
# 5. Open the black box: inspect syuzhet source
# -----------------------------------------------------------------------------
# Print the body of get_sentiment so you can quote in the report that it
# sums dictionary values and does NOT handle negation or normalization.
cat("\n===== syuzhet::get_sentiment (source) =====\n")
print(get_sentiment)

# Also show the internal helper used for bing (if present)
if (exists("get_bing_sentiment", envir = asNamespace("syuzhet"))) {
  cat("\n===== syuzhet:::get_bing_sentiment (source) =====\n")
  print(get("get_bing_sentiment", envir = asNamespace("syuzhet")))
}

# -----------------------------------------------------------------------------
# 6. Save updated object
# -----------------------------------------------------------------------------
save(reviews_sent, file = "01_data/sentiment_syuzhet_bing.RData")
message("\nSaved sentiment_syuzhet_bing.RData with updated reviews_sent.")

cat("\nDone. Key numbers for the report:\n")
cat("  - Correlation(manual, syuzhet raw):", round(cor_manual_syuzhet, 3), "\n")
cat("  - Sign agreement rate: ", round(syuzhet_agreement, 3), "\n")
cat("  - 'not' reviews total: ", sum(not_idx), "\n")
cat("  - 'not' sign disagreements:", nrow(not_disagreement), "\n")

