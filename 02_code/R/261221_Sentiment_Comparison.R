# =============================================================================
# Script: 261221_Sentiment_Comparison.R
# Purpose: Task 5.6-5.12 — Compare all four sentiment methods, answer
#          guideline questions 6-12, and create report-ready plots and tables.
# Team:    005 | Game: Terraria (gameid = 105600)
# Input:   01_data/sentiment_roberta.RData (contains all four methods combined)
# Output:  03_report/tables/*.csv
#          03_report/graphs/*.png
#          01_data/sentiment_all_final.RData
# =============================================================================

# -----------------------------------------------------------------------------
# 0. Load packages
# -----------------------------------------------------------------------------
# dplyr    : convenient data manipulation (filter, group_by, summarise, mutate)
# tidyr    : reshaping data (not strictly used but harmless)
# ggplot2  : plotting library used for all figures
library(dplyr)
library(tidyr)
library(ggplot2)

# Ensure output directories exist (create if missing)
dir.create("03_report/graphs", showWarnings = FALSE, recursive = TRUE)
dir.create("03_report/tables", showWarnings = FALSE, recursive = TRUE)

# Load combined sentiment dataset from Task 5.1-5.5
# Object reviews_sent has 9,213 rows and contains:
#   sent_manual, sent_syuzhet_bing, sent_nrc, roberta_label, roberta_score,
#   nrc_* emotion columns, voted_up, votes_up, votes_funny, playtime, timestamp
load("01_data/sentiment_roberta.RData")
message("Loaded reviews_sent with ", nrow(reviews_sent), " reviews.")

# -----------------------------------------------------------------------------
# 1. Define shared report theme and colour palette
# -----------------------------------------------------------------------------
# Why: The Assignment Guidelines require consistent layout and readable fonts
# when printed on A4. Using one theme function for all plots guarantees that.
# All text sizes are at least 11 pt, and legends sit at the bottom so they
# never overlap data (a common mistake shown in the Guidelines).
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

# Consistent colour palette used in every plot
col_positive <- "steelblue"   # positive reviews / TRUE
col_negative <- "tomato"      # negative reviews / FALSE
col_neutral  <- "grey60"      # neutral class (RoBERTa)

# -----------------------------------------------------------------------------
# 2. Standardize positive indicators and intensity for all methods
# -----------------------------------------------------------------------------
# Why: Different methods return different data types:
#   Manual Bing       -> normalized score in [-1, 1]
#   syuzhet Bing      -> raw integer sum
#   NRC               -> normalized score in [-1, 1]
#   RoBERTa           -> label ("positive"/"neutral"/"negative") + confidence score
# For comparisons with voted_up (TRUE/FALSE), we create a logical pos_* column
# for each method: TRUE means the method considers the review positive.
# Intensity is |sent_manual|, used to split reviews into Extreme vs Moderate
# for questions 8 and 9 (helpfulness and funniness).
reviews_sent <- reviews_sent %>%
  mutate(
    pos_manual      = sent_manual > 0,
    pos_syuzhet     = sent_syuzhet_bing > 0,
    pos_nrc         = sent_nrc > 0,
    pos_roberta     = roberta_label == "positive",
    intensity       = abs(sent_manual),
    intensity_group = ifelse(intensity >= 0.5, "Extreme", "Moderate")
  )

# -----------------------------------------------------------------------------
# 3. Q6 — Summary table for all four methods
# -----------------------------------------------------------------------------
# Output: method_summary.csv and printed table.
# Columns:
#   mean_score, median_score    -> average sentiment of the method
#   agreement_voted_up          -> share of reviews where method-positive
#                                  matches voted_up
method_summary <- data.frame(
  method = c("Manual Bing", "syuzhet Bing", "NRC", "RoBERTa (excl. neutral)"),
  mean_score = c(
    mean(reviews_sent$sent_manual, na.rm = TRUE),
    mean(reviews_sent$sent_syuzhet_bing, na.rm = TRUE),
    mean(reviews_sent$sent_nrc, na.rm = TRUE),
    mean(reviews_sent$roberta_score[reviews_sent$roberta_label != "neutral"],
         na.rm = TRUE)
  ),
  median_score = c(
    median(reviews_sent$sent_manual, na.rm = TRUE),
    median(reviews_sent$sent_syuzhet_bing, na.rm = TRUE),
    median(reviews_sent$sent_nrc, na.rm = TRUE),
    median(reviews_sent$roberta_score[reviews_sent$roberta_label != "neutral"],
           na.rm = TRUE)
  ),
  agreement_voted_up = c(
    mean(reviews_sent$pos_manual == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_syuzhet == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_nrc == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_roberta[reviews_sent$roberta_label != "neutral"] ==
           reviews_sent$voted_up[reviews_sent$roberta_label != "neutral"],
         na.rm = TRUE)
  )
)

cat("\n===== Q6: METHOD SUMMARY =====\n")
print(method_summary)
write.csv(method_summary, "03_report/tables/q6_method_summary.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Q7 — Agreement with voted_up
# -----------------------------------------------------------------------------
# Output: q7_agreement.csv and printed table.
# Question 7: "Is the sentiment score and the allocation of being a positive or
# negative recommendation as described by voted_up in line?"
# We report agreement for all methods, and for RoBERTa separately:
#   - binary (treating neutral as not positive)
#   - excluding neutral predictions (compare only committed labels)
q7_table <- data.frame(
  method = c(
    "Manual Bing",
    "syuzhet Bing",
    "NRC",
    "RoBERTa (binary, neutral = not pos)",
    "RoBERTa (excluding neutral)"
  ),
  agreement = c(
    mean(reviews_sent$pos_manual == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_syuzhet == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_nrc == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_roberta == reviews_sent$voted_up, na.rm = TRUE),
    mean(reviews_sent$pos_roberta[reviews_sent$roberta_label != "neutral"] ==
           reviews_sent$voted_up[reviews_sent$roberta_label != "neutral"],
         na.rm = TRUE)
  )
)

cat("\n===== Q7: AGREEMENT WITH voted_up =====\n")
print(q7_table)
write.csv(q7_table, "03_report/tables/q7_agreement.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. Q8 & Q9 — Extreme vs moderate sentiment: helpfulness and funniness
# -----------------------------------------------------------------------------
# Question 8: Are extreme-sentiment reviews more helpful (votes_up)?
# Question 9: Are extreme-sentiment reviews funnier (votes_funny)?
# We compare group medians and means.
q8_9 <- reviews_sent %>%
  group_by(intensity_group) %>%
  summarise(
    n          = n(),
    median_up  = median(votes_up, na.rm = TRUE),
    mean_up    = mean(votes_up, na.rm = TRUE),
    median_fun = median(votes_funny, na.rm = TRUE),
    mean_fun   = mean(votes_funny, na.rm = TRUE)
  )

cat("\n===== Q8/Q9: EXTREME vs MODERATE =====\n")
print(as.data.frame(q8_9))
write.csv(q8_9, "03_report/tables/q8_9_helpfulness_funny.csv", row.names = FALSE)

# Q8 plot: votes_up by intensity group.
# We filter votes_up > 0 so log10(0) = -Inf does not drop rows or emit warnings.
p_q8 <- ggplot(reviews_sent %>% filter(votes_up > 0),
               aes(x = intensity_group, y = votes_up)) +
  geom_boxplot(fill = col_positive, outlier.size = 0.5) +
  scale_y_log10() +
  labs(
    title    = "Helpful votes by sentiment intensity",
    subtitle = "Only reviews with votes_up > 0 shown (log scale)",
    x        = "Sentiment intensity group",
    y        = "votes_up (log scale)"
  ) +
  theme_report()
ggsave("03_report/graphs/q8_helpful_by_intensity.png", p_q8,
       width = 6.5, height = 4, dpi = 300)

# Q9 plot: votes_funny by intensity group, same filter.
p_q9 <- ggplot(reviews_sent %>% filter(votes_funny > 0),
               aes(x = intensity_group, y = votes_funny)) +
  geom_boxplot(fill = col_positive, outlier.size = 0.5) +
  scale_y_log10() +
  labs(
    title    = "Funny votes by sentiment intensity",
    subtitle = "Only reviews with votes_funny > 0 shown (log scale)",
    x        = "Sentiment intensity group",
    y        = "votes_funny (log scale)"
  ) +
  theme_report()
ggsave("03_report/graphs/q9_funny_by_intensity.png", p_q9,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 6. Q10 — Sentiment over time
# -----------------------------------------------------------------------------
# We aggregate mean manual Bing sentiment by month across the sample period.
# Output: time trend table and a line plot.
time_trend <- reviews_sent %>%
  mutate(month = as.Date(format(timestamp_created, "%Y-%m-01"))) %>%
  group_by(month) %>%
  summarise(mean_sent = mean(sent_manual, na.rm = TRUE),
            n = n())

cat("\n===== Q10: SENTIMENT OVER TIME =====\n")
print(as.data.frame(time_trend))
write.csv(time_trend, "03_report/tables/q10_sentiment_over_time.csv",
          row.names = FALSE)

p_q10 <- ggplot(time_trend, aes(x = month, y = mean_sent)) +
  geom_line(color = col_positive, linewidth = 1) +
  geom_point(color = col_positive) +
  labs(
    title = "Average manual Bing sentiment over time",
    x     = "Month",
    y     = "Mean sentiment score"
  ) +
  theme_report()
ggsave("03_report/graphs/q10_sentiment_over_time.png", p_q10,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 7. Q11 — Sentiment by playtime at review
# -----------------------------------------------------------------------------
# Bin playtime (hours) into four buckets and compute mean sentiment per bucket.
# Output: q11 table and bar plot with sample size labels.
playtime_bins <- c(0, 10, 50, 200, Inf)
reviews_sent <- reviews_sent %>%
  mutate(playtime_bin = cut(author.playtime_at_review / 60,
                            breaks = playtime_bins,
                            labels = c("<10h", "10-50h", "50-200h", ">200h"),
                            right = FALSE))

q11 <- reviews_sent %>%
  group_by(playtime_bin) %>%
  summarise(mean_sent = mean(sent_manual, na.rm = TRUE),
            n = n())

cat("\n===== Q11: SENTIMENT BY PLAYTIME =====\n")
print(as.data.frame(q11))
write.csv(q11, "03_report/tables/q11_sentiment_by_playtime.csv", row.names = FALSE)

p_q11 <- ggplot(q11, aes(x = playtime_bin, y = mean_sent)) +
  geom_col(fill = col_positive) +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Mean sentiment by playtime at review",
    x     = "Playtime at review",
    y     = "Mean manual Bing sentiment"
  ) +
  theme_report()
ggsave("03_report/graphs/q11_sentiment_by_playtime.png", p_q11,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 8. Q12 (Bonus A) — Reviewer experience vs sentiment
# -----------------------------------------------------------------------------
# Context: author.num_reviews is the total number of reviews the user has written
# on Steam. Prolific reviewers may be harsher or more generous. We bin
# experience and compare mean sentiment per bin.
reviews_sent <- reviews_sent %>%
  mutate(
    review_experience = cut(
      author.num_reviews,
      breaks = c(0, 1, 5, 20, 50, Inf),
      labels = c("1", "2-5", "6-20", "21-50", "50+"),
      right  = TRUE
    )
  )

q12_experience <- reviews_sent %>%
  filter(!is.na(review_experience)) %>%
  group_by(review_experience) %>%
  summarise(
    n                = n(),
    mean_sent_manual = mean(sent_manual, na.rm = TRUE),
    mean_sent_nrc    = mean(sent_nrc, na.rm = TRUE),
    pct_voted_up     = mean(voted_up, na.rm = TRUE) * 100
  )

cat("\n===== Q12 BONUS A: REVIEWER EXPERIENCE vs SENTIMENT =====\n")
print(as.data.frame(q12_experience))
write.csv(q12_experience,
          "03_report/tables/q12_experience_vs_sentiment.csv",
          row.names = FALSE)

p_q12_exp <- ggplot(q12_experience,
                    aes(x = review_experience, y = mean_sent_manual)) +
  geom_col(fill = col_positive) +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Mean sentiment by reviewer experience",
    subtitle = "Author's total number of reviews written on Steam",
    x        = "Reviewer experience (total reviews written)",
    y        = "Mean manual Bing sentiment"
  ) +
  theme_report()
ggsave("03_report/graphs/q12_experience_vs_sentiment.png", p_q12_exp,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 9. Q12 (Bonus B) — Funny votes by recommendation polarity
# -----------------------------------------------------------------------------
# Context: On Steam, negative/angry reviews often attract humorous "funny" votes.
# We compare votes_funny between recommended (TRUE) and not-recommended (FALSE).
# Only reviews with votes_funny > 0 are shown to avoid log10(0) issues.
q12_funny <- reviews_sent %>%
  filter(votes_funny > 0) %>%
  group_by(voted_up) %>%
  summarise(
    n          = n(),
    median_fun = median(votes_funny, na.rm = TRUE),
    mean_fun   = mean(votes_funny, na.rm = TRUE)
  )

cat("\n===== Q12 BONUS B: FUNNY VOTES BY voted_up =====\n")
print(as.data.frame(q12_funny))
write.csv(q12_funny,
          "03_report/tables/q12_funny_by_voted_up.csv",
          row.names = FALSE)

p_q12_funny <- ggplot(reviews_sent %>% filter(votes_funny > 0),
                      aes(x = voted_up, y = votes_funny, fill = voted_up)) +
  geom_boxplot(outlier.size = 0.5, show.legend = FALSE) +
  scale_y_log10() +
  scale_fill_manual(values = c(`TRUE` = col_positive,
                               `FALSE` = col_negative)) +
  labs(
    title    = "Funny votes by recommendation polarity",
    subtitle = "Only reviews with votes_funny > 0 shown (log scale)",
    x        = "voted_up (recommended?)",
    y        = "votes_funny (log scale)"
  ) +
  theme_report()
ggsave("03_report/graphs/q12_funny_by_voted_up.png", p_q12_funny,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 10. Q12 (Bonus C) — Review length vs sentiment
# -----------------------------------------------------------------------------
# Context: Longer reviews might be rants (negative) or detailed praise (positive).
# We compute Pearson correlation and plot with a regression line.
reviews_sent$review_len <- nchar(reviews_sent$review)
cor_len_sent <- cor(reviews_sent$review_len, reviews_sent$sent_manual,
                    use = "complete.obs")
cat("\nCorrelation review length vs manual sentiment:",
    round(cor_len_sent, 3), "\n")

p_q12_len <- ggplot(reviews_sent, aes(x = sent_manual, y = review_len)) +
  geom_point(alpha = 0.1) +
  geom_smooth(method = "lm", color = col_negative) +
  labs(
    title = "Review length vs manual sentiment",
    x     = "Manual Bing sentiment score",
    y     = "Review length (characters)"
  ) +
  theme_report()
ggsave("03_report/graphs/q12_length_vs_sentiment.png", p_q12_len,
       width = 6.5, height = 4, dpi = 300)

# -----------------------------------------------------------------------------
# 11. Save final combined dataset with binning variables
# -----------------------------------------------------------------------------
save(reviews_sent, file = "01_data/sentiment_all_final.RData")

cat("\nAll tables saved to 03_report/tables/ and plots to 03_report/graphs/.\n")
cat("Saved final combined dataset to 01_data/sentiment_all_final.RData.\n")