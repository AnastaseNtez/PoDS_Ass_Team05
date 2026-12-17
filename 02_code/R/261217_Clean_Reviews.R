# =============================================================================
# Script: 261217_Clean_Reviews.R
# Purpose: Clean Terraria user reviews according to Exercise 6 + Assignment Task 3
# Team: 005 | Game: Terraria (gameid = 105600)
# Input:  01_data/raw/gamereviews.RData   (object: game.rev)
# Output: 01_data/reviews_final.RData     (object: reviews_final)
# =============================================================================

# Load packages
# stringr  : consistent string functions (str_replace_all, str_match, str_squish, ...)
# hunspell : spell checker (hunspell_check) used to drop misspelled words
# dplyr    : convenient data manipulation
library(stringr)
library(hunspell)
library(dplyr)

# -----------------------------------------------------------------------------
# 0. Load raw reviews
# -----------------------------------------------------------------------------
# We load the object saved in Task 2. It is called game.rev because the
# Collect_Steam_Reviews.R script saved it with that name.
load("01_data/raw/gamereviews.RData")

# Create game.rev as a copy so it matches Exercise 6 naming
game.rev <- gamereviews

# Sanity check: confirm object name and size
stopifnot(exists("game.rev"))
message("Loaded game.rev with ", nrow(game.rev), " reviews.")

# -----------------------------------------------------------------------------
# 1. Create working copy
# -----------------------------------------------------------------------------
# We never modify game.rev directly. Keeping the raw data intact lets us
# re-run cleaning steps without re-collecting from the API.
reviews.clean <- game.rev

# -----------------------------------------------------------------------------
# 2. Extract game rating from review text (Exercise 6, Task 3.4)
# -----------------------------------------------------------------------------
# Some reviewers write "10/10", "8.6/10", "9 / 10".
# We capture the number before /10 into a numeric column `rating`.
# str_match returns a matrix: column 1 = full match, column 2 = capture group.
# regex: ([0-9]+(?:\\.[0-9]+)?)\\s*/\\s*10
#   ([0-9]+(?:\\.[0-9]+)?) = integer or decimal number
#   \\s*/\\s*10            = slash with optional spaces and "10"
# If no match, str_match gives NA, and as.numeric(NA) stays NA.
rating_match <- str_match(
  reviews.clean$review,
  "([0-9]+(?:\\.[0-9]+)?)\\s*/\\s*10"
)
reviews.clean$rating <- as.numeric(rating_match[, 2])

# Quick look: how many reviews had an explicit rating?
message("Reviews with extracted rating: ", sum(!is.na(reviews.clean$rating)))

# -----------------------------------------------------------------------------
# 3. Replace typographic apostrophes/accents with straight apostrophe
# -----------------------------------------------------------------------------
# BEFORE non-ASCII removal.
# \u2019 = ’ (right single quote), \u00B4 = ´ (acute accent)
# Otherwise "don’t" becomes "dont" after non-ASCII stripping and we lose the
# ability to detect "n't".
reviews.clean$review <- str_replace_all(reviews.clean$review, "[\u2019\u00B4]", "'")

# -----------------------------------------------------------------------------
# 4. Remove all non-ASCII characters
# -----------------------------------------------------------------------------
# Removes emojis, Cyrillic, accented letters (Café -> Caf).
# [^\\x00-\\x7F] = any character outside the 7-bit ASCII range.
reviews.clean$review <- str_replace_all(reviews.clean$review, "[^\\x00-\\x7F]", "")

# -----------------------------------------------------------------------------
# 5. Remove URLs
# -----------------------------------------------------------------------------
# Matches http:// or https:// followed by non-whitespace characters.
reviews.clean$review <- str_replace_all(reviews.clean$review, "https?://\\S+", "")

# -----------------------------------------------------------------------------
# 6. Fix repeated letters (goooood -> goood)
# -----------------------------------------------------------------------------
# Exercise says: replace 3+ consecutive identical letters with 2.
# Why 2 and not 1? "goooood" -> "good" if 4->2? Wait: goooood has 4 o's.
# Rule: ([a-zA-Z])\\1{2,} matches a letter followed by itself 2+ more times
# (total 3+). Replacing with \\1\\1 reduces to two copies.
# "goooood" (4 o's) -> "goood"?? Actually 4 o's -> 2 o's = "good". Correct.
# "likeeee" (4 e's) -> "likeee" (3 e's) -> wait, 4 e's reduced to 2 => "likee".
# The optional challenge later handles whether two letters are valid.
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  "([a-zA-Z])\\1{2,}",
  "\\1\\1"
)

# -----------------------------------------------------------------------------
# 7. Expand contractions: won't, can't, then general n't -> not
# -----------------------------------------------------------------------------
# Handle irregular forms first, because "won't" is not "wo not".
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  regex("won't", ignore_case = TRUE),
  "will not"
)
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  regex("can't", ignore_case = TRUE),
  "can not"
)

# General "n't": "didn't" -> "did not"
# Use a capture group for the verb part so we keep it and add " not".
# We match word characters before n't; \\b ensures word boundary.
# regex(ignore_case = TRUE) catches "Don't", "DON'T".
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  regex("(\\w+)n't\\b", ignore_case = TRUE),
  "\\1 not"
)

# Forms without apostrophe: "dont", "didnt", "cant" etc.
# Careful: simply making apostrophe optional would turn "want" -> "wa not".
# Solution: capture known auxiliary verbs, then optional apostrophe, then "t".
# (do|does|did|is|are|was|were|has|have|had|could|would|should) + n?t
# Examples: "dont" -> "do not", "didnt" -> "did not", "isnt" -> "is not".
aux <- "(do|does|did|is|are|was|were|has|have|had|could|would|should)"
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  regex(paste0("\\b", aux, "n'?t\\b"), ignore_case = TRUE),
  "\\1 not"
)
# Also handle "cannot" -> "can not" (already covered by can't, but just in case)
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  regex("\\bcannot\\b", ignore_case = TRUE),
  "can not"
)

# -----------------------------------------------------------------------------
# 8. Remove numbers
# -----------------------------------------------------------------------------
# Note: rating was already extracted in step 2, so removing digits now is safe.
reviews.clean$review <- str_replace_all(reviews.clean$review, "[0-9]", "")

# -----------------------------------------------------------------------------
# 9. Replace punctuation and symbols with a space
# -----------------------------------------------------------------------------
# Important: use a SPACE, not empty string.
# Otherwise "anti-cheat" -> "anticheat" (not in dictionary -> deleted later).
# [:punct:] does not cover symbols like $ + < = > ^ | ~ in stringr,
# so we also include those explicitly.
reviews.clean$review <- str_replace_all(
  reviews.clean$review,
  "[[:punct:]\\$\\+\\<\\=\\>\\^\\|\\~]",
  " "
)

# -----------------------------------------------------------------------------
# 10. Replace newlines/tabs with a space
# -----------------------------------------------------------------------------
reviews.clean$review <- str_replace_all(reviews.clean$review, "[\\r\\n\\t]", " ")

# -----------------------------------------------------------------------------
# 11. Trim and collapse multiple spaces
# -----------------------------------------------------------------------------
# str_squish removes leading/trailing spaces and reduces multiple spaces to one.
reviews.clean$review <- str_squish(reviews.clean$review)

# -----------------------------------------------------------------------------
# 12. Remove reviews that are now a single character
# -----------------------------------------------------------------------------
# After cleaning, some reviews may be only one letter like "a" or "k".
# Those carry no analyzable sentiment.
reviews.clean$review <- ifelse(nchar(reviews.clean$review) == 1, "", reviews.clean$review)

# -----------------------------------------------------------------------------
# 13. Spell checking: drop misspelled words
# -----------------------------------------------------------------------------
# We check every UNIQUE word only once, then keep correct words with %in%.
# Why unique? hunspell_check is vectorised and checking 10000 reviews word-by-word
# is slow; checking each distinct word once is much faster.
# Note: We spell-check BEFORE lowercasing, because hunspell is case-sensitive.
reviews.checked <- reviews.clean

# 13a. Demonstrate on first review (Exercise 6 asks for review1/words/words_correct)
review1 <- reviews.checked$review[1]
words   <- str_split(review1, "\\s+")[[1]]
# hunspell_check returns logical TRUE/FALSE per word
words_correct <- words[hunspell_check(words, dict = "en_US")]
# Rebuild review1 (not saved back to data frame here; just demonstration)
review1 <- paste(words_correct, collapse = " ")

# 13b. Full spell-check across all reviews
# Collect all unique words from all reviews
all_words <- unique(unlist(str_split(reviews.checked$review, "\\s+")))
all_words <- all_words[nzchar(all_words)]   # drop empty strings

# Check each unique word once
is_correct <- hunspell_check(all_words, dict = "en_US")

# Log removed words (for the question "which words does the spell checker remove most often?")
removed_words <- all_words[!is_correct]
removed_freq  <- sort(table(removed_words), decreasing = TRUE)
message("Most frequently removed words (top 20):")
print(head(removed_freq, 20))

# Keep only correctly spelled words in every review
correct_set <- all_words[is_correct]
reviews.checked$review <- sapply(
  str_split(reviews.checked$review, "\\s+"),
  function(w) paste(w[w %in% correct_set], collapse = " ")
)

# -----------------------------------------------------------------------------
# 14. Lowercase everything (after spell check)
# -----------------------------------------------------------------------------
reviews.checked$review <- tolower(reviews.checked$review)

# -----------------------------------------------------------------------------
# 15. Drop empty reviews and save final dataset
# -----------------------------------------------------------------------------
# Some reviews may now be empty (were non-English, only symbols, or all words
# were misspelled and removed).
reviews_final <- reviews.checked[reviews.checked$review != "", , drop = FALSE]
rownames(reviews_final) <- NULL

# Save to 01_data/ (not raw!) as required by Task 3
save(reviews_final, file = "01_data/reviews_final.RData")
message("Saved reviews_final.RData with ", nrow(reviews_final), " reviews.")