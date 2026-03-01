################################################################################
# Data Cleaning Script
# Tokenize text, remove stop words, normalize terms, assign categories
################################################################################

# Load and prepare stop words

data("stop_words")

custom_stop_words <- tibble(word = c(
  "study", "result", "results", "conclusion", "analysis",
  "method", "patients", "clinical", "parkinson",
  "parkinsons", "disease"
))

all_stop_words <- bind_rows(stop_words, custom_stop_words)
all_stop_words <- distinct(all_stop_words)

write.csv(
  all_stop_words %>% arrange(word),
  file.path(OUTPUT_DIR, "Supplementary_StopWords_List.csv"),
  row.names = FALSE
)

cat("  Stop words list created (", nrow(all_stop_words), "words)\n")

# Tokenization

article_df <- article_df %>%
  mutate(text = paste(title, abstract))

df_tokens <- article_df %>%
  select(doc_id, study_type, year, text) %>%
  unnest_tokens(word, text)

cat("  Text tokenized into", nrow(df_tokens), "words\n")

# Remove stop words

df_tokens <- df_tokens %>%
  anti_join(all_stop_words, by = "word")

cat("  Stop words removed, remaining:", nrow(df_tokens), "words\n")

# Normalize terms and assign categories

df_tokens <- df_tokens %>%
  mutate(year = as.integer(year))

df_tokens$term <- sapply(df_tokens$word, normalize_term)
df_tokens$category <- sapply(df_tokens$word, assign_category)

cat("  Terms normalized and categorized\n")

# Set factor levels for consistent ordering

df_tokens$study_type <- factor(
  df_tokens$study_type,
  levels = c("Clinical", "In vitro", "In vivo")
)

article_df$study_type <- factor(
  article_df$study_type,
  levels = c("Clinical", "In vitro", "In vivo")
)

# Save processed data

saveRDS(df_tokens, file.path(OUTPUT_DIR, "df_tokens.rds"))

cat("  Processed tokens saved\n")

# Summary

cat("\n  Summary:\n")
cat("    Documents:", nrow(article_df), "\n")
cat("    Tokens:", nrow(df_tokens), "\n")
cat("    Drug terms:", sum(df_tokens$category == "drug"), "\n")
cat("    Delivery terms:", sum(df_tokens$category == "delivery"), "\n")
cat("    Formulation terms:", sum(df_tokens$category == "formulation"), "\n")
