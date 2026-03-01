################################################################################
# Advanced Analysis Script (UPDATED)
# Topic modeling (LDA) and ABC hypothesis generation
# CHANGES:
#   • ABC table now includes Drug Class column and "Indirect Evidence" label
#   • top10_hypotheses carries drug_class for downstream use in figure 12/13
################################################################################

# ── LDA topic modeling ────────────────────────────────────────────────────────

cat("  Running LDA topic modeling...\n")

dtm_data <- df_tokens %>%
  filter(term != "") %>%
  count(doc_id, term) %>%
  rename(freq = n)

dtm <- cast_dtm(dtm_data, document = doc_id, term = term, value = freq)
dtm <- dtm[rowSums(as.matrix(dtm)) > 0, ]

set.seed(123)
lda_model <- LDA(dtm, k = 4, control = list(seed = 123))

lda_terms <- tidy(lda_model, matrix = "beta")
lda_top_terms <- lda_terms %>%
  group_by(topic) %>%
  slice_max(beta, n = 12) %>%
  arrange(topic, desc(beta))

cat("    LDA model fitted (k=4 topics)\n")

# ── LDA evaluation ────────────────────────────────────────────────────────────

perplexity_value <- perplexity(lda_model, newdata = dtm)

topics_matrix <- as.matrix(posterior(lda_model)$terms)
dtm_matrix    <- as.matrix(dtm)

calculate_topic_coherence <- function(topic_idx, topics_mat, dtm_mat, top_n = 10) {
  top_terms_idx <- order(topics_mat[topic_idx, ], decreasing = TRUE)[1:top_n]
  doc_freq   <- colSums(dtm_mat > 0)
  total_docs <- nrow(dtm_mat)
  pmi_scores <- c()
  for (i in 1:(top_n - 1)) {
    for (j in (i + 1):top_n) {
      term_i   <- top_terms_idx[i]
      term_j   <- top_terms_idx[j]
      co_occur <- sum((dtm_mat[, term_i] > 0) & (dtm_mat[, term_j] > 0))
      if (co_occur == 0) co_occur <- 0.5
      p_i  <- doc_freq[term_i] / total_docs
      p_j  <- doc_freq[term_j] / total_docs
      p_ij <- co_occur / total_docs
      pmi  <- log(p_ij / (p_i * p_j))
      pmi_scores <- c(pmi_scores, pmi)
    }
  }
  return(mean(pmi_scores))
}

topic_coherences <- numeric(4)
for (i in 1:4) {
  tryCatch({
    topic_coherences[i] <- calculate_topic_coherence(i, topics_matrix, dtm_matrix, top_n = 10)
  }, error = function(e) {
    topic_coherences[i] <- NA
  })
}

mean_coherence <- mean(topic_coherences, na.rm = TRUE)

all_top_terms <- lapply(1:4, function(i) {
  colnames(dtm)[order(topics_matrix[i, ], decreasing = TRUE)[1:10]]
})
unique_terms <- unique(unlist(all_top_terms))
diversity    <- length(unique_terms) / length(unlist(all_top_terms))

evaluation_results <- data.frame(
  Metric = c("Perplexity", "Mean Coherence (PMI)",
             paste0("Topic ", 1:4, " Coherence"), "Topic Diversity"),
  Value  = c(perplexity_value, mean_coherence, topic_coherences, diversity),
  Interpretation = c("Lower is better", "Higher is better",
                     rep("Higher is better", 4), "Higher is better"),
  stringsAsFactors = FALSE
)

cat("    Evaluation complete\n")
cat("      Perplexity:", round(perplexity_value, 2), "\n")
cat("      Mean Coherence:", round(mean_coherence, 4), "\n")
cat("      Topic Diversity:", round(diversity, 4), "\n")

# ── ABC hypothesis generation ─────────────────────────────────────────────────

cat("  Generating ABC hypotheses...\n")

# A–B: Drug–Delivery co-occurrences
drug_delivery_docs <- df_tokens %>%
  filter(category %in% c("drug", "delivery")) %>%
  distinct(doc_id, category, term) %>%
  pivot_wider(names_from = category, values_from = term, values_fn = list) %>%
  unnest(cols = drug) %>%
  unnest(cols = delivery) %>%
  distinct(doc_id, drug, delivery)

drug_delivery_support <- drug_delivery_docs %>%
  count(drug, delivery, name = "drug_delivery_papers")

# B–C: Delivery–Formulation co-occurrences
delivery_formulation_docs <- df_tokens %>%
  filter(category %in% c("delivery", "formulation")) %>%
  distinct(doc_id, category, term) %>%
  pivot_wider(names_from = category, values_from = term, values_fn = list) %>%
  unnest(cols = delivery) %>%
  unnest(cols = formulation) %>%
  distinct(doc_id, delivery, formulation)

delivery_formulation_support <- delivery_formulation_docs %>%
  count(delivery, formulation, name = "delivery_formulation_papers")

# Build all A–B–C paths
all_paths <- drug_delivery_docs %>%
  distinct(drug, delivery) %>%
  inner_join(
    delivery_formulation_docs %>% distinct(delivery, formulation),
    by = "delivery"
  ) %>%
  distinct(drug, delivery, formulation)

# Known drug–formulation combinations (already tested)
known_combinations <- df_tokens %>%
  filter(category %in% c("drug", "formulation")) %>%
  distinct(doc_id, category, term) %>%
  pivot_wider(names_from = category, values_from = term, values_fn = list) %>%
  unnest(cols = drug) %>%
  unnest(cols = formulation) %>%
  distinct(drug, formulation)

# Untested hypotheses ranked by indirect evidence
untested_hypotheses <- all_paths %>%
  anti_join(known_combinations, by = c("drug", "formulation")) %>%
  left_join(drug_delivery_support,      by = c("drug", "delivery")) %>%
  left_join(delivery_formulation_support, by = c("delivery", "formulation")) %>%
  mutate(
    drug_delivery_papers       = coalesce(drug_delivery_papers, 0L),
    delivery_formulation_papers = coalesce(delivery_formulation_papers, 0L),
    total_support              = drug_delivery_papers + delivery_formulation_papers
  ) %>%
  arrange(desc(total_support), desc(drug_delivery_papers), desc(delivery_formulation_papers))

cat("    Found", nrow(untested_hypotheses), "untested hypotheses\n")

# Select top 20 diverse hypotheses (one per drug)
best_per_drug <- untested_hypotheses %>%
  filter(total_support >= 5) %>%
  group_by(drug) %>%
  slice_max(total_support, n = 1, with_ties = FALSE) %>%
  ungroup()

top10_hypotheses <- best_per_drug %>%
  arrange(desc(total_support), desc(drug_delivery_papers), desc(delivery_formulation_papers)) %>%
  slice(1:20) %>%
  mutate(
    drug_clean        = str_to_title(drug),
    delivery_clean    = str_to_title(delivery),
    formulation_clean = str_to_title(formulation),
    # ── NEW: add drug class ──────────────────────────────────────────────
    drug_class        = sapply(drug, get_drug_class)
  )

cat("    Top 20 hypotheses selected\n")
cat("      Best:", top10_hypotheses$drug_clean[1], "+",
    top10_hypotheses$delivery_clean[1], "+",
    top10_hypotheses$formulation_clean[1],
    "(", top10_hypotheses$total_support[1], "papers)\n")
