################################################################################
# Frequency Analysis Script (UPDATED)
# Calculate term frequencies, temporal trends, and co-occurrence patterns
# CHANGES: Increased top drugs from 10 to 20 for heatmaps
################################################################################

# Term frequencies by category and study type

term_frequencies <- df_tokens %>%
  filter(category %in% c("drug", "delivery", "formulation")) %>%
  count(term, category, study_type, name = "frequency") %>%
  group_by(term, category) %>%
  mutate(n_documents = n()) %>%
  ungroup()

cat("  Term frequencies calculated\n")

# Publication counts over time

pub_counts <- article_df %>%
  count(year, study_type)

cat("  Publication trends calculated\n")

# Top terms by category

top_drugs <- get_top_terms(df_tokens, "drug", n = 9)
top_delivery <- get_top_terms(df_tokens, "delivery", n = 9)
top_formulation <- get_top_terms(df_tokens, "formulation", n = 9)

cat("  Top terms identified\n")

# Term evolution over time

term_evolution_drug <- df_tokens %>%
  filter(category == "drug") %>%
  count(term, name = "total") %>%
  slice_max(total, n = 8) %>%
  pull(term)

term_evolution_delivery <- df_tokens %>%
  filter(category == "delivery") %>%
  count(term, name = "total") %>%
  slice_max(total, n = 8) %>%
  pull(term)

term_evolution_formulation <- df_tokens %>%
  filter(category == "formulation") %>%
  count(term, name = "total") %>%
  slice_max(total, n = 8) %>%
  pull(term)

evolution_drug <- df_tokens %>%
  filter(category == "drug", term %in% term_evolution_drug, !is.na(year)) %>%
  count(year, study_type, term, name = "n")

evolution_delivery <- df_tokens %>%
  filter(category == "delivery", term %in% term_evolution_delivery, !is.na(year)) %>%
  count(year, study_type, term, name = "n")

evolution_formulation <- df_tokens %>%
  filter(category == "formulation", term %in% term_evolution_formulation, !is.na(year)) %>%
  count(year, study_type, term, name = "n")

cat("  Temporal evolution calculated\n")

# Co-occurrence analysis

doc_drugs <- df_tokens %>%
  filter(category == "drug") %>%
  distinct(doc_id, term) %>%
  rename(drug = term)

doc_delivery <- df_tokens %>%
  filter(category == "delivery") %>%
  distinct(doc_id, term) %>%
  rename(delivery = term)

doc_formulation <- df_tokens %>%
  filter(category == "formulation") %>%
  distinct(doc_id, term) %>%
  rename(formulation = term)

# Global drug × delivery co-occurrence
# UPDATED: Changed from n = 10 to n = 20

pairs_drug_delivery <- inner_join(doc_drugs, doc_delivery, by = "doc_id")
cooccurrence_global <- pairs_drug_delivery %>%
  count(drug, delivery, name = "n")

top_drugs_list <- cooccurrence_global %>%
  count(drug, wt = n, name = "total") %>%
  slice_max(total, n = 20) %>%  # CHANGED: 10 -> 20
  pull(drug)

top_delivery_list <- cooccurrence_global %>%
  count(delivery, wt = n, name = "total") %>%
  slice_max(total, n = 10) %>%  # Keep delivery at 10 for readability
  pull(delivery)

cooccurrence_global_filtered <- cooccurrence_global %>%
  filter(drug %in% top_drugs_list, delivery %in% top_delivery_list)

# Drug × delivery by study type
# UPDATED: Changed from n = 8 to n = 20

doc_drugs_by_study <- df_tokens %>%
  filter(category == "drug") %>%
  distinct(doc_id, study_type, term) %>%
  rename(drug = term)

doc_delivery_by_study <- df_tokens %>%
  filter(category == "delivery") %>%
  distinct(doc_id, study_type, term) %>%
  rename(delivery = term)

pairs_by_study <- inner_join(
  doc_drugs_by_study,
  doc_delivery_by_study,
  by = c("doc_id", "study_type")
)

cooccurrence_by_study <- pairs_by_study %>%
  count(study_type, drug, delivery, name = "n")

top_drugs_study <- cooccurrence_by_study %>%
  group_by(drug) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  slice_max(total, n = 20) %>%  # CHANGED: 8 -> 20
  pull(drug)

top_delivery_study <- cooccurrence_by_study %>%
  group_by(delivery) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  slice_max(total, n = 8) %>%  # Keep delivery at 8 for readability
  pull(delivery)

cooccurrence_by_study_filtered <- cooccurrence_by_study %>%
  filter(drug %in% top_drugs_study, delivery %in% top_delivery_study)

cat("  Co-occurrence matrices created\n")

# Translational gap analysis

trans_counts <- df_tokens %>%
  filter(category == "delivery") %>%
  count(study_type, term, name = "n")

trans_wide <- trans_counts %>%
  pivot_wider(names_from = study_type, values_from = n, values_fill = 0) %>%
  mutate(total = Clinical + `In vitro` + `In vivo`) %>%
  slice_max(total, n = 20, with_ties = FALSE) %>%
  mutate(label_text = term)

cat("  Translational gap data prepared\n")

