################################################################################
# Export Results Script
# Save all processed data tables and results to CSV files
################################################################################

cat("  Exporting data tables...\n")

# Term frequencies

write.csv(
  term_frequencies,
  file.path(OUTPUT_DIR, "term_frequencies_by_studytype.csv"),
  row.names = FALSE
)

# Temporal data

write.csv(
  pub_counts,
  file.path(OUTPUT_DIR, "publications_by_year.csv"),
  row.names = FALSE
)

term_evolution_combined <- bind_rows(
  evolution_drug %>% mutate(category = "drug"),
  evolution_delivery %>% mutate(category = "delivery"),
  evolution_formulation %>% mutate(category = "formulation")
)

write.csv(
  term_evolution_combined,
  file.path(OUTPUT_DIR, "term_evolution_by_category.csv"),
  row.names = FALSE
)

cat("    Temporal data exported\n")

# Co-occurrence matrices

write.csv(
  cooccurrence_global_filtered,
  file.path(OUTPUT_DIR, "cooccurrence_drug_delivery_global.csv"),
  row.names = FALSE
)

write.csv(
  cooccurrence_by_study_filtered,
  file.path(OUTPUT_DIR, "cooccurrence_drug_delivery_by_studytype.csv"),
  row.names = FALSE
)

cat("    Co-occurrence matrices exported\n")

# LDA results

write.csv(
  lda_top_terms,
  file.path(OUTPUT_DIR, "LDA_top_terms_by_topic.csv"),
  row.names = FALSE
)

write.csv(
  evaluation_results,
  file.path(OUTPUT_DIR, "LDA_evaluation_metrics.csv"),
  row.names = FALSE
)

cat("    LDA results exported\n")

# ABC hypotheses

write.csv(
  untested_hypotheses,
  file.path(OUTPUT_DIR, "all_untested_hypotheses.csv"),
  row.names = FALSE
)

write.csv(
  top10_hypotheses %>% 
    select(drug, delivery, formulation, drug_delivery_papers, 
           delivery_formulation_papers, total_support),
  file.path(OUTPUT_DIR, "top10_hypotheses.csv"),
  row.names = FALSE
)

cat("    ABC hypotheses exported\n")

# Article metadata

final_meta <- article_df %>%
  distinct(pmid, .keep_all = TRUE)

write.csv(final_meta,
          file.path(OUTPUT_DIR, "Supplementary_PMID_Metadata_925.csv"),
          row.names = FALSE)

cat("    Article metadata exported\n")


# Summary statistics

summary_stats <- tibble(
  Metric = c(
    "Total Articles",
    "In Vitro Studies",
    "In Vivo Studies",
    "Clinical Studies",
    "Total Tokens (after cleaning)",
    "Drug Term Mentions",
    "Delivery Term Mentions",
    "Formulation Term Mentions",
    "Unique Drugs Identified",
    "Unique Delivery Methods Identified",
    "Unique Formulations Identified",
    "Untested ABC Hypotheses",
    "LDA Topics",
    "LDA Perplexity",
    "LDA Mean Coherence",
    "LDA Topic Diversity"
  ),
  Value = c(
    nrow(article_df),
    sum(article_df$study_type == "In vitro"),
    sum(article_df$study_type == "In vivo"),
    sum(article_df$study_type == "Clinical"),
    nrow(df_tokens),
    sum(df_tokens$category == "drug"),
    sum(df_tokens$category == "delivery"),
    sum(df_tokens$category == "formulation"),
    length(unique(df_tokens$term[df_tokens$category == "drug"])),
    length(unique(df_tokens$term[df_tokens$category == "delivery"])),
    length(unique(df_tokens$term[df_tokens$category == "formulation"])),
    nrow(untested_hypotheses),
    4,
    round(perplexity_value, 2),
    round(mean_coherence, 4),
    round(diversity, 4)
  )
)

write.csv(
  summary_stats,
  file.path(OUTPUT_DIR, "analysis_summary_statistics.csv"),
  row.names = FALSE
)

cat("    Summary statistics exported\n")

# Export summary

cat("\n  Exported files:\n")
cat("    - term_frequencies_by_studytype.csv\n")
cat("    - publications_by_year.csv\n")
cat("    - term_evolution_by_category.csv\n")
cat("    - cooccurrence_drug_delivery_global.csv\n")
cat("    - cooccurrence_drug_delivery_by_studytype.csv\n")
cat("    - LDA_top_terms_by_topic.csv\n")
cat("    - LDA_evaluation_metrics.csv\n")
cat("    - all_untested_hypotheses.csv\n")
cat("    - top10_hypotheses.csv\n")
cat("    - PMID_list_925_articles.csv\n")
cat("    - Supplementary_StopWords_List.csv\n")
cat("    - analysis_summary_statistics.csv\n")

cat("    - SA0_sensitivity_summary.csv\n")
cat("    - SA1_trends_no_reviews.csv / SA1_trends_no_reviews.png\n")
cat("    - SA2_normalised_mentions.csv / SA2_normalised_delivery_trends.png\n")
cat("    - SA3_lda_jaccard_stability.csv + summary / SA3_lda_topic_stability.png\n")
cat("    - SA4_cooccurrence_thresholds.csv + summary / SA4_hub_persistence.png\n")

