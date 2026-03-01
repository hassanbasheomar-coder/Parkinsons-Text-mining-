################################################################################
# Sensitivity Analyses Script
# Four robustness checks requested by reviewer/lecturer:
#
#  (i)   Exclude review-type records — recompute publication trends
#  (ii)  Normalise term mentions per 1,000 PD publications/year
#  (iii) LDA topic stability across 20 random seeds (mean Jaccard overlap)
#  (iv)  Co-occurrence hub persistence at thresholds ≥3, ≥5, ≥10
#
# Outputs (CSV + PNG):
#   SA1_trends_no_reviews.csv / SA1_trends_no_reviews.png
#   SA2_normalised_mentions.csv / SA2_normalised_delivery_trends.png
#   SA3_lda_jaccard_stability.csv / SA3_lda_topic_stability.png
#   SA4_cooccurrence_thresholds.csv / SA4_hub_persistence.png
################################################################################

cat("  Running sensitivity analyses...\n")

# ─────────────────────────────────────────────────────────────────────────────
# (i) Exclude review-type records
# Strategy: flag abstracts that begin with review-indicator phrases or whose
# title contains "review", "meta-analysis", "systematic review".
# We cannot re-query PubMed publication type here (that would require an API
# call), so we use title-based heuristics on the cached corpus — a standard
# approach when publication-type metadata is unavailable.
# ─────────────────────────────────────────────────────────────────────────────

cat("    (i) Excluding review-type records...\n")

review_patterns <- c(
  "\\breview\\b", "\\bmeta-analysis\\b", "\\bsystematic review\\b",
  "\\bscoping review\\b", "\\bnarrative review\\b", "\\boverview\\b"
)

review_regex <- paste(review_patterns, collapse = "|")

# Flag articles whose title matches review patterns (case-insensitive)
article_df_no_reviews <- article_df %>%
  filter(!grepl(review_regex, title, ignore.case = TRUE))

n_removed <- nrow(article_df) - nrow(article_df_no_reviews)
cat("      Removed", n_removed, "review-type records\n")
cat("      Remaining:", nrow(article_df_no_reviews), "articles\n")

# Recompute publication trends on filtered corpus
pub_counts_no_reviews <- article_df_no_reviews %>%
  count(year, study_type) %>%
  mutate(corpus = "Excluding reviews")

pub_counts_original <- pub_counts %>%
  mutate(corpus = "Full corpus")

pub_counts_comparison <- bind_rows(pub_counts_original, pub_counts_no_reviews) %>%
  mutate(study_type = factor(study_type,
                             levels = c("In vitro", "In vivo", "Clinical")))

# Plot: side-by-side trends
p_sa1 <- ggplot(pub_counts_comparison,
                aes(x = year, y = n,
                    colour   = study_type,
                    linetype = study_type)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~corpus, ncol = 1) +
  scale_colour_manual(values = study_colors,     name = NULL) +
  scale_linetype_manual(values = study_linetypes, name = NULL) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5)) +
  labs(
    title    = "Sensitivity Analysis (i): Publication Trends — Full Corpus vs Excluding Reviews",
    subtitle = paste0("Reviews identified by title keyword matching (n removed = ", n_removed, ")"),
    x = "Year", y = "Number of Publications"
  ) +
  theme_pd() +
  theme(
    strip.text       = element_text(face = "bold", size = 14),
    legend.position  = "bottom",
    legend.key.width = unit(1.6, "cm")
  )

save_plot(p_sa1, "SA1_trends_no_reviews.png", width = 13, height = 8)

# Export
sa1_export <- pub_counts_comparison %>%
  select(year, study_type, n, corpus) %>%
  arrange(corpus, study_type, year)

write.csv(sa1_export,
          file.path(OUTPUT_DIR, "SA1_trends_no_reviews.csv"),
          row.names = FALSE)

cat("      SA1 complete —", n_removed, "reviews removed\n")

# ─────────────────────────────────────────────────────────────────────────────
# (ii) Normalise term mentions per 1,000 PD publications/year
# Rationale: raw mention counts grow partly because ALL PD publishing grows.
# Dividing by total articles that year × 1,000 isolates genuine interest
# in a delivery/formulation route from overall publication volume inflation.
# ─────────────────────────────────────────────────────────────────────────────

cat("    (ii) Normalising mentions per 1,000 publications/year...\n")

# Total PD publications per year (collapsed across study types)
total_pubs_per_year <- article_df %>%
  count(year, name = "total_pubs")

# Raw delivery term mentions per year (collapsed across study types)
delivery_raw_by_year <- df_tokens %>%
  filter(category == "delivery") %>%
  count(year, term, name = "raw_n")

# Top 8 delivery terms overall (same as evolution plot)
top8_delivery_terms <- delivery_raw_by_year %>%
  group_by(term) %>%
  summarise(total = sum(raw_n), .groups = "drop") %>%
  slice_max(total, n = 8) %>%
  pull(term)

# Normalise: mentions per 1,000 publications that year
delivery_normalised <- delivery_raw_by_year %>%
  filter(term %in% top8_delivery_terms) %>%
  left_join(total_pubs_per_year, by = "year") %>%
  mutate(
    norm_n      = (raw_n / total_pubs) * 1000,
    term        = fmt_term(term)
  ) %>%
  filter(!is.na(norm_n))

p_sa2 <- ggplot(delivery_normalised,
                aes(x = year, y = norm_n)) +
  geom_line(linewidth = 1.1, colour = "black") +
  geom_point(size = 1.8, colour = "black") +
  facet_wrap(~term, scales = "free_y", ncol = 4) +
  scale_x_continuous(breaks = c(2000, 2010, 2020)) +
  labs(
    title    = "Sensitivity Analysis (ii): Delivery Term Mentions Normalised per 1,000 PD Publications/Year",
    subtitle = "Controls for overall PD publication volume growth",
    x = "Year",
    y = "Mentions per 1,000 publications"
  ) +
  theme_pd() +
  theme(
    strip.text    = element_text(face = "bold", size = 13),
    axis.text.x   = element_text(size = 10, angle = 30, hjust = 1),
    panel.spacing = unit(0.6, "lines")
  )

save_plot(p_sa2, "SA2_normalised_delivery_trends.png", width = 15, height = 8)

write.csv(
  delivery_normalised %>%
    select(year, term, raw_n, total_pubs, norm_n) %>%
    arrange(term, year),
  file.path(OUTPUT_DIR, "SA2_normalised_mentions.csv"),
  row.names = FALSE
)

cat("      SA2 complete — top 8 delivery terms normalised\n")

# ─────────────────────────────────────────────────────────────────────────────
# (iii) LDA topic stability across 20 random seeds
# Method: fit LDA (k=4) with 20 different seeds, extract top-N terms per topic,
# compute pairwise Jaccard overlap between runs for each topic, report mean ± SD.
# Jaccard(A,B) = |A∩B| / |A∪B|.  Mean ≥ 0.6 is considered stable.
# ─────────────────────────────────────────────────────────────────────────────

cat("    (iii) LDA topic stability across 20 seeds...\n")

N_SEEDS    <- 20
TOP_N_WORDS <- 10
seeds_to_try <- c(1, 7, 13, 42, 99, 123, 200, 314, 512, 777,
                  888, 1000, 1234, 2024, 2025, 3000, 4567, 5678, 6789, 9999)

# Store top-N terms per topic per seed
seed_results <- list()

for (s in seq_along(seeds_to_try)) {
  seed_val <- seeds_to_try[s]
  set.seed(seed_val)

  lda_s <- tryCatch(
    LDA(dtm, k = 4, control = list(seed = seed_val)),
    error = function(e) NULL
  )

  if (is.null(lda_s)) next

  top_terms_s <- tidy(lda_s, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = TOP_N_WORDS, with_ties = FALSE) %>%
    summarise(terms = list(term), .groups = "drop") %>%
    mutate(seed = seed_val)

  seed_results[[s]] <- top_terms_s
}

seed_results <- bind_rows(seed_results)
cat("      Fitted LDA for", length(unique(seed_results$seed)), "seeds\n")

# Compute pairwise Jaccard between all pairs of seeds, per topic
jaccard <- function(a, b) length(intersect(a, b)) / length(union(a, b))

seeds_list <- unique(seed_results$seed)
jaccard_records <- list()

for (topic_i in 1:4) {
  topic_data <- seed_results %>% filter(topic == topic_i)
  pairs <- combn(nrow(topic_data), 2)

  for (p in 1:ncol(pairs)) {
    r1 <- pairs[1, p]
    r2 <- pairs[2, p]
    j  <- jaccard(topic_data$terms[[r1]], topic_data$terms[[r2]])
    jaccard_records[[length(jaccard_records) + 1]] <- tibble(
      topic   = topic_i,
      seed_a  = topic_data$seed[r1],
      seed_b  = topic_data$seed[r2],
      jaccard = j
    )
  }
}

jaccard_df <- bind_rows(jaccard_records)

# Summary statistics per topic
jaccard_summary <- jaccard_df %>%
  group_by(topic) %>%
  summarise(
    mean_jaccard = round(mean(jaccard), 3),
    sd_jaccard   = round(sd(jaccard),   3),
    min_jaccard  = round(min(jaccard),  3),
    max_jaccard  = round(max(jaccard),  3),
    n_pairs      = n(),
    .groups = "drop"
  ) %>%
  mutate(
    topic_label  = paste0("Topic ", topic),
    stable       = if_else(mean_jaccard >= 0.6, "Stable (≥0.6)", "Unstable (<0.6)")
  )

cat("      Jaccard stability summary:\n")
for (i in 1:nrow(jaccard_summary)) {
  cat("        Topic", jaccard_summary$topic[i], ": mean =",
      jaccard_summary$mean_jaccard[i], "\n")
}

# Overall mean across all topics
overall_jaccard <- round(mean(jaccard_df$jaccard), 3)
cat("      Overall mean Jaccard:", overall_jaccard, "\n")

# Plot: boxplot of Jaccard distributions per topic
p_sa3 <- ggplot(jaccard_df %>%
                  mutate(topic_label = paste0("Topic ", topic)),
                aes(x = topic_label, y = jaccard)) +
  geom_boxplot(fill = "grey80", colour = "black",
               width = 0.5, outlier.shape = 16, outlier.size = 2) +
  geom_hline(yintercept = 0.6, linetype = "dashed",
             colour = "black", linewidth = 0.8) +
  annotate("text", x = 0.6, y = 0.62, label = "Stability threshold (0.6)",
           hjust = 0, size = 4, fontface = "italic", colour = "grey30") +
  geom_text(data = jaccard_summary,
            aes(x = topic_label, y = -0.04,
                label = paste0("μ = ", mean_jaccard)),
            size = 4, fontface = "bold") +
  scale_y_continuous(limits = c(-0.06, 1.02),
                     breaks = seq(0, 1, by = 0.2)) +
  labs(
    title    = "Sensitivity Analysis (iii): LDA Topic Stability Across 20 Random Seeds",
    subtitle = paste0("Pairwise Jaccard overlap of top-", TOP_N_WORDS,
                      " words per topic  |  Overall mean Jaccard = ", overall_jaccard,
                      "  |  Dashed line = stability threshold (0.6)"),
    x = NULL,
    y = paste0("Jaccard overlap (top-", TOP_N_WORDS, " words)")
  ) +
  theme_pd() +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title    = element_text(size = 15, face = "bold",
                                 margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, colour = "grey40",
                                 margin = margin(b = 8)),
    plot.title.position = "plot"
  )

save_plot(p_sa3, "SA3_lda_topic_stability.png", width = 12, height = 6)

write.csv(
  jaccard_df %>% mutate(topic_label = paste0("Topic ", topic)),
  file.path(OUTPUT_DIR, "SA3_lda_jaccard_stability.csv"),
  row.names = FALSE
)

write.csv(
  jaccard_summary,
  file.path(OUTPUT_DIR, "SA3_lda_jaccard_summary.csv"),
  row.names = FALSE
)

cat("      SA3 complete — overall mean Jaccard =", overall_jaccard, "\n")

# ─────────────────────────────────────────────────────────────────────────────
# (iv) Co-occurrence hub persistence at thresholds ≥3, ≥5, ≥10
# Test whether the dominant drug-delivery hubs identified in Fig 9 are robust
# to the minimum co-occurrence threshold. If a hub (e.g. levodopa-oral) remains
# prominent at all three thresholds, it is a genuine strong association.
# ─────────────────────────────────────────────────────────────────────────────

cat("    (iv) Co-occurrence hub persistence across thresholds...\n")

thresholds <- c(3, 5, 10)

threshold_results <- map_dfr(thresholds, function(thresh) {

  # Filter global co-occurrence matrix to this threshold
  filtered <- cooccurrence_global %>%
    filter(n >= thresh)

  # Top 10 drug-delivery pairs by co-occurrence count
  top_pairs <- filtered %>%
    arrange(desc(n)) %>%
    slice_head(n = 10) %>%
    mutate(
      threshold   = thresh,
      pair_label  = paste0(str_to_title(drug), " × ", str_to_title(delivery)),
      rank        = row_number()
    )

  top_pairs
})

# Fix known abbreviations in pair labels
threshold_results <- threshold_results %>%
  mutate(pair_label = gsub("\\bGdnf\\b", "GDNF", pair_label),
         pair_label = gsub("\\bBdnf\\b", "BDNF", pair_label),
         pair_label = gsub("\\bPlga\\b", "PLGA", pair_label))

# Count how many thresholds each pair survives
hub_persistence <- threshold_results %>%
  count(pair_label, name = "thresholds_survived") %>%
  arrange(desc(thresholds_survived))

cat("      Pairs surviving all 3 thresholds:",
    sum(hub_persistence$thresholds_survived == 3), "\n")

# Plot: faceted bar chart, one panel per threshold
p_sa4 <- ggplot(threshold_results,
                aes(x = reorder(pair_label, n), y = n)) +
  geom_col(fill = "grey35", colour = "black",
           linewidth = 0.3, width = 0.75) +
  geom_text(aes(label = n), hjust = -0.15,
            size = 4, fontface = "bold", colour = "black") +
  coord_flip() +
  facet_wrap(~paste0("Threshold ≥", threshold), ncol = 3, scales = "free_y") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  labs(
    title    = "Sensitivity Analysis (iv): Drug × Delivery Co-occurrence Hub Persistence",
    subtitle = "Top 10 drug–delivery pairs at co-occurrence thresholds ≥3, ≥5, and ≥10",
    x = NULL,
    y = "Number of Co-occurring Abstracts"
  ) +
  theme_pd() +
  theme(
    strip.text         = element_text(face = "bold", size = 14),
    axis.text.y        = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.spacing      = unit(1.0, "lines")
  )

save_plot(p_sa4, "SA4_hub_persistence.png", width = 17, height = 7)

write.csv(
  threshold_results %>%
    select(threshold, rank, pair_label, drug, delivery, n),
  file.path(OUTPUT_DIR, "SA4_cooccurrence_thresholds.csv"),
  row.names = FALSE
)

write.csv(
  hub_persistence,
  file.path(OUTPUT_DIR, "SA4_hub_persistence_summary.csv"),
  row.names = FALSE
)

cat("      SA4 complete\n")

# ─────────────────────────────────────────────────────────────────────────────
# Summary table: all sensitivity analysis results in one place
# ─────────────────────────────────────────────────────────────────────────────

sa_summary <- tibble(
  Analysis = c(
    "SA1: Review exclusion",
    "SA1: Review exclusion",
    "SA1: Review exclusion",
    "SA2: Normalisation",
    "SA3: LDA seed stability",
    "SA3: LDA seed stability",
    "SA3: LDA seed stability",
    "SA3: LDA seed stability",
    "SA3: LDA seed stability",
    "SA4: Co-occurrence thresholds"
  ),
  Metric = c(
    "Articles in full corpus",
    "Articles after review exclusion",
    "Reviews removed (n)",
    "Top delivery term normalised (per 1,000 pubs/yr available)",
    paste0("Topic 1 mean Jaccard (top-", TOP_N_WORDS, " words)"),
    paste0("Topic 2 mean Jaccard (top-", TOP_N_WORDS, " words)"),
    paste0("Topic 3 mean Jaccard (top-", TOP_N_WORDS, " words)"),
    paste0("Topic 4 mean Jaccard (top-", TOP_N_WORDS, " words)"),
    "Overall mean Jaccard",
    "Pairs surviving all 3 thresholds (≥3, ≥5, ≥10)"
  ),
  Value = c(
    nrow(article_df),
    nrow(article_df_no_reviews),
    n_removed,
    "See SA2_normalised_mentions.csv",
    jaccard_summary$mean_jaccard[1],
    jaccard_summary$mean_jaccard[2],
    jaccard_summary$mean_jaccard[3],
    jaccard_summary$mean_jaccard[4],
    overall_jaccard,
    sum(hub_persistence$thresholds_survived == 3)
  )
)

write.csv(
  sa_summary,
  file.path(OUTPUT_DIR, "SA0_sensitivity_summary.csv"),
  row.names = FALSE
)

cat("\n  Sensitivity analyses complete.\n")
cat("  Files saved:\n")
cat("    SA0_sensitivity_summary.csv\n")
cat("    SA1_trends_no_reviews.csv / SA1_trends_no_reviews.png\n")
cat("    SA2_normalised_mentions.csv / SA2_normalised_delivery_trends.png\n")
cat("    SA3_lda_jaccard_stability.csv + summary / SA3_lda_topic_stability.png\n")
cat("    SA4_cooccurrence_thresholds.csv + summary / SA4_hub_persistence.png\n")
