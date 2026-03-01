################################################################################
# Visualization Script — PUBLICATION READY VERSION
# All figures: black & white, large fonts, polished axes, clean labels
#
# KEY CHANGE vs previous version:
#  Fig 2 — drug bar chart uses only "core" PD drug terms (same set as the
#           original coloured graph).  The expanded drug list (gdnf, bdnf,
#           curcumin, nicotine, etc.) is still used in ALL other analyses
#           (heatmaps, ABC, LDA) — only the Fig 2 display list is restricted.
################################################################################

library(gridExtra)
library(grid)

cat("  Creating visualizations...\n")

# ── Shared helper: Title Case + fix known abbreviations ──────────────────────

fmt_term <- function(x) {
  x <- str_to_title(x)
  x <- gsub("\\bPlga\\b",  "PLGA",  x)
  x <- gsub("\\bPeg\\b",   "PEG",   x)
  x <- gsub("\\bBdnf\\b",  "BDNF",  x)
  x <- gsub("\\bGdnf\\b",  "GDNF",  x)
  x <- gsub("\\bCoq10\\b", "CoQ10", x)
  x <- gsub("\\bAav2\\b",  "AAV2",  x)
  x <- gsub("\\bAav9\\b",  "AAV9",  x)
  x
}

fix_drug_caps <- function(x) {
  x <- gsub("\\bBdnf\\b",  "BDNF",  x)
  x <- gsub("\\bGdnf\\b",  "GDNF",  x)
  x <- gsub("\\bCoq10\\b", "CoQ10", x)
  x <- gsub("\\bAav2\\b",  "AAV2",  x)
  x <- gsub("\\bAav9\\b",  "AAV9",  x)
  x
}

# ── Core drug terms for Fig 2 (matches original coloured graph) ──────────────
# These are the classic approved PD drugs only — the same terms that were in
# assign_category() before the expanded list was added.
# gdnf, bdnf, curcumin, nicotine, caffeine, GLP-1 agonists, gene therapy
# vectors, iron chelators etc. are intentionally excluded from this plot.

core_pd_drug_terms <- c(
  "levodopa", "l-dopa", "carbidopa", "benserazide",
  "entacapone", "tolcapone", "opicapone",
  "rasagiline", "selegiline", "safinamide",
  "pramipexole", "ropinirole", "rotigotine", "apomorphine",
  "bromocriptine", "cabergoline", "pergolide", "piribedil",
  "amantadine",
  "trihexyphenidyl", "benztropine", "biperiden",
  "istradefylline"
)

# Re-derive top_drugs using only core terms
top_drugs_fig2 <- df_tokens %>%
  filter(category == "drug", term %in% core_pd_drug_terms) %>%
  count(study_type, term, name = "n") %>%
  group_by(study_type) %>%
  slice_max(n, n = 9, with_ties = FALSE) %>%
  ungroup()

# ── Figure 1: Publications over time ─────────────────────────────────────────

pub_counts_plot <- pub_counts %>%
  mutate(study_type = factor(study_type,
                             levels = c("In vitro", "In vivo", "Clinical")))

p_publications <- ggplot(pub_counts_plot,
                         aes(x = year, y = n,
                             colour   = study_type,
                             linetype = study_type,
                             shape    = study_type)) +
  geom_line(linewidth = 1.7) +
  geom_point(size = 3.5, stroke = 1.2) +
  scale_colour_manual(values = study_colors,     name = NULL) +
  scale_linetype_manual(values = study_linetypes, name = NULL) +
  scale_shape_manual(
    values = c("Clinical" = 16, "In vitro" = 17, "In vivo" = 15), name = NULL) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5)) +
  labs(title = "Publications Over Time by Study Type",
       x = "Year", y = "Number of Publications") +
  theme_pd() +
  theme(
    legend.position   = c(0.18, 0.80),
    legend.background = element_rect(fill = "white", colour = "grey60",
                                     linewidth = 0.5),
    legend.margin     = margin(4, 9, 4, 9),
    legend.key.width  = unit(1.8, "cm"),
    panel.grid.major.x = element_line(colour = "grey90")
  )

save_plot(p_publications, "01_publications_by_study_type.png", 12, 6)
cat("    Figure 1 saved\n")

# ── Figures 2–4: Faceted bar charts ──────────────────────────────────────────

make_term_barchart <- function(data, plot_title, bar_fill) {
  data %>%
    mutate(
      study_type = factor(study_type, levels = c("In vitro", "In vivo", "Clinical")),
      term       = fct_reorder(term, n)
    ) %>%
    ggplot(aes(x = term, y = n)) +
    geom_col(fill = bar_fill, width = 0.75) +
    geom_text(aes(label = n), hjust = -0.1, size = 4.5, fontface = "bold",
              colour = "black") +
    coord_flip() +
    facet_wrap(~study_type, ncol = 1, scales = "free_y") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
    labs(title = plot_title, x = NULL, y = "Frequency") +
    theme_pd() +
    theme(
      strip.text         = element_text(face = "bold", size = 15),
      axis.text.y        = element_text(size = 13),
      panel.grid.major.y = element_blank(),
      panel.spacing      = unit(0.8, "lines")
    )
}

# Fig 2: uses top_drugs_fig2 (core terms only — matches original graph data)
save_plot(
  make_term_barchart(top_drugs_fig2,  "Top 9 Drug Terms by Study Type",        "grey30"),
  "02_top_terms_drug_by_studytype.png", 9, 11)
cat("    Figure 2 saved\n")

# Figs 3–4: delivery and formulation unchanged
save_plot(
  make_term_barchart(top_delivery,    "Top 9 Delivery Terms by Study Type",    "grey50"),
  "03_top_terms_delivery_by_studytype.png", 9, 11)
cat("    Figure 3 saved\n")

save_plot(
  make_term_barchart(top_formulation, "Top 9 Formulation Terms by Study Type", "grey70"),
  "04_top_terms_formulation_by_studytype.png", 9, 11)
cat("    Figure 4 saved\n")

# ── Figures 5–7: Term evolution over time ────────────────────────────────────

plot_term_evolution <- function(evolution_data, category_name, filename) {
  evolution_data %>%
    mutate(
      study_type = factor(study_type, levels = c("In vitro", "In vivo", "Clinical")),
      term       = fmt_term(term)
    ) %>%
    ggplot(aes(x = year, y = n, colour = study_type, linetype = study_type)) +
    geom_line(linewidth = 1.2) +
    facet_wrap(~term, scales = "free_y") +
    scale_colour_manual(values = study_colors,     name = NULL) +
    scale_linetype_manual(values = study_linetypes, name = NULL) +
    scale_x_continuous(breaks = c(2000, 2010, 2020)) +
    labs(
      title = paste0("Temporal Trends: Top 8 ",
                     tools::toTitleCase(category_name), " Terms (1995–2025)"),
      x = "Year", y = "Mentions per Year"
    ) +
    theme_pd() +
    theme(
      strip.text       = element_text(face = "bold", size = 13),
      legend.position  = "bottom",
      legend.key.width = unit(1.6, "cm"),
      panel.spacing    = unit(0.6, "lines"),
      axis.text.x      = element_text(size = 11, angle = 30, hjust = 1)
    ) -> p
  save_plot(p, filename, width = 14, height = 9)
}

plot_term_evolution(evolution_drug,        "drug",        "05_term_evolution_drug.png")
cat("    Figure 5 saved\n")
plot_term_evolution(evolution_delivery,    "delivery",    "06_term_evolution_delivery.png")
cat("    Figure 6 saved\n")
plot_term_evolution(evolution_formulation, "formulation", "07_term_evolution_formulation.png")
cat("    Figure 7 saved\n")

# ── Figure 8: Translational gap ──────────────────────────────────────────────

table_data_trans <- trans_wide %>%
  select(Delivery = term, `In vitro`, `In vivo`, Clinical) %>%
  mutate(Delivery = fmt_term(Delivery)) %>%
  arrange(desc(`In vitro` + `In vivo` + Clinical))

table_grob_trans <- tableGrob(
  table_data_trans, rows = NULL,
  theme = ttheme_minimal(
    base_size = 8,
    core    = list(
      fg_params = list(hjust = 0, x = 0.05, col = "black"),
      bg_params = list(fill  = c("white", "grey96"), col = "grey65", lwd = 0.5)
    ),
    colhead = list(
      fg_params = list(fontface = "bold", col = "black", hjust = 0.5, x = 0.5),
      bg_params = list(fill = "grey82", col = "black", lwd = 0.8)
    )
  )
)

trans_plot <- trans_wide %>%
  mutate(label_text = fmt_term(term))

p_translational <- ggplot(trans_plot,
                          aes(x = `In vitro`, y = Clinical,
                              size = `In vivo`, label = label_text)) +
  geom_point(shape = 21, fill = "grey60", colour = "black",
             alpha = 0.85, stroke = 0.8) +
  geom_text_repel(size = 4, fontface = "bold", colour = "black",
                  max.overlaps = 25, segment.size = 0.4,
                  segment.colour = "grey40", box.padding = 0.45) +
  scale_size(range = c(3, 13), name = "In vivo mentions") +
  labs(
    title    = "Translational Gap in Parkinson's Drug Delivery",
    subtitle = "Bubble size = In vivo mentions",
    x = "In Vitro Mentions", y = "Clinical Mentions"
  ) +
  theme_pd() +
  theme(legend.position = "right") +
  annotation_custom(
    table_grob_trans,
    xmin = -Inf, xmax = 20,
    ymin = 35,   ymax = Inf
  ) +
  coord_cartesian(clip = "off")

save_plot(p_translational, "08_translational_gap.png", 14, 8)
cat("    Figure 8 saved\n")

# ── Figure 9: Global drug × delivery heatmap ─────────────────────────────────

cooccurrence_global_plot <- cooccurrence_global_filtered %>%
  mutate(drug = fmt_term(drug), delivery = fmt_term(delivery))

p_heatmap <- ggplot(cooccurrence_global_plot,
                    aes(x = delivery, y = drug, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_gradient(
    low = "grey96", high = "grey8", name = "Co-occurrences",
    guide = guide_colourbar(barwidth = 1, barheight = 10,
                            title.position = "top", title.hjust = 0.5)
  ) +
  labs(title    = "Drug × Delivery System Co-occurrence",
       subtitle = "Number of abstracts mentioning both terms (top 20 drugs)",
       x = "Delivery System", y = "Drug") +
  theme_pd() +
  theme(
    axis.text.x     = element_text(angle = 40, hjust = 1, size = 13),
    axis.text.y     = element_text(size = 12),
    legend.position = "right",
    panel.grid      = element_blank()
  )

save_plot(p_heatmap, "09_heatmap_drug_delivery_global.png", 11, 13)
cat("    Figure 9 saved\n")

# ── Figure 10: Co-occurrence by study type ────────────────────────────────────

cooccurrence_by_study_filtered %>%
  mutate(
    drug       = fmt_term(drug),
    delivery   = fmt_term(delivery),
    study_type = factor(study_type, levels = c("In vitro", "In vivo", "Clinical"))
  ) %>%
  ggplot(aes(x = delivery, y = drug, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_gradient(low = "grey96", high = "grey8", name = "Co-occurrences") +
  facet_wrap(~study_type, nrow = 1) +
  labs(title    = "Drug × Delivery System Co-occurrence by Study Type",
       subtitle = "Top 20 drugs by total co-occurrence frequency",
       x = "Delivery System", y = "Drug") +
  theme_pd() +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y      = element_text(size = 10),
    strip.text       = element_text(face = "bold", size = 14),
    panel.border     = element_rect(colour = "black", fill = NA, linewidth = 1),
    panel.grid       = element_blank(),
    legend.position  = "bottom",
    legend.key.width = unit(2, "cm")
  ) -> p_heatmap_study

save_plot(p_heatmap_study, "10_heatmap_drug_delivery_by_studytype.png", 16, 11)
cat("    Figure 10 saved\n")

# ── Figure 11: LDA topic modeling ────────────────────────────────────────────

topic_greys <- c("1" = "grey15", "2" = "grey40", "3" = "grey60", "4" = "grey80")

lda_top_terms %>%
  mutate(
    topic_label = paste0("Topic ", topic),
    term        = reorder_within(term, beta, topic)
  ) %>%
  ggplot(aes(x = term, y = beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE, colour = "black", linewidth = 0.3, width = 0.78) +
  facet_wrap(~topic_label, scales = "free", ncol = 2) +
  scale_x_reordered() +
  scale_fill_manual(values = topic_greys) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  coord_flip() +
  labs(
    title    = "LDA Topic Model — Top Terms per Topic",
    subtitle = expression(paste(beta, " = probability of term within topic")),
    x        = NULL,
    y        = expression(paste("Term weight (", beta, ")"))
  ) +
  theme_pd() +
  theme(
    strip.text         = element_text(face = "bold", size = 15),
    axis.text.y        = element_text(size = 13),
    axis.text.x        = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.spacing      = unit(1.0, "lines")
  ) -> p_lda

save_plot(p_lda, "11_LDA_top_terms_plot.png", 14, 10)
cat("    Figure 11 saved\n")

# ── Figure 12: ABC hypotheses gt() table ─────────────────────────────────────

table_data_hyp <- top10_hypotheses %>%
  mutate(
    rank              = row_number(),
    drug_display      = fix_drug_caps(drug_clean),
    drug_label        = paste0(drug_display, "\n(", drug_class, ")"),
    delivery_label    = sapply(delivery, get_delivery_label),
    formulation_label = mapply(get_formulation_label,
                               formulation_term = formulation,
                               delivery_term    = delivery)
  ) %>%
  transmute(
    Rank                       = rank,
    `Drug (A)`                 = drug_label,
    `Delivery System (B)`      = delivery_label,
    `Formulation Type (C)`     = formulation_label,
    `Indirect Evidence\n(No. of supporting abstracts)` = total_support
  )

abc_table <- gt(table_data_hyp) %>%
  tab_header(
    title    = md("**ABC-Inferred Novel Drug Delivery Hypotheses**"),
    subtitle = md("Untested combinations inferred from indirect literature co-occurrence (Swanson ABC method)")
  ) %>%
  tab_spanner(
    label   = md("**Hypothesis Components**"),
    columns = c(`Drug (A)`, `Delivery System (B)`, `Formulation Type (C)`)
  ) %>%
  cols_label(
    Rank                       = md("**Rank**"),
    `Drug (A)`                 = md("**Drug (A)**"),
    `Delivery System (B)`      = md("**Delivery System (B)**"),
    `Formulation Type (C)`     = md("**Formulation Type (C)**"),
    `Indirect Evidence\n(No. of supporting abstracts)` =
      md("**Indirect Evidence**<br>(No. of supporting abstracts)")
  ) %>%
  cols_align(align = "center", columns = Rank) %>%
  cols_align(align = "left",
             columns = c(`Drug (A)`, `Delivery System (B)`, `Formulation Type (C)`)) %>%
  cols_align(align = "center",
             columns = `Indirect Evidence\n(No. of supporting abstracts)`) %>%
  cols_width(
    Rank                       ~ px(55),
    `Drug (A)`                 ~ px(195),
    `Delivery System (B)`      ~ px(235),
    `Formulation Type (C)`     ~ px(265),
    `Indirect Evidence\n(No. of supporting abstracts)` ~ px(110)
  ) %>%
  tab_style(style = cell_fill(color = "#F7F7F7"),
            locations = cells_body(rows = seq(1, 20, 2))) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels(everything())) %>%
  tab_style(
    style = list(cell_fill(color = "grey15"),
                 cell_text(color = "white", weight = "bold", size = px(14))),
    locations = cells_column_labels(
      `Indirect Evidence\n(No. of supporting abstracts)`)
  ) %>%
  tab_style(style = cell_text(size = px(15), weight = "bold"),
            locations = cells_body(
              columns = `Indirect Evidence\n(No. of supporting abstracts)`)) %>%
  tab_style(style = cell_text(size = px(13)),
            locations = cells_body(
              columns = c(`Drug (A)`, `Delivery System (B)`, `Formulation Type (C)`))) %>%
  tab_options(
    table.font.size                   = px(13),
    heading.title.font.size           = px(20),
    heading.subtitle.font.size        = px(13),
    column_labels.font.size           = px(13),
    table.border.top.color            = "black",
    table.border.top.width            = px(2),
    table.border.bottom.color         = "black",
    table.border.bottom.width         = px(2),
    column_labels.border.top.color    = "black",
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(2)
  )

gtsave(abc_table, file.path(OUTPUT_DIR, "12_ABC_Table_Top20_Hypotheses.html"))
gtsave(abc_table, file.path(OUTPUT_DIR, "12_ABC_Table_Top20_Hypotheses.png"))
cat("    Figure 12 (ABC table) saved\n")

# ── Figure 13: ABC evidence bar chart ────────────────────────────────────────

plot_data_hyp <- top10_hypotheses %>%
  mutate(
    rank         = row_number(),
    drug_display = fix_drug_caps(drug_clean),
    del_short    = sapply(delivery, function(d) {
      gsub("\\s*\\(.*\\)", "", get_delivery_label(d))
    }),
    form_short   = mapply(get_formulation_label,
                          formulation_term = formulation,
                          delivery_term    = delivery),
    hypothesis_label = paste0(rank, ". ", drug_display,
                              "\n    ", del_short, " + ", form_short)
  ) %>%
  select(rank, hypothesis_label, drug_delivery_papers, delivery_formulation_papers) %>%
  pivot_longer(
    cols      = c(drug_delivery_papers, delivery_formulation_papers),
    names_to  = "evidence_type",
    values_to = "papers"
  ) %>%
  mutate(
    evidence_type    = case_when(
      evidence_type == "drug_delivery_papers"         ~ "Drug\u2013Delivery (A\u2013B)",
      evidence_type == "delivery_formulation_papers"  ~ "Delivery\u2013Formulation (B\u2013C)"
    ),
    hypothesis_label = factor(hypothesis_label, levels = rev(unique(hypothesis_label)))
  )

p_hypotheses <- ggplot(plot_data_hyp,
                       aes(x = papers, y = hypothesis_label, fill = evidence_type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72,
           colour = "black", linewidth = 0.35) +
  geom_text(aes(label = papers), position = position_dodge(width = 0.8),
            hjust = -0.2, size = 4.2, fontface = "bold", colour = "black") +
  scale_fill_manual(
    values = c("Drug\u2013Delivery (A\u2013B)"        = "grey20",
               "Delivery\u2013Formulation (B\u2013C)" = "grey78"),
    name = "Evidence stream"
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title    = "Indirect Literature Evidence for ABC-Inferred Hypotheses",
    subtitle = "Drug\u2013Delivery (A\u2013B) and Delivery\u2013Formulation (B\u2013C) evidence per hypothesis",
    x = "Number of Supporting Abstracts", y = NULL
  ) +
  theme_pd() +
  theme(
    plot.title         = element_text(face = "bold", size = 17, hjust = 0.5),
    plot.subtitle      = element_text(size = 12, hjust = 0.5, colour = "grey30"),
    legend.position    = "bottom",
    legend.key.size    = unit(0.55, "cm"),
    legend.text        = element_text(size = 13),
    axis.title.x       = element_text(face = "bold", size = 14, margin = margin(t = 10)),
    axis.text.y        = element_text(size = 10.5, lineheight = 0.9),
    axis.text.x        = element_text(size = 12),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank()
  )

save_plot(p_hypotheses, "13_ABC_Evidence_Chart.png", width = 17, height = 11)
cat("    Figure 13 (ABC bar chart) saved\n")

# ── Figure 14: PRISMA flowchart ───────────────────────────────────────────────

retrieved_total    <- nrow(article_df)
unique_df          <- article_df %>% distinct(pmid, .keep_all = TRUE)
unique_records     <- nrow(unique_df)
clinical_count     <- sum(unique_df$study_type == "Clinical",  na.rm = TRUE)
invitro_count      <- sum(unique_df$study_type == "In vitro",  na.rm = TRUE)
invivo_count       <- sum(unique_df$study_type == "In vivo",   na.rm = TRUE)
duplicates_removed <- retrieved_total - unique_records
final_corpus       <- unique_records

flowchart <- DiagrammeR::grViz(sprintf("
digraph PRISMA {
  graph [layout = dot, rankdir = TB, bgcolor = \"white\", pad = 0.40,
         nodesep = 0.70, ranksep = 0.60, splines = curved]
  node  [shape = box, style = \"rounded,filled\", fontname = \"Helvetica\",
         fontsize = 14, margin = 0.24, penwidth = 1.6,
         color = \"black\", fillcolor = \"#F0F0F0\", fontcolor = \"black\"]
  edge  [color = \"black\", penwidth = 2.0, arrowsize = 0.9]

  n2 [label = \"Records retrieved from PubMed\\n(n = %d)\",
      width=4.0, height=0.95]
  n3 [label = \"Unique records after deduplication\\n(n = %d)\",
      width=4.0, height=0.95]
  n4 [label = \"Manual validation & classification\\nby study context (n = %d)\",
      width=4.0, height=1.0]

  ex2 [label = \"Duplicates removed\\n(n = %d)\",
       fillcolor=\"#DCDCDC\", color=\"black\", width=2.8, height=0.85, fontsize=12]

  node [fillcolor=\"#E8E8E8\", color=\"black\"]
  c1 [label = \"In vitro\\n(n = %d)\",  width=2.3, height=0.85]
  c2 [label = \"In vivo\\n(n = %d)\",   width=2.3, height=0.85]
  c3 [label = \"Clinical\\n(n = %d)\",  width=2.3, height=0.85]

  node [fillcolor=\"black\", color=\"black\", fontcolor=white, fontsize=15]
  final [label = \"FINAL ANALYSIS CORPUS\\n(n = %d)\", width=3.2, height=1.0]

  n2  -> n3
  n3  -> n4
  n2  -> ex2 [style=dashed, color=\"grey40\", penwidth=1.8, constraint=false]
  n4  -> c1
  n4  -> c2
  n4  -> c3
  { rank = same; c1; c2; c3 }
  c1  -> final
  c2  -> final
  c3  -> final
}
", retrieved_total, unique_records, unique_records, duplicates_removed,
   invitro_count, invivo_count, clinical_count, final_corpus))

flowchart %>%
  DiagrammeRsvg::export_svg() %>%
  charToRaw() %>%
  rsvg::rsvg_png(file.path(OUTPUT_DIR, "14_PRISMA_Clean.png"), width = 2800, height = 2100)

flowchart %>%
  DiagrammeRsvg::export_svg() %>%
  charToRaw() %>%
  rsvg::rsvg_pdf(file.path(OUTPUT_DIR, "14_PRISMA_Clean.pdf"))

cat("    Figure 14 (PRISMA) saved\n")
