# 🧠 Parkinson's Disease Drug Delivery — Text Mining Pipeline

**Author:** Hassan Bashe omar  
**Date:** 01 March 2026  
**Contact:** [Hassanbasheomar@gmail.com](mailto:Hassanbasheomar@gmail.com)

---

## Overview

This repository contains a fully reproducible text mining pipeline that analyses the Parkinson's disease drug delivery literature retrieved from PubMed. The pipeline covers corpus retrieval, tokenisation, frequency analysis, LDA topic modelling, ABC hypothesis generation, and sensitivity analyses — producing 14 publication-ready figures and a suite of CSV exports.

A **frozen dataset** (`article_df_clean.rds`, 925 articles) is included so that all results can be reproduced exactly without a live PubMed query.

---

## Repository Structure

```
/
├── 00_main.R                              # Master script — run this only
├── 01_setup_REFINED.R                     # Packages, theme, helper functions
├── 02_data_retrieval.R                    # PubMed fetch OR frozen data loader
├── 03_data_cleaning.R                     # Tokenisation and categorisation
├── 04_frequency_analysis_UPDATED.R        # Term frequency calculations
├── 05_advanced_analysis_UPDATED.R         # LDA topic model + ABC hypotheses
├── 06_visualizations_UPDATED_REVERTED.R   # All 14 figures
├── 07_export_results.R                    # CSV exports
├── 08_sensitivity_analyses.R             # Four robustness checks
├── README.md                              # This file
└── data/
    ├── article_df_clean.rds               # Frozen corpus (925 articles)
    ├── article_df_checksum.txt            # SHA-256 hash for integrity check
    └── session_info.txt                   # R version + exact package versions
```

---

## Quick Start

### 1. Install R and dependencies

Requires **R ≥ 4.2.0**. Install all required packages by running:

```r
install.packages(c(
  "rentrez", "XML", "dplyr", "tidyr", "stringr", "forcats", "purrr",
  "tibble", "ggplot2", "scales", "tidytext", "ggalluvial", "igraph",
  "ggraph", "RColorBrewer", "textmineR", "topicmodels", "ggrepel",
  "gt", "DiagrammeR", "DiagrammeRsvg", "rsvg", "digest", "gridExtra"
))
```

### 2. Configure the output path

Open `00_main.R` and set `OUTPUT_DIR` to a folder on your machine:

```r
OUTPUT_DIR <- "C:/my_folder/outputs"   # Windows
# OUTPUT_DIR <- "~/outputs"            # Mac / Linux
```

### 3. Run the pipeline

```r
source("00_main.R")
```

All 14 figures and CSV exports will appear in your `OUTPUT_DIR`. The full run takes approximately 2–5 minutes on a modern laptop.

---

## Reproducibility

### How the lock mechanism works

| Setting | Behaviour |
|---------|-----------|
| `RUN_SEARCH <- FALSE` *(default for readers)* | Loads the frozen `.rds` corpus, verifies its SHA-256 checksum, and runs the full pipeline deterministically. No internet required. |
| `RUN_SEARCH <- TRUE` *(original author only)* | Queries PubMed live — results will differ as new papers are published. Overwrites the frozen dataset and saves a new checksum. |

`set.seed(123)` is applied globally and re-applied before every stochastic step (LDA, sensitivity seed loop) to guarantee identical outputs across machines.

### Verifying your results

After running, open `analysis_summary_statistics.csv` in your output folder. Key values should match:

| Metric | Expected value |
|--------|----------------|
| Total articles | 925 |
| In vitro studies | *(see paper)* |
| In vivo studies | *(see paper)* |
| Clinical studies | *(see paper)* |
| LDA topics | 4 |
| Untested ABC hypotheses | *(see paper)* |

If the integrity check fails, the `.rds` file has been modified — re-download the original from this repository.

---

## Pipeline Steps

| Step | Script | Description |
|------|--------|-------------|
| 1 | `01_setup_REFINED.R` | Loads packages; defines `theme_pd()`, colour palettes, and helper functions (`normalize_term`, `assign_category`, `get_drug_class`, etc.) |
| 2 | `02_data_retrieval.R` | Fetches In vitro / In vivo / Clinical articles from PubMed, or loads the frozen corpus |
| 3 | `03_data_cleaning.R` | Tokenises title + abstract, removes stop words, normalises terms, assigns drug/delivery/formulation categories |
| 4 | `04_frequency_analysis_UPDATED.R` | Computes term frequencies, publication trends, temporal evolution, and drug × delivery co-occurrence matrices |
| 5 | `05_advanced_analysis_UPDATED.R` | Fits a 4-topic LDA model; runs the Swanson ABC hypothesis generator to identify untested drug–delivery–formulation combinations |
| 6 | `06_visualizations_UPDATED_REVERTED.R` | Produces all 14 publication-ready figures (see list below) |
| 7 | `07_export_results.R` | Exports all results to CSV |
| 8 | `08_sensitivity_analyses.R` | Four robustness checks (review exclusion, normalisation, LDA stability, co-occurrence thresholds) |

---

## Output Figures

| Figure | File | Description |
|--------|------|-------------|
| 1 | `01_publications_by_study_type.png` | Publications over time by study type |
| 2 | `02_top_terms_drug_by_studytype.png` | Top 9 drug terms per study type |
| 3 | `03_top_terms_delivery_by_studytype.png` | Top 9 delivery terms per study type |
| 4 | `04_top_terms_formulation_by_studytype.png` | Top 9 formulation terms per study type |
| 5 | `05_term_evolution_drug.png` | Temporal trends for top 8 drug terms |
| 6 | `06_term_evolution_delivery.png` | Temporal trends for top 8 delivery terms |
| 7 | `07_term_evolution_formulation.png` | Temporal trends for top 8 formulation terms |
| 8 | `08_translational_gap.png` | Translational gap bubble chart |
| 9 | `09_heatmap_drug_delivery_global.png` | Global drug × delivery co-occurrence heatmap (top 20 drugs) |
| 10 | `10_heatmap_drug_delivery_by_studytype.png` | Drug × delivery heatmap faceted by study type |
| 11 | `11_LDA_top_terms_plot.png` | LDA topic model — top terms per topic |
| 12 | `12_ABC_Table_Top20_Hypotheses.png` | ABC-inferred novel hypothesis table |
| 13 | `13_ABC_Evidence_Chart.png` | Indirect evidence bar chart for ABC hypotheses |
| 14 | `14_PRISMA_Clean.png` | PRISMA flowchart |

---

## Sensitivity Analyses

| Analysis | Output files | Description |
|----------|-------------|-------------|
| SA1 — Review exclusion | `SA1_trends_no_reviews.*` | Recomputes publication trends after removing review-type articles identified by title keyword matching |
| SA2 — Normalisation | `SA2_normalised_mentions.*` | Delivery term mentions normalised per 1,000 PD publications/year to control for overall volume growth |
| SA3 — LDA stability | `SA3_lda_jaccard_stability.*` | Pairwise Jaccard overlap of top-10 LDA terms across 20 random seeds; mean ≥ 0.6 considered stable |
| SA4 — Co-occurrence thresholds | `SA4_hub_persistence.*` | Top drug–delivery pairs at co-occurrence thresholds ≥3, ≥5, and ≥10 |

---

## Original Retrieval Conditions

| Parameter | Value |
|-----------|-------|
| Database | PubMed (via `rentrez`) |
| Year range | 1995–2025 |
| Max articles per query | 800 |
| Study types retrieved | In vitro, In vivo, Clinical |
| Global random seed | 123 |
| R version | 4.5.2 (2025-10-31) |
| Platform | Windows 11 x64 |
| Analysis date | 2026-02-10 |

Full package version details are in `data/session_info.txt`.

---

## Notes for GitHub Hosting

> **Large file warning:** `.rds` files over 50 MB require [Git LFS](https://git-lfs.github.com/). If `article_df_clean.rds` exceeds this limit, either enable Git LFS or host the data file on [OSF](https://osf.io/) or [Zenodo](https://zenodo.org/) and update the path in `02_data_retrieval.R` accordingly.

---

## License

This code is shared for academic reproducibility purposes. If you use or adapt this pipeline, please cite the original publication and acknowledge the author.

---

*For questions or issues, please open a GitHub Issue or contact [Hassanbasheomar@gmail.com](mailto:Hassanbasheomar@gmail.com).*
