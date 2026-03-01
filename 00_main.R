################################################################################
# Parkinson's Disease Drug Delivery Text Mining Project
# Main Execution Script — LOCKED / REPRODUCIBLE VERSION
#
# HOW THIS WORKS:
#   First run  (you, now):  RUN_SEARCH <- TRUE
#     → Fetches from PubMed, saves article_df_clean.rds + a SHA-256 checksum.
#
#   All future runs (reviewers / readers):  RUN_SEARCH <- FALSE
#     → Loads the frozen .rds file, verifies its checksum matches, then runs
#       the full pipeline deterministically.  No internet required.
#
# TO PUBLISH:
#   1. Run once with RUN_SEARCH <- TRUE to generate the frozen data file.
#   2. Flip RUN_SEARCH to FALSE and commit/share:
#        - 00_main.R  (this file)
#        - article_df_clean.rds   (frozen corpus, ~few MB)
#        - article_df_checksum.txt (SHA-256 hash for integrity check)
#        - all other .R scripts
#   3. Readers run 00_main.R — they get identical results every time.
################################################################################

# ── Configuration ─────────────────────────────────────────────────────────────

OUTPUT_DIR <- "C:/Rprojects/parkinsons_textmining/Outputs"
SAFE_TMP   <- "C:/Rprojects/_r_tmp"

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SAFE_TMP,   recursive = TRUE, showWarnings = FALSE)
Sys.setenv(TMPDIR = SAFE_TMP, TEMP = SAFE_TMP, TMP = SAFE_TMP)

# ── LOCK SETTINGS ─────────────────────────────────────────────────────────────
# Set RUN_SEARCH <- FALSE before publishing so readers use the frozen dataset.

RUN_SEARCH   <- FALSE   # TRUE = live PubMed query | FALSE = load frozen data
MAX_ARTICLES <- 800
YEAR_MIN     <- 1995
YEAR_MAX     <- 2025

# Global random seed — ensures LDA + any other stochastic steps are identical
GLOBAL_SEED  <- 123
set.seed(GLOBAL_SEED)

# ── Checksum helpers ──────────────────────────────────────────────────────────

checksum_path <- file.path(OUTPUT_DIR, "article_df_checksum.txt")
rds_path      <- file.path(OUTPUT_DIR, "article_df_clean.rds")

compute_checksum <- function(filepath) {
  # digest package gives SHA-256 of file bytes (not R object hash)
  if (!requireNamespace("digest", quietly = TRUE)) install.packages("digest")
  digest::digest(file = filepath, algo = "sha256")
}

save_checksum <- function(filepath) {
  hash <- compute_checksum(filepath)
  writeLines(hash, checksum_path)
  cat("  Checksum saved:", hash, "\n")
  return(hash)
}

verify_checksum <- function(filepath) {
  if (!file.exists(checksum_path)) {
    warning("  No checksum file found — cannot verify data integrity.\n")
    return(invisible(FALSE))
  }
  expected <- readLines(checksum_path, warn = FALSE)
  actual   <- compute_checksum(filepath)
  if (identical(expected, actual)) {
    cat("  Data integrity check PASSED (SHA-256 match)\n")
    return(invisible(TRUE))
  } else {
    stop(paste0(
      "\n  DATA INTEGRITY CHECK FAILED\n",
      "  Expected: ", expected, "\n",
      "  Got:      ", actual,   "\n",
      "  The .rds file has been modified or replaced since the checksum was saved.\n",
      "  Results may not match the published analysis.\n"
    ))
  }
}

# ── Execute pipeline ──────────────────────────────────────────────────────────

cat("================================================================================\n")
cat("PARKINSON'S TEXT MINING PIPELINE\n")
cat("================================================================================\n\n")

cat("[1/8] Loading packages and setup...\n")
source("01_setup_REFINED.R")

cat("[2/8] Retrieving data from PubMed...\n")
source("02_data_retrieval.R")

# After data retrieval: save or verify checksum
if (RUN_SEARCH) {
  cat("  Saving frozen dataset and checksum for reproducibility...\n")
  save_checksum(rds_path)
  cat("  NOTE: Set RUN_SEARCH <- FALSE before publishing.\n")
} else {
  cat("  Verifying frozen dataset integrity...\n")
  verify_checksum(rds_path)
}

cat("[3/8] Cleaning and preprocessing data...\n")
source("03_data_cleaning.R")

cat("[4/8] Performing frequency analysis...\n")
source("04_frequency_analysis_UPDATED.R")

cat("[5/8] Running advanced analyses (LDA + ABC)...\n")
set.seed(GLOBAL_SEED)   # re-set before LDA to guarantee identical topics
source("05_advanced_analysis_UPDATED.R")

cat("[6/8] Creating visualizations...\n")
source("06_visualizations_UPDATED_REVERTED.R")

cat("[7/8] Running sensitivity analyses...\n")
set.seed(GLOBAL_SEED)   # re-set before 20-seed LDA stability loop
source("08_sensitivity_analyses.R")

cat("[8/8] Exporting results...\n")
source("07_export_results.R")

# ── Write session info for full reproducibility record ────────────────────────

cat("\n  Writing session info...\n")
sink(file.path(OUTPUT_DIR, "session_info.txt"))
cat("Analysis run:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n")
print(sessionInfo())
sink()

cat("\n================================================================================\n")
cat("PIPELINE COMPLETE\n")
cat("================================================================================\n")
cat("Output directory:", OUTPUT_DIR, "\n")
cat("\nFiles needed to reproduce this analysis:\n")
cat("  - All .R scripts\n")
cat("  - article_df_clean.rds  (frozen corpus)\n")
cat("  - article_df_checksum.txt  (integrity verification)\n")
cat("  - session_info.txt  (exact package versions used)\n")
