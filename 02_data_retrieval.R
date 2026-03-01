################################################################################
# Data Retrieval Script
# Retrieve articles from PubMed using specified search queries
################################################################################

# PubMed search function

fetch_corpus <- function(search_term, max_results, label) {
  
  search_result <- tryCatch(
    rentrez::entrez_search(db = "pubmed", term = search_term, retmax = max_results),
    error = function(e) NULL
  )
  
  if (is.null(search_result) || length(search_result$ids) == 0) {
    return(tibble())
  }
  
  # Split into batches of 200 (PubMed limit)
  id_batches <- split(search_result$ids, ceiling(seq_along(search_result$ids) / 200))
  all_records <- list()
  
  for (i in 1:length(id_batches)) {
    batch <- id_batches[[i]]
    
    xml_data <- tryCatch(
      rentrez::entrez_fetch(db = "pubmed", id = batch, rettype = "xml", parsed = TRUE),
      error = function(e) NULL
    )
    
    if (is.null(xml_data)) next
    
    parsed_list <- tryCatch(
      xmlToList(xml_data),
      error = function(e) NULL
    )
    
    if (is.null(parsed_list)) next
    
    # Extract metadata from each article
    for (j in 1:length(parsed_list)) {
      record <- parsed_list[[j]]
      if (is.null(record$MedlineCitation)) next
      
      article <- record$MedlineCitation$Article
      
      title <- tryCatch(as.character(article$ArticleTitle), error = function(e) "")
      
      abstract <- tryCatch({
        abstract_text <- article$Abstract$AbstractText
        if (is.null(abstract_text)) "" else paste(unlist(abstract_text), collapse = " ")
      }, error = function(e) "")
      
      year <- tryCatch(
        as.integer(article$Journal$JournalIssue$PubDate$Year),
        error = function(e) NA_integer_
      )
      
      article_data <- tibble(
        pmid = as.character(record$MedlineCitation$PMID[[1]]),
        year = year,
        title = title,
        abstract = abstract,
        study_type = label
      )
      
      all_records[[length(all_records) + 1]] <- article_data
    }
  }
  
  if (length(all_records) == 0) return(tibble())
  
  combined_records <- bind_rows(all_records)
  combined_records <- combined_records %>%
    distinct(pmid, .keep_all = TRUE) %>%
    filter(!is.na(abstract), abstract != "")
  
  return(combined_records)
}

# Build search queries

year_range <- paste0(YEAR_MIN, ":", YEAR_MAX, "[DP]")

base_query <- paste(
  '(Parkinson Disease[MeSH] OR parkinson*[tiab])',
  'AND ("drug delivery"[tiab] OR nanoparticle*[tiab] OR liposome*[tiab] OR formulation[tiab])'
)

query_invitro <- paste(
  base_query,
  'AND ("in vitro"[tiab] OR cell culture[tiab])',
  year_range
)

query_invivo <- paste(
  base_query,
  'AND ("in vivo"[tiab] OR rat[tiab] OR mouse[tiab])',
  year_range
)

query_clinical <- paste(
  base_query,
  'AND ("clinical trial"[pt] OR phase[tiab])',
  year_range
)

# Retrieve or load data

if (RUN_SEARCH) {
  
  cat("  Searching PubMed...\n")
  
  df_invitro <- fetch_corpus(query_invitro, MAX_ARTICLES, "In vitro")
  cat("    In vitro:", nrow(df_invitro), "articles\n")
  
  df_invivo <- fetch_corpus(query_invivo, MAX_ARTICLES, "In vivo")
  cat("    In vivo:", nrow(df_invivo), "articles\n")
  
  df_clinical <- fetch_corpus(query_clinical, MAX_ARTICLES, "Clinical")
  cat("    Clinical:", nrow(df_clinical), "articles\n")
  
  article_df <- bind_rows(df_invitro, df_invivo, df_clinical)
  article_df <- article_df %>% filter(!is.na(year))
  article_df <- article_df %>% mutate(doc_id = paste0("doc", row_number()))
  
  saveRDS(article_df, file.path(OUTPUT_DIR, "article_df_clean.rds"))
  cat("  Retrieved", nrow(article_df), "unique articles\n")
  
} else {
  article_df <- readRDS(file.path(OUTPUT_DIR, "article_df_clean.rds"))
  cat("  Loaded", nrow(article_df), "articles from cache\n")
}
