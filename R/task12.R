# =============================
# File: R/task12.R
# =============================

#' @title Task 12 (data.table) – Combine cohorts and summarize top-variable genes
#' @description
#' Safely merges two cohort metadata tables, aligns columns, orders by cohort/condition/sample,
#' joins to long-format counts, and computes per-cohort per-condition mean counts of the
#' top 100 most variable genes.
#'
#' @param cohortA data.table for cohort A (sample metadata)
#' @param cohortB data.table for cohort B (sample metadata)
#' @param counts_long Long-format count table with columns gene, sample_id, count
#' @return A list with dt_result containing merged_meta, and gene_summary
#' @export
task12_dt <- function(cohortA, cohortB, counts_long) {
  A <- data.table::copy(cohortA)
  B <- data.table::copy(cohortB)
  counts <- data.table::copy(counts_long)
  
  # Column checks
  req_c <- c("sample_id", "condition", "cohort")
  req_n <- c("gene", "sample_id", "count")
  miss <- setdiff(c(req_c, req_n), c(names(A), names(B), names(counts)))
  if (length(miss)) stop("Task12 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Combine cohorts safely (align columns)
  combined_meta <- data.table::rbindlist(list(A, B), use.names = TRUE, fill = TRUE)
  
  # Verify structure alignment
  if (!all(c("sample_id", "condition", "cohort") %in% names(combined_meta))) {
    stop("Task12 DT: combined metadata missing required identifiers.")
  }
  
  # Order by cohort, condition, sample_id
  data.table::setorder(combined_meta, cohort, condition, sample_id)
  
  # Join back to counts
  merged <- counts[combined_meta, on = "sample_id", nomatch = 0L]
  
  # Check join success
  if (nrow(merged) == 0L) {
    warning("No overlap between counts and combined metadata.")
    return(list(dt_result = list(
      merged_meta = combined_meta,
      gene_summary = data.table::data.table()
    )))
  }
  
  # Compute per-gene variance across samples
  gene_var <- merged[, .(variance = stats::var(count, na.rm = TRUE)), by = gene]
  
  # Select top 100 most variable genes
  top_genes <- gene_var[order(-variance)][1:100, gene]
  
  # Restrict merged table to those genes
  filtered <- merged[gene %in% top_genes]
  
  # Compute per-cohort, per-condition mean counts
  gene_summary <- filtered[, .(
    mean_count = mean(count, nga.rm = TRUE)
  ), by = .(gene, cohort, condition)]
  
  data.table::setorder(gene_summary, cohort, condition, -mean_count)
  
  list(dt_result = list(
    merged_meta = combined_meta,
    gene_summary = gene_summary
  ))
}
