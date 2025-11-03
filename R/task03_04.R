# =============================
# File: R/task03_04.R
# =============================

#' @title Task 3–4 (data.table) – Join, index, and summarize with repeated benchmark
#' @description
#' Combines Tasks 3 and 4: joins metadata,
#' computes per-patient totals and top 10 genes per condition.
#' @param counts_long Long-format count table (gene, sample_id, count)
#' @param meta Sample metadata (must contain sample_id, condition)
#' @return A list with dt_result (list of totals + top genes)
#' @export
task03_04_dt <- function(counts_long, meta) {
  x <- data.table::copy(counts_long)
  m <- data.table::copy(meta)
  
  # Check required columns
  req_x <- c("gene", "sample_id", "count")
  req_m <- c("sample_id", "condition","patient_id")
  miss <- setdiff(c(req_x, req_m), c(names(x), names(m)))
  if (length(miss)) stop("Task3–4 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Join metadata
  data.table::setkey(m, sample_id)
  x <- x[m, on = "sample_id"]
  
  # Per-patient total counts
  totals <- x[, .(total_count = sum(count, na.rm = TRUE)), by = .(patient_id, condition)]
  
  # Top 10 genes by average count within each condition
  gene_avg <- x[, .(avg_count = mean(count, na.rm = TRUE)), by = .(gene, condition)]
  top10 <- gene_avg[order(condition, -avg_count), .SD[1:10], by = condition]
  
  result <- list( per_patient_totals = totals, top10_genes = top10)
  
  list(dt_result = result)
}


#' @title Task 3–4 (base R) – Join, totals, and top genes (explicit aggregate form)
#' @description
#' Base R version using explicit aggregate() calls with full argument syntax.
#' @param counts_long Long-format count table
#' @param meta Sample metadata
#' @return A list with dt_result (list of totals + top genes)
#' @export
task03_04_base <- function(counts_long, meta) {
  x <- merge(
    as.data.frame(counts_long, stringsAsFactors = FALSE),
    as.data.frame(meta, stringsAsFactors = FALSE),
    by = "sample_id",
    all.x = TRUE
  )
  
  if (!all(c("gene", "condition", "count", "patient_id") %in% names(x))) {
    stop("Task3–4 base: missing required columns.")
  }
  
  # Per-patient total counts
  totals_df <- aggregate(
    x$count,
    by = list(patient_id = x$patient_id, condition = x$condition),
    FUN = function(v) sum(v, na.rm = TRUE)
  )
  names(totals_df)[names(totals_df) == "x"] <- "total_count"
  
  
  # Per-gene average counts per condition
  gene_avg_df <- aggregate(
    x$count,
    by = list(gene = x$gene, condition = x$condition),
    FUN = function(v) mean(v, na.rm = TRUE)
  )
  names(gene_avg_df)[names(gene_avg_df) == "x"] <- "avg_count"

  # Sort and extract top 10 per condition
  gene_avg_df <- gene_avg_df[order(gene_avg_df$condition, -gene_avg_df$avg_count), ]
  top10_df <- do.call(
    rbind,
    lapply(split(gene_avg_df, gene_avg_df$condition), function(df) head(df, 10))
  )
  rownames(top10_df) <- NULL
  top10_df <- top10_df[, c("condition", "gene", "avg_count")]
  
  result <- list(
    per_patient_totals = data.table::as.data.table(totals_df),
    top10_genes = data.table::as.data.table(top10_df)
  )
  
  list(dt_result = result)
}


