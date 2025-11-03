# =============================
# File: R/task02.R
# =============================

#' @title Task 2 (data.table) – Add log2 and QC-style flags
#' @description
#' Adds a log2(count + 1) column and a gene-wise "high" flag
#' based on whether count exceeds the gene-specific median.
#' @param counts_long Long-format count table with columns gene, sample_id, count.
#' @return A list with one element: dt_result (data.table)
#' @export
task02_dt <- function(counts_long) {
  x <- data.table::copy(counts_long)
  req <- c("gene", "sample_id", "count")
  miss <- setdiff(req, names(x))
  if (length(miss)) stop("Task2 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Add transformed column
  x[, log2_count := log2(count + 1)]
  
  # Gene-wise flag using group >100
  x[, high := count > 100, by = gene]
  
  # Gene-wise flag using group median
  x[, high := count > median(count), by = gene]
  
  data.table::setorder(x, gene, sample_id)
  list(dt_result = x)
}



#' @title Task 2 (base R) – Add log2 and QC-style flags
#' @description
#' Adds a log2(count + 1) column and a gene-wise "high" flag
#' based on whether count exceeds the gene-specific median.
#' @param counts_long Long-format count table (data.frame or data.table)
#' @return A list with one element: dt_result (data.table)
#' @export
task02_base <- function(counts_long) {
  x <- as.data.frame(counts_long, stringsAsFactors = FALSE)
  req <- c("gene", "sample_id", "count")
  miss <- setdiff(req, names(x))
  if (length(miss)) stop("Task2 base: missing columns: ", paste(miss, collapse = ", "))
  
  # Add log2 transformed counts
  x$log2_count <- log2(x$count + 1)
  
  # Gene-wise flag using group >100
  x$high <- x$count > 100
  
  # Compute gene-specific medians
  gene_medians <- tapply(x$count, x$gene, median, na.rm = TRUE)
  
  # Gene-wise flag using group median
  x$high <- x$count > gene_medians[x$gene]
  x$high <- as.logical(x$high)
  
  x_dt <- data.table::as.data.table(x)
  data.table::setorder(x_dt, gene, sample_id)
  
  list(dt_result = x_dt)
}
