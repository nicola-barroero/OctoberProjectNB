# =============================
# File: R/task08.R
# =============================

#' @title Task 8 (data.table) – Multi-statistic summaries and conditional filtering
#' @description
#' Computes per-condition summary stats (mean, median, Q1, Q3) for each gene,
#' then filters genes where treated mean ≥ 2 × control mean.
#' @param counts_long Long-format count table (gene, sample_id, count)
#' @param meta Sample metadata (sample_id, condition)
#' @return A list with dt_result (filtered per-condition summary)
#' @export
task08_dt <- function(counts_long, meta) {
  x <- data.table::copy(counts_long)
  m <- data.table::copy(meta)
  
  # Check required columns
  req_x <- c("gene", "sample_id", "count")
  req_m <- c("sample_id", "condition")
  miss <- setdiff(c(req_x, req_m), c(names(x), names(m)))
  if (length(miss)) stop("Task8 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Join metadata by sample_id
  data.table::setkey(m, sample_id)
  x <- x[m, on = "sample_id"]
  
  # Compute multi-stat summaries per gene × condition
  stats <- x[, .(
    mean   = mean(count, na.rm = TRUE),
    median = stats::median(count, na.rm = TRUE),
    Q1     = stats::quantile(count, 0.25, na.rm = TRUE),
    Q3     = stats::quantile(count, 0.75, na.rm = TRUE)
  ), by = .(gene, condition)]
  
  # Reshape wide to compare treated vs control means
  wide_means <- data.table::dcast(stats, gene ~ condition, value.var = "mean")
  
  # Filter: treated mean ≥ 2 × control mean
  keep_genes <- wide_means[treated >= 2 * control, gene]
  
  # Return summaries only for retained genes
  stats <- stats[gene %in% keep_genes]
  
  data.table::setorder(stats, -mean)
  list(dt_result = stats)
}


#' @title Task 8 (base R) – Multi-statistic summaries and conditional filtering
#' @description
#' Base R equivalent using aggregate() and reshape().
#' @param counts_long Long-format count table
#' @param meta Sample metadata
#' @return A list with dt_result (filtered per-condition summary)
#' @export
task08_base <- function(counts_long, meta) {
  x <- merge(
    as.data.frame(counts_long, stringsAsFactors = FALSE),
    as.data.frame(meta, stringsAsFactors = FALSE),
    by = "sample_id",
    all.x = TRUE
  )
  
  # Compute multi-stat summaries per gene × condition
  stat_fun <- function(v) {
    c(
      mean   = mean(v, na.rm = TRUE),
      median = stats::median(v, na.rm = TRUE),
      Q1     = stats::quantile(v, 0.25, na.rm = TRUE),
      Q3     = stats::quantile(v, 0.75, na.rm = TRUE)
    )
  }
  
  stats_df <- aggregate(
    x$count,
    by = list(gene = x$gene, condition = x$condition),
    FUN = stat_fun
  )
  
  # Expand the nested vector column into proper columns
  stats_df_expanded <- data.frame(
    gene      = stats_df$gene,
    condition = stats_df$condition,
    mean = stats_df$x[,1]
  )
  
  # Wide reshape to compare means
  wide <- reshape(
    stats_df_expanded[, c("gene", "condition", "mean")],
    idvar = "gene",
    timevar = "condition",
    direction = "wide"
  )
  names(wide) <- sub("^mean\\.", "", names(wide))
  
  # Filter: treated mean ≥ 2 × control mean
  keep <- subset(wide, treated >= 2 * control)$gene
  
  filtered <- subset(stats_df_expanded, gene %in% keep)
  filtered <- filtered[order(-filtered$mean), ]
  
  list(dt_result = data.table::as.data.table(filtered))
}








