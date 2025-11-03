# =============================
# File: R/task09.R
# =============================

#' @title Task 9 (data.table) – Wide → Long → Wide reshaping for downstream plotting
#' @description
#' Converts a wide gene-by-sample count matrix to long format,
#' adds per-sample totals, then reshapes back to a wide table
#' summarizing mean counts per gene (for downstream visualization).
#' @param counts_wide Wide-format count matrix (columns: gene, S01...Sn)
#' @return A list with dt_result containing both long and wide summary tables.
#' @export
task09_dt <- function(counts_wide) {
  x <- data.table::copy(counts_wide)
  
  # --- Validate input
  if (!"gene" %in% names(x)) {
    stop("Task9 DT: 'counts_wide' must include a 'gene' column.")
  }
  
  # --- 1. Melt to long format (gene, sample_id, count)
  long <- data.table::melt(
    x,
    id.vars = "gene",
    variable.name = "sample_id",
    value.name = "count"
  )
  
  # --- 2. Compute per-sample totals
  sample_totals <- long[, .(sample_total = sum(count, na.rm = TRUE)), by = sample_id]
  long <- long[sample_totals, on = "sample_id"]
  
  # --- 3. Compute mean count per gene across all samples and cast back to wide
  wide_means <- long[, .(mean_count = mean(count, na.rm = TRUE)), by = gene]
  
  list(dt_result = list(long_format = long, wide_means = wide_means))
}



#' @title Task 9 (base R) – Wide → Long → Wide reshaping for downstream plotting
#' @description
#' Base R equivalent using reshape() and aggregate(), producing identical outputs.
#' @param counts_wide Wide-format count matrix (columns: gene, S01...Sn)
#' @return A list with dt_result containing both long and wide summary tables.
#' @export
task09_base <- function(counts_wide) {
  x <- as.data.frame(counts_wide, stringsAsFactors = FALSE)
  
  if (!"gene" %in% names(x)) {
    stop("Task9 base: 'counts_wide' must include a 'gene' column.")
  }
  
  # --- 1. Melt to long format
  long <- reshape(
    x,
    varying = names(x)[-1],
    v.names = "count",
    timevar = "sample_id",
    times = names(x)[-1],
    direction = "long"
  )
  rownames(long) <- NULL
  
  # --- 2. Compute per-sample totals
  totals <- aggregate(count ~ sample_id, data = long, sum)
  names(totals)[2] <- "sample_total"
  long <- merge(long, totals, by = "sample_id", all.x = TRUE)
  
  # --- 3. Compute mean per gene
  wide_means <- aggregate(count ~ gene, data = long, mean)
  names(wide_means)[2] <- "mean_count"
  
  list(dt_result = list(
    long_format = data.table::as.data.table(long),
    wide_means  = data.table::as.data.table(wide_means)
  ))
}
