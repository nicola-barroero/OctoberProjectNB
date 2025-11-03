# =============================
# File: R/task01.R
# =============================

#' @title Task 1 (data.table) – Filter, summarize, and group bulk counts
#' @description Computes mean and median count per gene for treated samples
#'              and per-condition mean counts using data.table.
#' @param counts_long Long-format count matrix (data.table)
#' @param meta Sample metadata (data.table)
#' @return A list with:
#' \itemize{
#'   \item dt_result: data.table with mean/median counts for treated GENE_00 genes
#'   \item extra_outputs: list containing per-condition summaries
#' }
#' @export
task01_dt <- function(counts_long, meta) {
  # Copy to preserve immutability
  x <- data.table::copy(counts_long)
  m <- data.table::copy(meta)
  data.table::setkey(m, sample_id)
  
  # Join metadata into counts
  x <- x[m, on = "sample_id"]
  
  # Filter and summarize: treated samples, genes starting with "GENE_00"
  part1 <- x[
    condition == "treated" & grepl("^GENE_00", gene),
    .(mean = mean(count), median = stats::median(count)),
    by = gene
  ]
  
  # Per-condition mean expression
  per_cond <- x[
    grepl("^GENE_00", gene),
    .(mean_count = mean(count)),
    by = .(gene, condition)
  ]
  
  return(list(
    dt_result     = part1,
    extra_outputs = list(per_condition = per_cond)
  ))
}


#' @title Task 1 (base R) – Filter, summarize, and group bulk counts
#' @description Computes mean and median count per gene for treated samples
#'              and per-condition mean counts using base R.
#' @param counts_long Long-format count matrix (data.frame)
#' @param meta Sample metadata (data.frame)
#' @return A list with:
#' \itemize{
#'   \item dt_result: data.table with mean/median counts for treated GENE_00 genes
#'   \item extra_outputs: list containing per-condition summaries
#' }
#' @export
task01_base <- function(counts_long, meta) {
  # Merge counts and metadata
  x <- merge(as.data.frame(counts_long),
             as.data.frame(meta),
             by = "sample_id", all.x = TRUE)
  
  # Filter for treated & GENE_00 genes
  part1_df <- subset(x, condition == "treated" & grepl("^GENE_00", gene))
  
  # If there are no valid rows, return empty tables
  if (nrow(part1_df) == 0) {
    empty_dt <- data.table::data.table(gene = character(),
                                       mean = numeric(),
                                       median = numeric())
    return(list(dt_result = empty_dt, extra_outputs = list()))
  }
  
  # Aggregate mean/median per gene
  ag <- aggregate(part1_df$count,
                  by = list(gene = part1_df$gene),
                  FUN = function(v) c(mean = mean(v), median = stats::median(v)))
  
  # Convert the matrix-like aggregate output to proper columns
  part1 <- data.table::data.table(
    gene   = ag$gene,
    mean   = ag$x[,1],
    median = ag$x[,2]
  )
  
  # Per-condition mean counts
  per_cond_df <- aggregate(x$count,
                           by = list(gene = x$gene, condition = x$condition),
                           FUN = mean)
  data.table::setDT(per_cond_df)
  data.table::setnames(per_cond_df, "x", "mean_count")
  
  return(list(
    dt_result     = part1,
    extra_outputs = list(per_condition = per_cond_df)
  ))
}

