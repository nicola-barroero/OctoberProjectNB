# =============================
# File: R/task13.R
# =============================

#' @title Task 13 (data.table) – Integrate cluster, cell type, and tissue origin metadata
#' @description
#' Merges integration cluster assignments with cell-type and tissue annotations, summarizes
#' counts and normalized proportions by integration cluster and tissue type, and produces
#' outputs ready for downstream plotting.
#'
#' @param integration data.table from annotated_GSM3516673_normal_annotated_GSM3516672_tumor_SeuratIntegration.csv
#'   (columns: cell, integration_cluster)
#' @param nt_clustering data.table from nt_combined_clustering.output.csv
#'   (columns: cell, cell_type, sample_type where sample_type = "N" or "T")
#' @return A list with:
#'   \itemize{
#'     \item combined_table: merged cell-level metadata
#'     \item counts_per_cluster: counts of each cell type per cluster
#'     \item summary_table: per-cluster summaries stratified by tissue type
#'     \item normalized_proportions: % composition of cell types per cluster and tissue type
#'   }
#' @export
task13_dt <- function(integ, celltypes) {
  # Copy data to avoid by-reference modification
  integ <- data.table::copy(integ)
  nt    <- data.table::copy(celltypes)
  
  # Check required columns
  req_integ <- c("cell", "integration_cluster")
  req_nt    <- c("cell", "cell_type", "sample_type")
  miss <- setdiff(c(req_integ, req_nt), c(names(integ), names(nt)))
  if (length(miss)) stop("Task13 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Harmonize cell IDs before joining
  integ[, cell := gsub("_X_", "", cell, fixed = TRUE)]
  nt[, cell := gsub("_X_", "", cell, fixed = TRUE)]
  integ[, cell := gsub("_$", "", cell)]  # remove trailing underscores if any
  nt[, cell := gsub("_$", "", cell)]
  
  # Now merge safely
  merged <- nt[integ, on = "cell", nomatch = 0L]
  
  # Merge integration + cell type/tissue info
  merged <- nt[integ, on = "cell", nomatch = 0L]
  if (nrow(merged) == 0L)
    stop("Task13 DT: no overlapping cell IDs between integration and clustering tables.")
  
  # Convert sample_type to readable form
  merged[, tissue := fifelse(sample_type == "N", "Normal", 
                             fifelse(sample_type == "T", "Tumor", NA_character_))]
  
  # (1) Combined file (cell-level)
  combined_table <- merged[, .(cell, integration_cluster, cell_type, tissue)]
  
  # (2) Counts per cluster & cell type
  counts_per_cluster <- combined_table[, .N, by = .(integration_cluster, cell_type)]
  data.table::setnames(counts_per_cluster, "N", "cell_count")
  
  # (3) Summary table: association with tissue origin
  summary_table <- combined_table[, .N, by = .(integration_cluster, cell_type, tissue)]
  data.table::setnames(summary_table, "N", "count")
  
  # (4) Normalized proportions (% composition)
  normalized_proportions <- summary_table[
    , .(percent = 100 * count / sum(count)), 
    by = .(integration_cluster, tissue)
  ]
  normalized_proportions[, percent := round(percent, 2)]
  
  # (5) Visualization (cluster × tissue × cell type)
  p <- ggplot2::ggplot(summary_table, ggplot2::aes(
    x = integration_cluster,
    y = count,
    fill = cell_type
  )) +
    ggplot2::geom_bar(stat = "identity", position = "stack") +
    ggplot2::facet_wrap(~tissue, ncol = 1) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
      legend.position = "right"
    ) +
    ggplot2::labs(
      title = "Cell type distribution by integration cluster and tissue",
      x = "Integration cluster",
      y = "Cell count",
      fill = "Cell type"
    )
  
  # Return everything in a clean, ordered structure
  data.table::setorder(combined_table, integration_cluster, cell_type, tissue)
  data.table::setorder(counts_per_cluster, integration_cluster, -cell_count)
  data.table::setorder(summary_table, integration_cluster, tissue, -count)
  data.table::setorder(normalized_proportions, integration_cluster, tissue, -percent)
  
  list(dt_result = list(
    combined_table = combined_table,
    counts_per_cluster = counts_per_cluster,
    summary_table = summary_table,
    normalized_proportions = normalized_proportions,
    plot = p
  ))
}





