# =============================
# File: R/task11.R
# =============================

#' @title Task 11 (data.table) – SNP-to-gene mapping and HIGH-impact summaries
#' @description
#' (1) Convert variant positions to 1-bp intervals; (2) overlap to gene intervals;
#' (3) summarize HIGH-impact counts by gene and by sample; (4) list genes with HIGH-impact
#' variants present in every sample in the variant table.
#' @param variants Variant calls (sample_id, chr, pos, ref, alt, impact)
#' @param genes Gene annotation (chr, start, end, gene)
#' @return A list with dt_result = list(by_gene, by_sample, universal_high_genes)
#' @export
task11_dt <- function(variants, genes) {
  v <- data.table::copy(variants)
  g <- data.table::copy(genes)
  
  # Validate columns
  req_v <- c("sample_id", "chr", "pos", "impact")
  req_g <- c("chr", "start", "end", "gene")
  miss <- setdiff(c(req_v, req_g), c(names(v), names(g)))
  if (length(miss)) stop("Task11 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # 1) Convert to 1-bp intervals
  v[, `:=`(start = pos, end = pos)]
  
  # 2) Overlap variants (all impacts) to gene intervals
  data.table::setkey(v, chr, start, end)
  data.table::setkey(g, chr, start, end)
  ov <- data.table::foverlaps(v, g, nomatch = 0L)  # variants-to-genes
  
  # If no overlaps at all, return empties
  if (nrow(ov) == 0L) {
    return(list(dt_result = list(
      by_gene = data.table::data.table(),
      by_sample = data.table::data.table(),
      universal_high_genes = character()
    )))
  }
  
  # 3) Summaries restricted to HIGH impact
  ov_high <- ov[impact == "HIGH"]
  if (nrow(ov_high) == 0L) {
    warning("No HIGH-impact overlaps found.")
    return(list(dt_result = list(
      by_gene = data.table::data.table(),
      by_sample = data.table::data.table(),
      universal_high_genes = character()
    )))
  }
  
  high_gene_sample <- ov_high[, .(n_high = .N), by = .(gene,sample_id)]
  
  # 4) Genes with HIGH-impact variants in *every* sample in the variant table
  all_samples <- unique(v$sample_id)            
  gene_to_samples <- ov_high[, .(n_samples = uniqueN(sample_id)), by = gene]
  universal_high_genes <- gene_to_samples[n_samples == length(all_samples), gene]
  
  list(dt_result = list(
    high_gene_sample = high_gene_sample,
    universal_high_genes = universal_high_genes
  ))
}


