# =============================
# File: R/task10.R
# =============================

#' @title Task 10 (data.table) – ATAC peak to gene-body mapping and overlap quantification
#' @description
#' Intersects ATAC-seq peaks with annotated gene bodies to count overlaps
#' and compute total overlap lengths (in base pairs). Returns top 20 genes
#' by total overlapping length.
#' @param peaks ATAC peak table (chr, start, end, peak_id, score)
#' @param genes Gene annotation table (chr, start, end, gene)
#' @return A list with dt_result containing peak–gene overlaps and top genes by overlap length.
#' @export
task10_dt <- function(peaks, genes) {
  p <- data.table::copy(peaks)
  g <- data.table::copy(genes)
  
  # --- Validate input columns
  req_p <- c("chr", "start", "end", "peak_id")
  req_g <- c("chr", "start", "end", "gene")
  miss <- setdiff(c(req_p, req_g), c(names(p), names(g)))
  if (length(miss)) stop("Task10 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # --- 1. Set keys for interval join
  data.table::setkey(p, chr, start, end)
  data.table::setkey(g, chr, start, end)
  
  # --- 2. Non-equi overlap join: find peaks overlapping gene bodies
  overlaps <- foverlaps(p, g, by.x = c("chr", "start", "end"),
                        by.y = c("chr", "start", "end"), nomatch = 0L)
  
  # --- 3. Compute overlap length per peak–gene pair
  overlaps[, overlap_bp := pmin(end, i.end) - pmax(start, i.start) + 1L]
  overlaps <- overlaps[overlap_bp > 1]
  
  # --- 4. Summarize: total overlap length per gene and number of peaks per gene
  gene_summary <- overlaps[, .(
    n_peaks = uniqueN(peak_id),
    total_overlap_bp = sum(overlap_bp, na.rm = TRUE)
  ), by = gene]
  
  # --- 5. Return top 20 genes by total overlap length
  top_genes <- gene_summary[order(-total_overlap_bp)][1:20]
  
  list(dt_result = list(overlaps = overlaps, top_genes = top_genes))
}



#' @title Task 10 (base R) – ATAC peak to gene-body mapping (interval overlap)
#' @description
#' Base R version using nested loops and logical filtering to find peak–gene overlaps.
#' This implementation is slower and non-scalable but conceptually equivalent.
#' @param peaks ATAC peak table (chr, start, end, peak_id, score)
#' @param genes Gene annotation table (chr, start, end, gene)
#' @return A list with dt_result containing peak–gene overlaps and top genes by overlap length.
#' @export
task10_base <- function(peaks, genes) {
  p <- as.data.frame(peaks, stringsAsFactors = FALSE)
  g <- as.data.frame(genes, stringsAsFactors = FALSE)
  
  # --- Validate inputs
  req_p <- c("chr", "start", "end", "peak_id")
  req_g <- c("chr", "start", "end", "gene")
  miss <- setdiff(c(req_p, req_g), c(names(p), names(g)))
  if (length(miss)) stop("Task10 base: missing columns: ", paste(miss, collapse = ", "))
  
  # --- 1. Filter to common chromosomes
  common_chr <- intersect(unique(p$chr), unique(g$chr))
  p <- p[p$chr %in% common_chr, ]
  g <- g[g$chr %in% common_chr, ]
  
  # --- 2. Brute-force overlap detection
  overlaps <- do.call(rbind, lapply(split(p, p$chr), function(pc) {
    gc <- g[g$chr == unique(pc$chr), ]
    matches <- which(
      outer(pc$start, gc$end, "<=") &
        outer(pc$end,   gc$start, ">=")
    )
    if (length(matches) == 0L) return(NULL)
    idx_p <- ((matches - 1) %% nrow(pc)) + 1
    idx_g <- ((matches - 1) %/% nrow(pc)) + 1
    data.frame(
      chr = pc$chr[idx_p],
      peak_id = pc$peak_id[idx_p],
      gene = gc$gene[idx_g],
      overlap_bp = pmin(pc$end[idx_p], gc$end[idx_g]) - 
        pmax(pc$start[idx_p], gc$start[idx_g]) + 1L,
      stringsAsFactors = FALSE
    )
  }))
  
  # --- 3. Summarize
  gene_summary <- aggregate(overlap_bp ~ gene, data = overlaps, 
                            FUN = function(v) c(n_peaks = length(v), total = sum(v)))
  gene_summary <- data.frame(
    gene = gene_summary$gene,
    n_peaks = gene_summary$overlap_bp[, "n_peaks"],
    total_overlap_bp = gene_summary$overlap_bp[, "total"]
  )
  
  top_genes <- gene_summary[order(-gene_summary$total_overlap_bp), ][1:20, ]
  
  list(dt_result = list(
    overlaps = data.table::as.data.table(overlaps),
    top_genes = data.table::as.data.table(top_genes)
  ))
}
