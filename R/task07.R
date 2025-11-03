# =============================
# File: R/task07.R
# =============================

#' @title Task 7 (data.table) – Slice genomic peaks by coordinate and rank by score
#' @description
#' Extract peaks on chr2 within the 2–4 Mb region and return the top 50 by score.
#' @param peaks ATAC-seq peaks table with columns chr, start, end, peak_id, score
#' @return A list with dt_result (top 50 peaks in chr2:2–4Mb)
#' @export
task07_dt <- function(peaks) {
  x <- data.table::copy(peaks)
  
  # Column validation
  req <- c("chr", "start", "end", "peak_id", "score")
  miss <- setdiff(req, names(x))
  if (length(miss)) stop("Task7 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Filter chr2 peaks within coordinate range 2–4 Mb
  sliced <- x[chr == "chr2" & start >= 2e6 & start <= 4e6]
  
  # Order by score descending
  data.table::setorder(sliced, -score)
  
  # Take top 50
  top50 <- head(sliced, 50)
  
  list(dt_result = top50)
}


#' @title Task 7 (base R) – Slice genomic peaks and rank by score
#' @description
#' Base R equivalent using subset() and order().
#' @param peaks ATAC-seq peaks table
#' @return A list with dt_result (top 50 peaks)
#' @export
task07_base <- function(peaks) {
  x <- as.data.frame(peaks, stringsAsFactors = FALSE)
  
  # Filter chr2 and coordinate range
  sliced <- subset(x, chr == "chr2" & start >= 2e6 & start <= 4e6)
  
  # Sort descending by score
  sliced <- sliced[order(-sliced$score), ]
  
  # Take top 50
  top50 <- head(sliced, 50)
  
  list(dt_result = data.table::as.data.table(top50))
}
