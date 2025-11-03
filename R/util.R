# =============================
# File: R/util.R
# =============================
#' @title Internal utilities
#' @keywords internal
#' @name util
NULL

#' Join a path inside the data directory
#' @keywords internal
join_path <- function(data_dir, file) {
  file.path(normalizePath(data_dir, mustWork = FALSE), file)
}

#' fread with safety checks
#' @keywords internal
safe_fread <- function(path, ...) {
  if (!file.exists(path)) stop(sprintf("File not found: %s", path))
  data.table::fread(path, ...)
}

#' Ensure required columns exist
#' @keywords internal
ensure_cols <- function(DT, cols) {
  miss <- setdiff(cols, names(DT))
  if (length(miss)) stop(sprintf("Missing required columns: %s", paste(miss, collapse=",")))
  invisible(TRUE)
}

#' Convert ISO time column to POSIXct (UTC)
#' @keywords internal
as_utc <- function(x) as.POSIXct(x, tz = "UTC")

#' Pretty head for printing
#' @keywords internal
phead <- function(x, n = 5) {
  if (inherits(x, "data.table")) return(utils::head(x, n))
  utils::head(x, n)
}

#' Safe quantiles
#' @keywords internal
q1 <- function(x) stats::quantile(x, 0.25, na.rm = TRUE, type = 7)
#' @keywords internal
q3 <- function(x) stats::quantile(x, 0.75, na.rm = TRUE, type = 7)