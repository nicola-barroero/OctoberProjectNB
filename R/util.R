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

