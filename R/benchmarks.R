# =============================
# File: R/benchmarks.R
# =============================

#' @title Benchmark two or more engines for a given task
#' @description Dynamically calls taskNN_dt(), taskNN_base(), etc., benchmarking
#'              them using bench::mark() with automatic argument resolution.
#' @param task_id String, e.g. "task01"
#' @param engines Character vector of engines to benchmark (default: c("dt","base"))
#' @param data_env Named list or environment containing all data objects
#' @param iterations Number of benchmark iterations
#' @return data.table with task, engine, median_time_ms, memory_mb, gc_count
#' @export
benchmark_task_engines <- function(task_id,
                                   engines = c("dt", "base"),
                                   data_env,
                                   iterations = 5) {
  results <- list()
  
  for (engine in engines) {
    fn_name <- paste0(task_id, "_", engine)
    
    if (!exists(fn_name, envir = asNamespace("OctoberProjectNB"))) {
      warning("Function not found: ", fn_name)
      next
    }
    
    fn <- get(fn_name, asNamespace("OctoberProjectNB"))
    needed <- names(formals(fn))
    
    # Match arguments from data_env
    args <- data_env[intersect(needed, names(data_env))]
    
    message("Benchmarking ", fn_name, " (", iterations, " iterations)")
    bm <- bench::mark(
      do.call(fn, args),
      iterations = iterations,
      check = FALSE
    )
    
    results[[engine]] <- bench_to_dt(bm, task_id, engine)
  }
  
  out <- data.table::rbindlist(results, use.names = TRUE, fill = TRUE)
  return(out)
}



#' @title Benchmark helpers
#' @keywords internal
#' @name benchmarks
NULL

bench_to_dt <- function(bm, task_name, engine) {
  # Extract and coerce metrics
  median_ns <- as.double(unlist(bm$median))
  mem_bytes <- as.double(unlist(bm$mem_alloc))
  
  # Convert and round to 2 decimals
  df_out <- data.frame(
    task           = task_name,
    engine         = engine,
    median_time_ns = round(median_ns, 3),     
    memory_mb      = round(mem_bytes / (1024^2), 2), # bytes → MB
    stringsAsFactors = FALSE
  )
  
  data.table::as.data.table(df_out)
}

