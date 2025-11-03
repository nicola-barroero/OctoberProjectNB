#' @title Pipeline orchestration
#' @description Run all tasks, benchmarks, and render the HTML report.
#' @param data_dir Directory containing input CSV files (default "/data")
#' @param out_dir Output directory (default "/out")
#' @export
run_pipeline <- function(data_dir = "/data", out_dir = "/out") {
  
  # Capture user working directory at runtime
  user_wd <- getwd()
 
   # Resolve full paths (handles both absolute and relative input)
  if (!dir.exists(data_dir)) {
    data_dir <- file.path(user_wd, data_dir)
  }
  data_dir <- normalizePath(data_dir, winslash = "/", mustWork = TRUE)
  
  if (!dir.exists(out_dir)) {
    out_dir <- file.path(user_wd, out_dir)
    dir.create(out_dir, recursive = TRUE)
  }
  out_dir <- normalizePath(out_dir, winslash = "/", mustWork = FALSE)
  
  # Inform user
  message("Using data directory: ", data_dir)
  message("Using output directory: ", out_dir)
  
  # Load core datasets once
  counts_long <- load_bulk_counts_long(data_dir)
  counts_wide <- load_bulk_counts_wide(data_dir)
  meta        <- load_sample_metadata(data_dir)
  labs        <- load_clinical_labs(data_dir)
  refs        <- load_lab_reference_ranges(data_dir)
  vitals      <- load_vitals_time_series(data_dir)
  peaks       <- load_atac_peaks(data_dir)
  genes       <- load_gene_annotation(data_dir)
  variants    <- load_variants(data_dir)
  cohortA     <- load_cohortA_samples(data_dir)
  cohortB     <- load_cohortB_samples(data_dir)
  integ       <- load_integration_annotations(data_dir)
  celltypes   <- load_celltype_annotations(data_dir)
  
  results <- list()
  
  # Execute tasks sequentially
  results[["task01"]] <- task01(counts_long, meta)
  bm_task1 <- bench_task1_multi_engine(counts_long, meta, iterations = 5)
  data.table::fwrite(bm_task1, file.path(out_dir, "benchmark_task01.csv"))
  
  results[["task02"]] <- task02(counts_long)
  results[["task03"]] <- task03(counts_long, meta)
  results[["task04"]] <- task04(counts_long, meta)
  results[["task05"]] <- task05(labs, refs)
  results[["task06"]] <- task06(labs, vitals)
  results[["task07"]] <- task07(peaks)
  results[["task08"]] <- task08(counts_long, meta)
  results[["task09"]] <- task09(counts_wide, meta)
  results[["task10"]] <- task10(peaks, genes)
  results[["task11"]] <- task11(variants, genes)
  results[["task12"]] <- task12(counts_long, cohortA, cohortB)
  results[["final"]]  <- final_revision_task(integ, celltypes)
  
  # Write per-task example outputs (first few rows)
  for (nm in names(results)) {
    res <- results[[nm]]
    if (!is.null(res$dt_result)) {
      data.table::fwrite(utils::head(res$dt_result, 5),
                         file.path(out_dir, paste0(nm, "_dt_head.csv")))
    }
    if (!is.null(res$base_result)) {
      data.table::fwrite(utils::head(data.table::as.data.table(res$base_result), 5),
                         file.path(out_dir, paste0(nm, "_base_head.csv")))
    }
    if (!is.null(res$extra_outputs)) {
      for (eo in names(res$extra_outputs)) {
        data.table::fwrite(utils::head(res$extra_outputs[[eo]], 5),
                           file.path(out_dir, paste0(nm, "_", eo, "_head.csv")))
      }
    }
  }
  
  # Render report with correct path resolution
  render_report(data_dir = data_dir, out_dir = out_dir, user_wd = user_wd)
  
  invisible(list(results = results, benchmark = bm_task1))
}

#' @title Render the HTML report
#' @param data_dir Fully resolved data directory
#' @param out_dir Fully resolved output directory
#' @param user_wd Recorded working directory from run_pipeline()
#' @export
render_report <- function(data_dir = "/data", out_dir = "/out", user_wd = getwd()) {
  in_rmd <- system.file("report", "analysis.Rmd", package = "OctoberProjectNB")
  if (in_rmd == "") stop("analysis.Rmd not found in inst/report")
  
  # Ensure directories exist
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }
  
  # Render with correct parameters
  rmarkdown::render(
    input       = in_rmd,
    output_file = "analysis.html",
    output_dir  = out_dir,
    params      = list(
      data_dir = data_dir,
      out_dir  = out_dir
    ),
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  )
  
  message(" HTML report successfully saved to: ", file.path(out_dir, "analysis.html"))
}


