#' @title Load input CSVs from a directory
#' @name loaders
NULL

#' @rdname loaders
#' @export
load_bulk_counts_long <- function(data_dir = "/data") {
  path <- join_path(data_dir, "bulk_counts_long.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("gene","sample_id","count"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_bulk_counts_wide <- function(data_dir = "/data") {
  path <- join_path(data_dir, "bulk_counts_wide.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("gene"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_sample_metadata <- function(data_dir = "/data") {
  path <- join_path(data_dir, "sample_metadata.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("sample_id","condition","batch","patient_id","timepoint"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_clinical_labs <- function(data_dir = "/data") {
  path <- join_path(data_dir, "clinical_labs.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("patient_id","time_iso","lab","value"))
  data.table::setDT(DT)
  DT[, time := as_utc(time_iso)][]
}

#' @rdname loaders
#' @export
load_lab_reference_ranges <- function(data_dir = "/data") {
  path <- join_path(data_dir, "lab_reference_ranges.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("lab","sex","lower","upper"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_vitals_time_series <- function(data_dir = "/data") {
  path <- join_path(data_dir, "vitals_time_series.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("patient_id","time_iso","vital","value"))
  data.table::setDT(DT)
  DT[, time := as_utc(time_iso)][]
}

#' @rdname loaders
#' @export
load_atac_peaks <- function(data_dir = "/data") {
  path <- join_path(data_dir, "atac_peaks.bed.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("chr","start","end","peak_id","score"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_gene_annotation <- function(data_dir = "/data") {
  path <- join_path(data_dir, "gene_annotation.bed.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("chr","start","end","gene"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_variants <- function(data_dir = "/data") {
  path <- join_path(data_dir, "variants.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("sample_id","chr","pos","ref","alt","impact"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_cohortA_samples <- function(data_dir = "/data") {
  path <- join_path(data_dir, "cohortA_samples.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("sample_id","condition","batch","patient_id","timepoint","cohort"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_cohortB_samples <- function(data_dir = "/data") {
  path <- join_path(data_dir, "cohortB_samples.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("sample_id","condition","batch","patient_id","timepoint","cohort"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_integration_annotations <- function(data_dir = "/data") {
  path <- join_path(data_dir, "annotated_GSM3516673_normal_annotated_GSM3516672_tumor_SeuratIntegration.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("cell","integration_cluster"))
  data.table::setDT(DT)
  DT
}

#' @rdname loaders
#' @export
load_celltype_annotations <- function(data_dir = "/data") {
  path <- join_path(data_dir, "nt_combined_clustering.output.csv")
  DT <- safe_fread(path)
  ensure_cols(DT, c("cell","cell_type","sample_type"))
  data.table::setDT(DT)
  DT
}