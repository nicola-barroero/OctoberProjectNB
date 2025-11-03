# =============================
# File: R/task06.R
# =============================

#' @title Task 6 (data.table) – Nearest-time matching of vitals to lab draws
#' @description
#' For each lab record, attach the nearest HR and SBP readings using
#' a rolling join on (patient_id, time), compute time lags in minutes,
#' and summarize CRP correlations by patient.
#' @param labs Clinical lab measurements (patient_id, time, lab, value)
#' @param vitals Vital sign measurements (patient_id, time, vital, value)
#' @return A list with dt_result containing merged_labs and correlation_summary.
#' @export
task06_dt <- function(labs, vitals) {
  l <- data.table::copy(labs)
  v <- data.table::copy(vitals)
  
  # Validate columns
  req_l <- c("patient_id", "time", "lab", "value")
  req_v <- c("patient_id", "time", "vital", "value")
  miss <- setdiff(c(req_l, req_v), c(names(l), names(v)))
  if (length(miss)) stop("Task6 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Check for the existence of redundant column and remove it if found
  if ("time_iso" %in% names(l)) {
    # Remove the column by setting its value to NULL using assignment by reference (:=)
    l[, time_iso := NULL]
  }
  
  # Ensure POSIXct time
  l[, time := as.POSIXct(time)]
  v[, time := as.POSIXct(time)]
  
  # Separate HR and SBP vitals
  hr  <- v[vital == "HR",  .(patient_id, time, HR = value)]
  sbp <- v[vital == "SBP", .(patient_id, time, SBP = value)]
  
  # Keep HR and SBP timestamps
  hr[, HRtime := time]
  sbp[, SBPtime := time]
  
  # Set keys for rolling join
  data.table::setkey(l, patient_id, time)
  data.table::setkey(hr, patient_id, time)
  data.table::setkey(sbp, patient_id, time)
  
  # Rolling joins within patient
  l_hr  <- hr[l, roll = "nearest"]
  l_sbp <- sbp[l, roll = "nearest"]
  
  # Merge HR and SBP back into lab table
  merged <- data.table::copy(l)
  merged[, `:=`(
    HR  = l_hr$HR,
    HR_lag_min  = abs(as.numeric(difftime(time, l_hr$HRtime, units = "mins"))),
    SBP = l_sbp$SBP,
    SBP_lag_min = abs(as.numeric(difftime(time, l_sbp$SBPtime, units = "mins")))
  )]
  
  # Compute CRP correlations by patient
  crp <- merged[lab == "CRP"]
  corr_summary <- crp[, .(
    cor_CRP_HR  = if (.N > 2) cor(value, HR,  use = "complete.obs") else NA_real_,
    cor_CRP_SBP = if (.N > 2) cor(value, SBP, use = "complete.obs") else NA_real_,
    n_obs = .N
  ), by = patient_id]
  
  list(dt_result = list(merged_labs = merged, correlations = corr_summary))
}


