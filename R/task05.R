# =============================
# File: R/task05.R
# =============================

#' @title Task 5 (data.table) – Classify labs vs reference intervals and summarize abnormalities
#' @description
#' Non-equi join between lab results and reference intervals to flag
#' values as "normal" or "out_of_range". Summarizes abnormal rates by
#' patient and by lab.
#' @param labs Clinical lab table (patient_id, lab, value)
#' @param refs Reference ranges (lab, lower, upper)
#' @return A list with dt_result containing by_patient and by_lab summaries.
#' @export
task05_dt <- function(labs, refs) {
  l <- data.table::copy(labs)
  r <- data.table::copy(refs)
  
  # Basic column validation
  req_l <- c("patient_id", "lab", "value")
  req_r <- c("lab", "lower", "upper","sex")
  miss <- setdiff(c(req_l, req_r), c(names(l), names(r)))
  if (length(miss)) stop("Task5 DT: missing columns: ", paste(miss, collapse = ", "))
  
  # Non-equi join: match rows where value is within [lower, upper]
  r <- subset(r, sex == "F")
  data.table::setkey(r, lab)
  l[, status := "out_of_range"]
  l[r, on = .(lab, value >= lower, value <= upper), status := "normal"]
  
  # Summaries
  by_patient <- l[, .(
    total_labs = .N,
    abnormal = sum(status == "out_of_range"),
    abnormal_rate = round(mean(status == "out_of_range"), 3)
  ), by = patient_id]
  
  by_lab <- l[, .(
    total_tests = .N,
    abnormal_count = sum(status == "out_of_range"),
    abnormal_rate = round(mean(status == "out_of_range"), 3)
  ), by = lab]
  
  list(dt_result = list(by_patient = by_patient, by_lab = by_lab))
}


#' @title Task 5 (base R) – Classify labs vs reference intervals (vectorized)
#' @description
#' Base R equivalent of Task 5 using merge() and logical conditions.
#' @param labs Clinical lab table (patient_id, lab, value)
#' @param refs Reference ranges (lab, lower, upper)
#' @return A list with dt_result containing by_patient and by_lab summaries.
#' @export
task05_base <- function(labs, refs) {
  l <- labs
  r <- refs
  
  req_l <- c("patient_id", "lab", "value")
  req_r <- c("lab", "lower", "upper","sex")
  miss <- setdiff(c(req_l, req_r), c(names(l), names(r)))
  if (length(miss)) stop("Task5 DT: missing columns: ", paste(miss, collapse = ", "))
  
  r <- r[sex == "F"]
  l <- merge(
    as.data.frame(l, stringsAsFactors = FALSE),
    as.data.frame(r, stringsAsFactors = FALSE),
    by = "lab",
    all.x = TRUE
  )
  
  # Classification
  l$status <- ifelse(l$value >= l$lower & l$value <= l$upper, "normal", "out_of_range")
  
  # Summarize by patient
  by_patient <- aggregate(
    l$status == "out_of_range",
    by = list(patient_id = l$patient_id),
    FUN = function(v) c(total = length(v), abnormal = sum(v), rate = mean(v))
  )
  by_patient <- data.frame(
    patient_id = by_patient$patient_id,
    total_labs = by_patient$x[,1],
    abnormal = by_patient$x[,2],
    abnormal_rate = round(by_patient$x[,3], 3
  ))
  
  # Summarize by lab
  by_lab <- aggregate(
    l$status == "out_of_range",
    by = list(lab = l$lab),
    FUN = function(v) c(total = length(v), abnormal = sum(v), rate = mean(v))
  )
  by_lab <- data.frame(
    lab = by_lab$lab,
    total_tests = by_lab$x[,1],
    abnormal_count = by_lab$x[,2],
    abnormal_rate = round(by_lab$x[,3], 3)
  )
  
  list(dt_result = list(
    by_patient = data.table::as.data.table(by_patient),
    by_lab = data.table::as.data.table(by_lab)
  ))
}
