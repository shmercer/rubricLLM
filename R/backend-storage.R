scoring_storage_size <- function(bytes) {
  if (bytes >= 1e9) return(sprintf("%.2f GB", bytes / 1e9))
  if (bytes >= 1e6) return(sprintf("%.2f MB", bytes / 1e6))
  sprintf("%.0f bytes", bytes)
}

scoring_storage_advisory <- function(estimate) {
  if (is.list(estimate) && identical(estimate$storage_estimate_version, 1L) &&
      isTRUE(estimate$forecast_shortage) && result_count(estimate$available_bytes) &&
      result_count(estimate$estimated_peak_additional_bytes)) {
    message(sprintf(
      paste("Estimated peak additional storage is %s with %s available.",
            "Free space before collection or publication if needed."),
      scoring_storage_size(estimate$estimated_peak_additional_bytes),
      scoring_storage_size(estimate$available_bytes)
    ))
  }
}
