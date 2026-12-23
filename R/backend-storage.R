scoring_storage_advisory <- function(estimate) {
  if (is.list(estimate) && identical(estimate$storage_estimate_version, 1L) &&
      isTRUE(estimate$forecast_shortage) && result_count(estimate$available_bytes) &&
      result_count(estimate$estimated_peak_additional_bytes)) {
    message(sprintf(
      paste("Estimated peak additional storage is %.0f bytes with %.0f bytes available.",
            "Free space before collection or publication if needed."),
      estimate$estimated_peak_additional_bytes, estimate$available_bytes
    ))
  }
}
