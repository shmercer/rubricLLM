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

scoring_storage_guidance <- function(failure) {
  if (!is.list(failure) || !result_string(failure$phase) ||
      !result_string(failure$location)) return(NULL)
  available <- if (result_count(failure$available_bytes)) {
    sprintf(" %s available.", scoring_storage_size(failure$available_bytes))
  } else ""
  paste0("Storage stopped while ", failure$phase, " at ", failure$location, ".",
         available, " Free space and continue with the original saved run.")
}

scoring_storage_identity_guidance <- function(identity) {
  if (!live_object(identity) || !setequal(names(identity), c("schema_version", "code")) ||
      !identical(identity$schema_version, 1L) || !result_string(identity$code)) return(NULL)
  lead <- switch(identity$code,
    original_storage_unavailable = "Original managed storage is unavailable or its identity could not be read.",
    original_storage_legacy_binding = "The older APFS binding could not verify the original managed storage.",
    original_storage_changed = "The original managed storage or its authority files could not be verified.",
    original_executor_lock_changed = "The original managed executor lock could not be verified.")
  if (!is.null(lead)) paste(lead, "Keep the saved run. Reopen from its original storage or seek recovery assistance.")
}

scoring_storage_identity_response <- function(response, status, invalid) {
  if (!"storage_identity" %in% names(response$data)) return(NULL)
  hint <- scoring_storage_identity_guidance(response$data[["storage_identity"]])
  if (!identical(status, 1L) || !identical(response$status, "error") ||
      !identical(response$error$category, "execution") ||
      !identical(response$error$retryable, FALSE) || !is.null(response$run_status) ||
      !live_object(response$artifacts) || length(response$artifacts) ||
      !identical(names(response$data), "storage_identity") || is.null(hint)) invalid()
  hint
}
