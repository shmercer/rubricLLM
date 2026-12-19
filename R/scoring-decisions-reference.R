common_study_backend <- function(backend) {
  backend_identity_matches(installed_backend_identity(backend), read_backend_pin(study_batch_backend_role))
}

ordinary_decisions_handle <- function(run) identical(run[["decisions_reference_version"]], 1L)

ordinary_decisions_id <- function() {
  id <- new_scoring_run_id()
  paste0(substr(id, 1L, 12L), "4", substr(id, 14L, 16L), "8", substr(id, 18L, 32L))
}

ordinary_decisions_store_identity <- function(store) {
  info <- fs::file_info(store, follow = FALSE, fail = FALSE)
  birth <- as.numeric(info$birth_time)
  if (!isTRUE(info$type == "directory") || !isTRUE(info$inode > 0) ||
      !isTRUE(birth > 0) || !is.finite(info$device_id)) return(NULL)
  list(device = sprintf("%.0f", info$device_id), inode = sprintf("%.0f", info$inode),
       birth = sprintf("%.6f", birth))
}

ordinary_decisions_location_error <- function() {
  stop(errorCondition(
    "The original Decisions directory identity has changed or cannot be verified. Use the original store if available.",
    class = c("rubricllm_run_location_mismatch", "rubricllm_run_storage_error")
  ))
}

validate_decisions_saved_reference <- function(status, run, continuation) {
  reference <- status$data[["saved_run"]]
  if (!result_has_fields(reference, c("reference_version", "run_id", "store",
                                      "source_manifest_sha256", "mode", "continuation")) ||
      !identical(reference$reference_version, 1L) ||
      !identical(reference$run_id, run$run_id) ||
      !live_store_matches(reference, run) ||
      !identical(reference$mode, run$mode) ||
      !identical(reference$continuation, continuation) ||
      !result_sha256(reference$source_manifest_sha256) ||
      (!is.null(run$source_manifest_sha256) &&
       !identical(reference$source_manifest_sha256, run$source_manifest_sha256))) {
    grouped_decisions_identity_error(run)
  }
  reference
}
