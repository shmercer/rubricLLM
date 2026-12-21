common_study_backend <- function(backend) {
  identity <- installed_backend_identity(backend)
  backend_identity_matches(identity, read_backend_pin(study_batch_backend_role)) ||
    backend_identity_matches(identity, read_backend_pin(managed_study_backend_role))
}

ordinary_decisions_handle <- function(run) identical(run[["decisions_reference_version"]], 1L)

unsealed_decisions_handle <- function(run) {
  if (grouped_decisions_handle(run)) return(FALSE)
  if (ordinary_decisions_handle(run) ||
      (isTRUE(grouped_decisions_route(run)) && !identical(run$provider, "mock"))) return(TRUE)
  if (!identical(run$provider, "mock") || !identical(run$endpoint, "synthetic") ||
      !run$mode %in% live_modes) return(FALSE)
  path <- file.path(run$store, "scoring.json")
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (!isTRUE(info$type == "file") || !isTRUE(info$size <= 16 * 1024^2)) return(FALSE)
  config <- tryCatch(jsonlite::parse_json(rawToChar(readBin(path, "raw", n = info$size))),
                     error = function(e) NULL, warning = function(w) NULL)
  is.list(config) && identical(config[["schema_version"]], 4L)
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

require_saved_decisions_seal <- function(run) {
  if (!result_sha256(run$source_manifest_sha256)) {
    stop(errorCondition(
      paste("The R receipt has no trusted original Decisions seal.",
            "Preserve this store for reconciliation.",
            "If the work is confirmed unsent, explicitly start a new run in a new directory."),
      class = "rubricllm_run_identity_error", run = run
    ))
  }
}
