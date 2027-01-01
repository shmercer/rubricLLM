managed_study_backend_role <- "managed_study_backend"
current_managed_backend_role <- "managed_project_storage_candidate"
batch_controls_project_backend_role <- "managed_project_storage_batch_controls"
managed_study_backend_roles <- c(current_managed_backend_role, batch_controls_project_backend_role,
                                 "managed_project_storage_s2_predecessor", "managed_project_storage_a4",
                                 "managed_project_storage_d2",
                                 "managed_project_storage_study_frozen", "managed_project_storage_study_composed",
                                 "managed_project_storage_study_rehearsal",
                                 "managed_project_storage_d2_rehearsal",
                                 "managed_project_storage_d2_predecessor",
                                 "managed_project_storage_4f40452", "managed_project_storage_4d03baa",
                                 "managed_project_storage_a3",
                                 "managed_project_storage_preceding",
                                 "managed_project_storage_reviewed",
                                 "managed_study_backend_h_release", "managed_study_backend_h_release_preview", "managed_study_backend_h", "managed_study_backend_h_c17e829",
                                 "managed_study_backend_h_36989eb",
                                 "managed_study_backend_g3",
                                 managed_study_backend_role,
                                 "managed_study_backend_g4",
                                 "managed_study_backend_g2",
                                 "managed_study_backend_g2_padded_qualification",
                                 "managed_study_backend_g2_qualification",
                                 "managed_study_backend_g2_original",
                                 "managed_study_backend_package_f",
                                 "managed_study_backend_package_e")

managed_backend_pin <- function(identity) {
  for (role in managed_study_backend_roles) {
    pin <- read_backend_pin(role)
    if (backend_identity_matches(identity, pin)) return(pin)
  }
  NULL
}

managed_saved_cut_payload <- function(payload) {
  roles <- c(current_managed_backend_role, batch_controls_project_backend_role,
                                 "managed_project_storage_s2_predecessor", "managed_project_storage_a4",
                                 "managed_project_storage_d2",
                                 "managed_project_storage_study_frozen", "managed_project_storage_study_composed",
                                 "managed_project_storage_study_rehearsal",
                                 "managed_project_storage_d2_rehearsal",
                                 "managed_project_storage_d2_predecessor",
                                 "managed_project_storage_4f40452", "managed_project_storage_4d03baa",
             "managed_project_storage_a3", "managed_project_storage_preceding",
             "managed_project_storage_reviewed", "managed_study_backend_h_release")
  any(vapply(roles, function(role) identical(payload, read_backend_pin(role)$package_payload_sha256), logical(1)))
}

managed_backend_error <- function(detail) {
  stop(errorCondition(detail, class = "rubricllm_managed_backend_unavailable"))
}

verify_managed_backend <- function(backend, pin = NULL, deadline = NULL) {
  reply <- run_backend_information(
    backend$executable, c("installed-identity", "--managed", "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 30, max_output_bytes = 4096L, deadline = deadline
  )
  report <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL)
  identity <- report$data
  pin <- pin %||% managed_backend_pin(identity)
  platform <- switch(unname(Sys.info()[["sysname"]]), Linux = "linux", Darwin = "darwin",
                     Windows = "win32", "unsupported")
  runtime <- pin$runtimes[[platform]]
  exact <- !is.null(runtime) &&
    identical(identity$managed_installation_version, pin$managed_installation_version) &&
    identical(identity$managed_runtime_profile_id, runtime$profile_id) &&
    identical(identity$runtime_archive_sha256, runtime$archive_sha256)
  compatible <- identical(pin$managed_runtime_contract_version, 1L) &&
    identical(identity$managed_installation_version, 2L) &&
    identical(identity$managed_runtime_contract_version, 1L) &&
    result_sha256(identity$managed_runtime_profile_id) &&
    "runtime_archive_sha256" %in% names(identity) &&
    is.null(identity$runtime_archive_sha256) &&
    all(vapply(identity[c("runtime_architecture", "runtime_python_version",
                          "runtime_sqlite_version", "runtime_filesystem")],
               function(value) result_string(value) && nzchar(value), logical(1)))
  if (!identical(reply$status, 0L) || !identical(report$schema_version, 1L) ||
      !identical(report$command, "installed-identity") || !identical(report$status, "ok") ||
      !is.null(report$error) || !is.null(report$run_id) || !is.null(report$run_status) ||
      !live_object(report$artifacts) || length(report$artifacts) ||
      is.null(pin) || !backend_identity_matches(identity, pin) ||
      platform == "unsupported" || !identical(identity$runtime_platform, platform) ||
      !(exact || compatible)) {
    managed_backend_error(paste(
      "Select the reviewed JudgmentLLM installation with a supported Python and local filesystem.",
      "Use the supported fallback installation described in the setup guide if needed."
    ))
  }
  identity
}

managed_backend_for_run <- function(backend, identity = installed_backend_identity(backend, deadline),
                                    deadline = NULL) {
  pin <- managed_backend_pin(identity)
  if (!is.null(pin)) {
    verify_managed_backend(backend, pin, deadline)
  }
}

initialize_managed_scoring_store <- function(backend, store, deadline = NULL) {
  reply <- run_backend_process(backend$executable, c("runs", "init", "--store", store, "--json"),
                               env = backend_process_env(), timeout = 30, max_output_bytes = 4096L,
                               deadline = deadline)
  report <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL)
  if (identical(reply$status, 2L) &&
      result_has_fields(report, c("schema_version", "command", "status", "run_id",
                                  "run_status", "artifacts", "data", "error")) &&
      identical(report$schema_version, 1L) && identical(report$command, "runs") &&
      identical(report$status, "error") && is.null(report$run_id) && is.null(report$run_status) &&
      live_object(report$artifacts) && !length(report$artifacts) &&
      live_object(report$data) && !length(report$data) &&
      result_has_fields(report$error, c("category", "message", "retryable")) &&
      identical(report$error$category, "unsupported_capability") &&
      identical(report$error$retryable, FALSE) &&
      result_string(report$error$message) && nzchar(report$error$message)) {
    stop(errorCondition(report$error$message,
      class = c("rubricllm_managed_storage_unsupported", "rubricllm_managed_backend_unavailable"),
      command = "runs init", exit_status = reply$status, category = report$error$category,
      retryable = report$error$retryable, store = store))
  }
  if (!is.list(report) || !identical(reply$status, 0L) || !identical(report$schema_version, 1L) ||
      !identical(report$command, "runs") || !identical(report$status, "ok") ||
      !is.null(report$error) || !is.null(report$run_id) || !is.null(report$run_status) ||
      !identical(report$data$storage_report_version, 1L)) {
    managed_backend_error("JudgmentLLM could not initialize the new managed scoring directory.")
  }
}


sync_managed_scoring_receipts <- function(backend, run, files, deadline = NULL) {
  args <- c("runs", "sync-scoring-receipts", "--store", run$store,
            as.vector(rbind("--file", files)), "--json")
  reply <- run_backend_process(backend$executable, args, env = backend_process_env(),
                               timeout = 30, max_output_bytes = 4096L, deadline = deadline)
  report <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL)
  if (!identical(reply$status, 0L) || !identical(report$schema_version, 1L) ||
      !identical(report$command, "runs") || !identical(report$status, "ok") ||
      !is.null(report$error) || !identical(report$data$scoring_receipts_synced_version, 1L) ||
      !identical(unlist(report$data$files, use.names = FALSE), files)) {
    grouped_receipt_storage_error("Could not synchronize scoring receipts in the original managed store.", run)
  }
}
