batch_terminal_outcomes_backend_role <- "batch_terminal_outcomes_backend"

read_batch_terminal_outcomes <- function(run, backend, schedule, attempts, scratch) {
  invalid <- function() batch_protocol_error("batch terminal-outcomes", run)
  destination <- tempfile("rubricllm-terminal-outcomes-", tmpdir = scratch)
  if (!dir.create(destination, mode = "0700")) invalid()
  on.exit(unlink(destination, recursive = TRUE))
  destination <- batch_path(as.character(audit_resolved_path(destination, "Batch terminal outcomes destination")))
  cut <- schedule$cut
  reply <- batch_call("terminal-outcomes", run, backend, c(
    "--source-manifest-sha256", cut$source_manifest_sha256,
    "--bundle-id", cut$bundle_id, "--audit-manifest-sha256", cut$audit_manifest_sha256,
    "--destination", destination
  ))
  if (reply$status == "error") batch_command_error(reply, run)
  data <- reply$data
  expected_cut <- schedule$audit$manifest$cut
  fields <- c("terminal_outcomes_version", "provider", "bundle_id", "audit_manifest_sha256",
              "cut", "row_schema", "row_count", "file")
  if (!identical(reply$run_id, cut$run_id) || !result_has_fields(data, fields) ||
      !identical(data$terminal_outcomes_version, 1L) ||
      !identical(data$row_schema, "batch-terminal-outcome-v1") ||
      !identical(data$provider, run$provider) ||
      !identical(data$bundle_id, cut$bundle_id) ||
      !identical(data$audit_manifest_sha256, cut$audit_manifest_sha256) ||
      !result_has_fields(data$cut, names(expected_cut)) ||
      !identical(data$cut[names(expected_cut)], expected_cut) ||
      !result_count(data$row_count) || data$row_count > min(nrow(attempts), 1000000L) ||
      !live_object(data$file) || !result_string(data$file$relative_path) ||
      !result_has_fields(reply$artifacts, "terminal_outcomes") ||
      !identical(batch_path(reply$artifacts$terminal_outcomes),
                 file.path(destination, data$file$relative_path))) invalid()
  rows <- read_audit_records(
    list(schema_version = 1L, name = "Batch terminal outcomes", rows = data$row_count, artifact = data$file),
    destination, max_bytes = 512L * 1024L^2
  )
  attach_batch_terminal_outcomes(attempts, rows, run, invalid)
}

attach_batch_terminal_outcomes <- function(attempts, rows, run, invalid) {
  gemini <- identical(run$provider, "gemini")
  anthropic <- identical(run$provider, "anthropic")
  codes <- if (anthropic) c("api_error", "invalid_request_error") else {
    c("batch_expired", "invalid_json_line")
  }
  fields <- c("schema_version", "request_uid", "attempt_id", "member_key", "outcome", "provider_code",
              "provider_reason", "provider_message", "judgmentllm_diagnostic")
  valid <- function(row) {
    if (!result_has_fields(row, fields)) return(FALSE)
    code <- row$provider_code
    identical(row$schema_version, 1L) && is.null(row$provider_message) &&
      result_string(row$request_uid) && result_string(row$attempt_id) &&
      result_sha256(row$member_key) &&
      credential_choice(row$outcome, c("provider_error", "expired", "cancelled")) &&
      (is.null(code) || if (gemini) is.integer(code) && result_count(code) && code %in% 1:16 else
        credential_choice(code, codes)) &&
      (is.null(row$provider_reason) || anthropic &&
        credential_choice(row$provider_reason, c("errored", "expired", "canceled"))) &&
      (is.null(row$judgmentllm_diagnostic) || gemini &&
        credential_choice(row$judgmentllm_diagnostic, c("INTERNAL (13)", "UNAVAILABLE (14)")))
  }
  if (!all(vapply(rows, valid, logical(1)))) invalid()

  # The checked envelope binds the run. Verify request and member identity
  # at the matched attempt before attaching any diagnostic.
  attempt_id <- vapply(rows, `[[`, "", "attempt_id")
  positions <- match(attempt_id, attempts$attempt_id)
  if (anyNA(positions) || anyDuplicated(positions) ||
      !identical(attempts$run_id[positions], rep(run$run_id, length(positions))) ||
      !all(attempts$original_attempt[positions] %in% TRUE) ||
      !identical(attempts$request_uid[positions], vapply(rows, `[[`, "", "request_uid")) ||
      !identical(attempts$member_key[positions], vapply(rows, `[[`, "", "member_key"))) invalid()
  project <- function(field, missing = NA_character_) {
    values <- rep(missing, nrow(attempts))
    values[positions] <- vapply(rows, function(row) row[[field]] %||% missing, missing)
    values
  }
  attempts$terminal_outcome <- project("outcome")
  attempts$provider_code <- project("provider_code", if (gemini) NA_integer_ else NA_character_)
  attempts$provider_reason <- project("provider_reason")
  attempts$judgmentllm_diagnostic <- project("judgmentllm_diagnostic")
  attempts
}
