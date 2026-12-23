batch_attempt_outcomes <- function(run, backend, schedule, usage, assessments,
                                   include_retries, inspect_retries, progress = NULL) {
  audit <- schedule$audit
  attempts <- usage[c("run_id", "bundle_id", "source_manifest_sha256",
                      "request_uid", "attempt_id", "member_key", "shard_id",
                      "submission_id", "observation_id", "member_state", "provider_outcome")]
  attempts$original_attempt <- is.na(usage$parent_receipt_sha256)
  original <- which(attempts$original_attempt)
  requests <- attempts$request_uid[original]
  planned <- tabulate(match(assessments$request_uid, requests), length(requests))
  attempts$planned_assessments <- planned[match(attempts$request_uid, requests)]
  if (anyNA(attempts$planned_assessments) || any(attempts$planned_assessments == 0L)) {
    batch_protocol_error("Batch attempt schedule", run)
  }

  results <- audit$results
  attempt <- match(results$attempt_id, attempts$attempt_id)
  scored <- results$status == "complete" & !is.na(results$primary_score)
  failed <- results$status %in% c("errored", "invalid", "refused", "cancelled")
  attempts$admitted_scores <- tabulate(attempt[scored], nrow(attempts))
  attempts$failed_assessments <- tabulate(attempt[failed], nrow(attempts))

  # Status records describe accepted provider jobs. Use the last verified
  # record at this cut, including for jobs with no scientific rows yet.
  status <- batch_audit_status_records(audit$controls)
  submission <- vapply(status, function(row) row$record$submission_id, "")
  state <- vapply(status, function(row) row$record$state, "")
  status_position <- match(attempts$submission_id, submission)
  attempts$job_state <- state[status_position]
  job_error_code <- vapply(status, function(row) {
    record <- row$record
    code <- record$error_code
    if (!identical(audit$manifest$schema_version, 5L) ||
        !identical(record$record_type, "gemini_study_batch_job_v1") || is.null(code)) {
      return(NA_integer_)
    }
    if (!is.integer(code) || !result_count(code) || !code %in% 1:16 ||
        !record$state %in% c("failed", "cancelled")) batch_protocol_error("Gemini Batch job status", run)
    code
  }, integer(1))
  attempts$job_error_code <- job_error_code[status_position]
  source_known <- vapply(status, function(row) {
    any(vapply(row$record[c("output_file_id", "error_file_id", "output_file", "results_url")],
               result_string, logical(1)))
  }, logical(1))
  has_source <- source_known[status_position] %in% TRUE

  creates <- Filter(function(op) identical(op$intent$kind, "create"), audit$operations)
  unresolved <- Filter(function(op) is.null(op$receipt) ||
                         identical(op$receipt$outcome, "unresolved"), creates)
  pending_projection <- Filter(function(op) identical(op$receipt$outcome, "accepted") ||
                                 identical(op$receipt$record_type, "gemini_study_batch_create_v1"),
                               creates)
  rejected <- Filter(function(op) identical(op$receipt$outcome, "not_accepted"), creates)
  shards <- function(ops) vapply(ops, function(op) op$intent$shard_id, "")
  accepted <- !is.na(attempts$submission_id)
  observed <- !is.na(attempts$observation_id)
  terminal <- attempts$job_state %in% c("completed", "failed", "cancelled")
  settled <- identical(schedule$cut$disposition, "settled")
  outcome <- rep("not_submitted", nrow(attempts))
  outcome[!accepted & attempts$shard_id %in% shards(rejected)] <- "submission_rejected"
  outcome[!accepted & attempts$shard_id %in% shards(pending_projection)] <- "acceptance_pending_projection"
  outcome[!accepted & attempts$shard_id %in% shards(unresolved)] <- "acceptance_unresolved"
  outcome[accepted] <- "pending"
  outcome[accepted & terminal] <- "incomplete_collection"
  outcome[accepted & !has_source & attempts$job_state %in% c("failed", "cancelled")] <-
    "terminal_job_failure"
  outcome[observed] <- if (settled) "missing_result" else "incomplete_collection"
  outcome[attempts$failed_assessments > 0L |
            usage$member_state %in% c("provider_error", "refusal", "confirmed_cancellation")] <- "terminal_failure"
  outcome[attempts$admitted_scores == attempts$planned_assessments] <- "successful"
  attempts$outcome <- outcome

  # V2/V3/V5 do not promise a screened member message. Keep this missing
  # rather than returning provider material or synthesizing an error string.
  attempts$provider_message <- rep(NA_character_, nrow(attempts))
  attempts$provider_code <- rep(NA_character_, nrow(attempts))
  if (run$provider == "anthropic") {
    attempts$provider_code <- vapply(audit$members, function(row) {
      value <- row$evidence$provider_result
      if (credential_choice(value, c("expired", "canceled"))) value else NA_character_
    }, "")
  }
  attempts$retry_eligible <- rep(NA, nrow(attempts))
  attempts$retry_dispatch_ready <- rep(NA, nrow(attempts))
  attempts$retry_reason <- rep("eligibility_unavailable", nrow(attempts))
  attempts$retry_eligible[!attempts$original_attempt] <- FALSE
  attempts$retry_dispatch_ready[!attempts$original_attempt] <- FALSE
  attempts$retry_reason[!attempts$original_attempt] <- "followup_attempt"
  if (inspect_retries && batch_study_waves(run)) {
    attempts <- study_batch_retry_outcomes(run, backend, schedule, attempts, original,
                                           include_retries, progress)
  }
  attempts
}

batch_audit_status_records <- function(controls) {
  status <- Filter(function(row) identical(row$kind, "status") &&
                    result_string(row$record$submission_id) &&
                    credential_choice(row$record$state, c("running", "completed", "failed", "cancelled")),
                  controls)
  status[order(vapply(status, function(row) row$fact_seq, numeric(1)), decreasing = TRUE)]
}

study_batch_retry_outcomes <- function(run, backend, schedule, attempts, original,
                                       include_retries, progress = NULL) {
  if (run$provider == "gemini") {
    attempts$retry_eligible <- rep(FALSE, nrow(attempts))
    attempts$retry_dispatch_ready <- rep(FALSE, nrow(attempts))
    attempts$retry_reason <- rep("production_retry_disabled", nrow(attempts))
    if (!is.null(progress)) progress("Inspecting Gemini retry diagnostics for the saved cut")
    inspection <- tryCatch(
      inspect_study_gemini_retry(run, backend, schedule$cut$bundle_id),
      rubricllm_backend_process_error = function(e) NULL,
      rubricllm_backend_command_error = function(e) NULL
    )
    for (candidate in inspection$candidates) {
      index <- match(candidate$original_attempt_id, attempts$attempt_id)
      if (is.na(index) || !index %in% original ||
          !identical(candidate$request_uid, attempts$request_uid[[index]]) ||
          !identical(candidate$original_member_key, attempts$member_key[[index]]) ||
          !is.na(attempts$provider_code[[index]]) ||
          !identical(attempts$outcome[[index]], "terminal_failure") ||
          !is.integer(candidate$code) || !candidate$code %in% c(13L, 14L)) {
        batch_protocol_error("Gemini Batch retry evidence", run)
      }
      attempts$provider_code[[index]] <- as.character(candidate$code)
    }
    return(attempts)
  }

  # Anthropic's inspector requires a complete original job directory.
  if (run$provider == "anthropic" && !include_retries &&
      !identical(schedule$cut$disposition, "settled")) {
    attempts$retry_reason[original] <- "original_cut_unsettled"
    return(attempts)
  }
  audit <- schedule$audit
  cut <- if (include_retries) read_retry_original(run) else batch_wave_reference(run, audit)
  if (include_retries) {
    if (!is.null(progress)) progress("Reopening the original cut for retry inspection")
    audit <- read_batch_wave_audit(run, backend, cut$bundle_id, cut, progress = progress)
  }
  saved <- if (file.exists(batch_result_reference_path(run))) read_retry_original(run)
  ready <- identical(saved, cut)
  inspection <- tryCatch(
    batch_retry_inspect(run, study_retry_backend(run, backend, inspect = TRUE), cut, audit,
                        ready = ready, progress = progress),
    rubricllm_backend_process_error = function(e) NULL,
    rubricllm_backend_command_error = function(e) NULL
  )
  if (is.null(inspection)) {
    attempts$retry_reason[original] <- "inspection_unavailable"
    return(attempts)
  }
  order <- match(attempts$request_uid[original], inspection$request_uids)
  if (anyNA(order)) batch_protocol_error("Batch retry evidence", run)
  attempts$retry_eligible[original] <- inspection$requests$eligible[order]
  attempts$retry_dispatch_ready[original] <- inspection$requests$dispatch_ready[order]
  attempts$retry_reason[original] <- inspection$requests$reason[order]
  if (run$provider == "openai") {
    attempts$provider_code[original] <- inspection$provider_codes[order]
  } else {
    server <- original[attempts$retry_reason[original] == "verified_server_error"]
    attempts$provider_code[server] <- "api_error"
  }
  attempts
}

batch_assessment_outcomes <- function(assessments, attempts, settled) {
  selected <- match(assessments$attempt_id, attempts$attempt_id)
  outcome <- attempts$outcome[selected]
  # Report the scientific outcome at trait granularity, including successful
  # traits from a grouped response that also contained failed assessments.
  outcome[assessments$score_admitted] <- "successful"
  outcome[assessments$result_status %in% c("errored", "invalid", "refused", "cancelled")] <-
    "terminal_failure"
  without_row <- is.na(assessments$result_status) & !is.na(attempts$observation_id[selected])
  member_failure <- attempts$member_state[selected] %in%
    c("provider_error", "refusal", "confirmed_cancellation")
  outcome[without_row & !member_failure] <- if (settled) "missing_result" else "incomplete_collection"
  assessments$outcome <- outcome
  assessments$latest_outcome <- attempts$outcome[match(assessments$latest_attempt_id, attempts$attempt_id)]
  for (field in c("job_state", "job_error_code", "provider_code", "provider_message", "retry_eligible",
                  "retry_dispatch_ready", "retry_reason")) {
    assessments[[field]] <- attempts[[field]][selected]
  }
  assessments
}

batch_request_outcome_counts <- function(attempts) {
  # Follow-up attempts are appended by the backend in preparation order.
  current <- attempts[!duplicated(attempts$request_uid, fromLast = TRUE), ]
  known_terminal <- current$outcome %in% c("terminal_failure", "terminal_job_failure", "submission_rejected")
  data.frame(
    physical_requests = nrow(current),
    successful = sum(current$outcome == "successful"),
    failed = sum(known_terminal),
    unresolved = sum(!known_terminal & current$outcome != "successful"),
    retry_eligible = sum(attempts$retry_eligible %in% TRUE),
    retry_dispatch_ready = sum(attempts$retry_dispatch_ready %in% TRUE),
    retry_dispatch_readiness_unavailable = sum(is.na(attempts$retry_dispatch_ready)),
    retry_eligibility_unavailable = sum(is.na(attempts$retry_eligible))
  )
}
