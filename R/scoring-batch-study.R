study_batch_backend_role <- "consolidated_native_batch_backend"

batch_study_route <- function(run, ordinary = batch_study_waves(run)) {
  run$mode <- run[["mode"]] %||% run$execution$mode
  if (ordinary) {
    return(identical(run$mode, "batch_native") && original_scoring_route(run))
  }
  identical(run$mode, "batch_native") &&
    (batch_direct_responses(run) || batch_ordinary_anthropic(run) ||
       (identical(run$provider, "gemini") && batch_route(run)))
}

batch_study_waves <- function(run) !is.null(run$batch[["study_jobs"]])

batch_original_job_count <- function(run) {
  run$batch$study_jobs %||% length(run$batch$original_shards)
}

batch_study_capacity <- function(run, data) {
  data[[paste0(run$provider, "_capacity")]]
}

batch_study_options <- function(max_job_requests, max_job_input_bytes,
                                queue_input_tokens, queue_utilization_percent) {
  c(
    batch_wait_count(max_job_requests, "max_job_requests", 100000),
    batch_wait_count(max_job_input_bytes, "max_job_input_bytes", 256000000),
    batch_wait_count(queue_input_tokens, "queue_input_tokens", 2^53 - 1),
    batch_wait_count(queue_utilization_percent, "queue_utilization_percent", 100)
  )
}

batch_study_status <- function(run, backend, offset, deadline = NULL) {
  response <- batch_call("status", run, backend,
                         if (offset != 0L) c("--original-job-offset", sprintf("%.0f", offset)),
                         deadline = deadline)
  if (response$status == "error") batch_command_error(response, run)
  study_batch_jobs(response, run, offset)
  response
}

check_study_batch_backend <- function(run, backend, inspect = FALSE, deadline = NULL) {
  # The merged wheel's identity advertises schemas 1–4. Its separately
  # verified Gemini V5 schedule and provenance commands are wheel-specific.
  roles <- c(study_batch_backend_role, if (inspect) batch_terminal_outcomes_backend_role)
  check_named_batch_audit_backend(backend, 4L, run, roles, deadline = deadline)
}

study_batch_jobs <- function(response, run, offset = 0L) {
  invalid <- function() batch_protocol_error(response$command, run, attr(response, "exit_status"))
  data <- response$data
  capacity <- batch_study_capacity(run, data)
  jobs <- data$original_jobs
  count <- capacity$original_job_count
  cursor <- capacity$next_job_ordinal
  if (!identical(data$source_manifest_sha256, run$batch$manifest_sha256) ||
      !result_count(count) ||
      (!is.null(run$batch$study_jobs) && !identical(count, run$batch$study_jobs)) ||
      count > data$batch$jobs ||
      !is.list(jobs) || !is.null(names(jobs)) ||
      length(jobs) > count || length(jobs) > 128L ||
      (!is.null(cursor) && (!result_count(cursor) || cursor >= count ||
                             cursor != offset + length(jobs))) ||
      (is.null(cursor) && length(jobs) != max(0, count - offset))) invalid()
  shards <- lapply(jobs, `[[`, "shard_id")
  if (!all(vapply(shards, result_string, logical(1))) ||
      anyDuplicated(shards) ||
      !identical(lapply(jobs, `[[`, "ordinal"), as.list(offset + seq_along(jobs) - 1L))) invalid()
  if (run$provider == "gemini") {
    if (!identical(capacity$backend, "developer") ||
        !all(vapply(jobs, function(job) {
          result_count(job$member_count) && job$member_count > 0L &&
            result_count(job$input_bytes) && job$input_bytes > 0L &&
            credential_choice(job$state, c("pending", "admitted", "submitted", "completed",
                                            "failed", "cancelled", "unresolved", "withheld")) &&
            (is.null(job$submission_id) || result_sha256(job$submission_id))
        }, logical(1)))) invalid()
    return(list(shards = shards, accepted = NULL))
  }

  anthropic <- run$provider == "anthropic"
  verify_receipt <- if (anthropic) anthropic_create_receipt else openai_create_receipt
  identities <- lapply(jobs, function(job) {
    receipt <- job$acceptance
    if (!identical(job$schema_version, 1L) ||
        !credential_choice(job$state, c("ready", "capacity_waiting", "upload_accepted",
                                       "acceptance_uncertain", "accepted")) ||
        (job$state == "accepted") != !is.null(receipt)) invalid()
    if (is.null(receipt)) return(NULL)
    if (!identical(receipt$schema_version, 1L) ||
        !identical(receipt$run_id, run$run_id) ||
        !identical(receipt$source_manifest_sha256, run$batch$manifest_sha256) ||
        !identical(receipt$shard_id, job$shard_id) ||
        !verify_receipt(receipt$create_receipt) ||
        !identical(receipt$submission_id, receipt$create_receipt$instance_id) ||
        (anthropic && !result_sha256(job$create_proof_sha256))) invalid()
    list(shard_id = job$shard_id, submission_id = receipt$submission_id,
         remote_id = receipt$create_receipt$remote_id)
  })
  accepted <- Filter(Negate(is.null), identities)
  if (!batch_job_identities(accepted)) invalid()
  list(shards = shards, accepted = accepted)
}

study_batch_remote_args <- function(run) {
  manifest <- read_batch_sealed_json(run$batch$manifest, run$batch$manifest_sha256, run)
  c(if (identical(manifest$capture, "minimal")) c("--config", file.path(run$store, "scoring.json")),
    if (run$provider == "gemini") c("--gemini-developer-seal", run$batch$manifest_sha256))
}

study_batch_original_args <- function(run, backend, status, advancing = FALSE) {
  args <- study_batch_remote_args(run)
  if (run$provider != "anthropic" || study_managed_retry_supported(backend)) return(args)
  if (status$data$batch$jobs > batch_original_job_count(run)) {
    if (advancing) {
      batch_unsupported(paste("A Messages retry has been registered.",
                              "Repeat retry_scoring_batch() with the saved selection and wait_seconds to advance it."), run)
    }
    return(args)
  }
  if (!is.null(backend$managed)) return(args)
  protocols <- c("anthropic-messages-original-only-v1", "anthropic-messages-original-audit-v1")
  if (!all(vapply(protocols, function(id) scoring_progress_capability(backend, id), logical(1)))) {
    batch_unsupported("The installed JudgmentLLM console must support owned original Anthropic audit cuts.", run)
  }
  c(args, "--original-only")
}

finish_study_anthropic_original <- function(run, backend, response, save_reference = FALSE) {
  owned <- response$data$original_audit
  codes <- response$data$collection$codes
  invalid <- function() batch_protocol_error(response$command, run, attr(response, "exit_status"))
  if (is.null(owned)) {
    if ("original_wave_create_recovery_required" %in% codes) {
      if (!identical(response$status, "partial")) invalid()
      return(response)
    }
    if (response$data$batch$accepted_jobs != 0L) invalid()
    return(response)
  }
  if (!result_has_fields(owned, c("schema_version", "bundle_id", "audit_manifest_sha256")) ||
      !identical(owned$schema_version, 1L) || !result_sha256(owned$bundle_id) ||
      !result_sha256(owned$audit_manifest_sha256)) invalid()
  audit <- read_batch_wave_audit(run, backend, owned$bundle_id)
  candidate <- batch_wave_reference(run, audit)
  projected <- batch_wave_jobs(response, run)$accepted
  actual <- batch_audit_job_ids(audit$jobs, run, invalid)
  if (!identical(candidate$audit_manifest_sha256, owned$audit_manifest_sha256) ||
      length(actual) != response$data$batch$accepted_jobs ||
      !identical(projected, actual[seq_along(projected)])) invalid()
  attach_batch_wave_cut(run, backend, response, audit, save_reference, candidate)
}

scoring_batch_execution_control <- function(run, backend, action, api_key = NULL,
                                             timeout = NULL, progress = NULL) {
  deadline <- scoring_deadline(timeout)
  reporter <- scoring_work_progress(progress, "Batch")
  if (!is.null(reporter)) reporter("Checking the original saved run")
  if (!batch_study_waves(run) || is.null(run$managed_backend_payload_sha256)) {
    batch_unsupported("Use a managed native Batch saved run with execution controls.", run)
  }
  backend <- scoring_run_backend(run, backend, deadline)
  capability <- if (action == "stop") "managed-execution-controls-v1" else
    paste0("managed-native-batch-", run$provider, "-cancel-v1")
  if (!scoring_progress_capability(backend, capability, deadline)) {
    batch_unsupported(if (action == "stop") "Local stop requires the reviewed execution-controls backend."
                      else "Provider cancellation is unavailable for this saved route. Use stop_scoring() and collect the original jobs.", run)
  }
  status <- scoring_batch_status(run, backend, checked = TRUE, deadline = deadline)
  if (!identical(status$data$source_manifest_sha256, run$batch$manifest_sha256)) {
    batch_protocol_error("batch status", run)
  }
  if (action == "cancel" && isTRUE(status$data$executor_active)) {
    stop(errorCondition(paste("The saved run has an active executor.",
      "Use stop_scoring() to stop local scheduling, then request cancellation once it drains."),
      class = "rubricllm_scoring_batch_busy", run = run))
  }
  if (!is.null(reporter)) reporter(if (action == "stop") "Stopping local scheduling" else
    "Requesting cancellation for verified original jobs")
  args <- paste0("--expected-seal=", run$batch$manifest_sha256)
  if (action == "cancel" && !is.null(deadline)) {
    args <- c(args, paste0("--deadline-seconds=", scoring_remaining_time(deadline, run)))
  }
  result <- batch_call(action, run, backend, args, api_key = api_key,
                       timeout = scoring_remaining_time(deadline, run), reporter = reporter,
                       deadline = deadline)
  if (result$status == "error") batch_command_error(result, run)
  if (!identical(result$data$source_manifest_sha256, run$batch$manifest_sha256) ||
      !isTRUE(result$data$batch$local_stop)) batch_protocol_error(paste("batch", action), run)
  pass <- result$data$cancel_pass
  if (action == "cancel" && !is.null(pass)) {
    dispositions <- c("unattempted", "read_failed", "skipped_terminal", "skipped_cancel_pending",
                      "acknowledged", "unknown", "refused_before_forward")
    if (!is.list(pass) || !identical(pass$schema_version, 1L) ||
        !all(dispositions %in% names(pass)) ||
        !all(vapply(pass[dispositions], result_count, logical(1))) ||
        !result_count(pass$selected) || pass$selected > 128L ||
        sum(unlist(pass[dispositions], use.names = FALSE)) != pass$selected ||
        !is.logical(pass$additional_eligible) || length(pass$additional_eligible) != 1L ||
        is.na(pass$additional_eligible) || !is.logical(pass$budget_exhausted) ||
        length(pass$budget_exhausted) != 1L || is.na(pass$budget_exhausted)) {
      batch_protocol_error(paste("batch", action), run)
    }
  }
  attr(result, "run") <- run
  result
}

#' Publish a verified local scoring Batch cut
#'
#' @param run The original managed Batch handle or its saved run directory.
#' @param backend Optional reviewed console path or descriptor. Omit for normal discovery.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @return A list with `run_id`, `bundle_id`, and `cut_kind` (`"original"`
#'   or `"combined"`).
#' @details This publishes the available local evidence from the original
#'   prepared run, including incomplete evidence or a verified terminal job
#'   failure without scores. It uses the original sealed plan and the reviewed
#'   managed Batch backend. It requires no provider credential and sends no
#'   requests. To refresh provider evidence, use [collect_scoring_batch()].
#'   The published cut is immutable. Save its ID and scope to reopen it with
#'   [scoring_batch_coverage()], using `include_retries = TRUE` only for a
#'   combined cut. The settled reference saved by collection is kept separately.
#' @export
publish_scoring_batch_result_cut <- function(run, backend = NULL, progress = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  reporter <- scoring_work_progress(progress, "Batch cut")
  run <- scoring_saved_handle(run, backend)
  if (!batch_study_waves(run) || !batch_study_route(run)) {
    batch_unsupported("Local cut publication requires an original managed scoring Batch run.", run)
  }
  backend <- scoring_run_backend(run, backend)
  check_study_batch_backend(run, backend)
  if (!is.null(reporter)) reporter("Publishing the saved local evidence")
  published <- publish_study_batch_manifest(run, backend, reporter)
  manifest <- published$data$manifest
  jobs <- Filter(function(file) identical(file$name, "jobs.jsonl"), manifest$files)
  originals <- batch_original_job_count(run)
  if (length(jobs) != 1L || !result_count(jobs[[1L]]$rows) || jobs[[1L]]$rows < originals) {
    batch_protocol_error("results provenance", run)
  }
  combined <- jobs[[1L]]$rows > originals
  audit <- if (!combined && judgment_has_inspection_protocol(backend$managed)) {
    read_batch_wave_audit(run, backend, manifest$bundle_id, progress = reporter,
                          published = published)
  } else scoring_batch_provenance(run, manifest$bundle_id, backend, include_retries = combined,
                                  progress = progress)
  list(run_id = run$run_id, bundle_id = audit$manifest$bundle_id,
       cut_kind = if (combined) "combined" else "original")
}

publish_study_batch_manifest <- function(run, backend, reporter) {
  published <- batch_call("provenance", run, backend, reporter = reporter)
  if (published$status == "error") batch_command_error(published, run)
  batch_audit_manifest(published, run)
  published
}

attach_stopped_local_batch_cut <- function(run, backend, status, reporter) {
  published <- publish_study_batch_manifest(run, backend, reporter)
  bundle_id <- published$data$manifest$bundle_id
  read_batch_wave_audit(run, backend, bundle_id, progress = reporter,
    published = if (judgment_has_inspection_protocol(backend$managed)) published)
  if (status$data$batch$unresolved_operations > 0L) {
    status$status <- "partial"
    attr(status, "exit_status") <- 3L
  }
  attr(status, "bundle_id") <- bundle_id
  attr(status, "cut_kind") <- "original"
  attr(status, "run") <- run
  status
}

collect_study_batch <- function(run, backend, api_key, args, timeout, progress, save_reference,
                                advance_waves, original_only = FALSE) {
  backend <- scoring_run_backend(run, backend)
  if (original_only && !scoring_progress_capability(
    backend, "managed-native-batch-original-collection-v1"
  )) {
    batch_unsupported("Use a verified backend that supports managed original-only collection.", run)
  }
  report_progress <- scoring_work_progress(progress, "Batch collection")
  if (!is.null(report_progress)) report_progress("Checking the saved run and original jobs")
  status <- scoring_batch_status(run, backend, checked = TRUE)
  batch <- status$data$batch
  if (isTRUE(batch$local_stop) && batch$accepted_jobs == 0L) {
    if (original_only) {
      if (batch$unresolved_operations > 0L) {
        status$status <- "partial"
        attr(status, "exit_status") <- 3L
      }
      attr(status, "run") <- batch_wave_run_view(run, status, "collected")
      return(status)
    }
    return(attach_stopped_local_batch_cut(run, backend, status, report_progress))
  }
  if (!dir.exists(batch_submit_claim(run))) batch_submission_state_error(run)
  remote <- if (original_only) {
    c(study_batch_remote_args(run), "--original-only")
  } else {
    study_batch_original_args(run, backend, status, advancing = advance_waves &&
                                !isTRUE(batch$local_stop))
  }
  if (isTRUE(batch$local_stop)) args <- setdiff(args, "--advance-waves")
  response <- batch_call("collect", run, backend, c(args, remote), api_key = api_key,
                         timeout = timeout, progress = progress)
  if (response$status == "error") batch_command_error(response, run)
  if (!is.null(report_progress)) report_progress("Verifying collected evidence")
  attr(response, "run") <- batch_wave_run_view(run, response, "collected")
  if (original_only) {
    if (run$provider == "anthropic") return(finish_study_anthropic_original(run, backend, response))
    return(response)
  }
  if (isTRUE(response$data$batch$local_stop) && response$data$batch$accepted_jobs == 0L) {
    return(attach_stopped_local_batch_cut(run, backend, response, report_progress))
  }
  if ("--original-only" %in% remote) {
    return(finish_study_anthropic_original(run, backend, response, save_reference))
  }
  if (response$data$batch$jobs > batch_original_job_count(run)) {
    backend <- study_retry_backend(run, backend)
    return(collect_batch_retry_audit(run, backend, response, save_reference))
  }
  published <- publish_study_batch_manifest(run, backend, report_progress)
  audit <- read_batch_wave_audit(run, backend, published$data$manifest$bundle_id, progress = report_progress,
    published = if (judgment_has_inspection_protocol(backend$managed)) published)
  result <- attach_batch_wave_cut(run, backend, response, audit, save_reference)
  if (!is.null(report_progress)) report_progress("Verified Batch cut ready")
  result
}

study_batch_member_count <- function(run) {
  manifest <- read_batch_sealed_json(run$batch$manifest, run$batch$manifest_sha256, run)
  members <- manifest$batch_member_count
  if (!result_count(members) || members < 1L) batch_protocol_error("Batch manifest", run)
  members
}

study_managed_retry_supported <- function(backend, deadline = NULL) {
  !is.null(backend$managed) && scoring_progress_capability(
    backend, "managed-native-batch-retry-v1", deadline
  )
}

study_retry_backend <- function(run, backend, inspect = FALSE) {
  check_study_batch_backend(run, backend, inspect = inspect)
  if (study_managed_retry_supported(backend)) {
    backend$managed_native_retry <- TRUE
    return(backend)
  }
  anthropic <- run$provider == "anthropic"
  protocols <- c("batch-retry-request-uid-file-v1", if (anthropic) {
    c("anthropic-messages-expiration-retry-v1", "anthropic-messages-wave-retry-wait-v1")
  } else {
    c("openai-responses-wave-retry-v1", "openai-responses-wave-retry-wait-v1")
  })
  if (!all(vapply(protocols, function(id) scoring_progress_capability(backend, id), logical(1)))) {
    batch_unsupported("The installed JudgmentLLM console must support portable study Batch retry.", run)
  }
  members <- study_batch_member_count(run)
  backend$study_retry_members <- members
  backend$anthropic_retry_members <- if (anthropic) members
  backend$anthropic_partitioned_retry <- anthropic
  backend$openai_partitioned_retry <- !anthropic
  backend
}

check_study_retry_dispatch <- function(response, run, plan, audit) {
  invalid <- function() batch_protocol_error("batch retry", run, attr(response, "exit_status"))
  data <- response$data
  counts <- c("eligible_requests", "selected_requests", "retried_requests",
              "successful_requests", "remaining_failed_requests")
  hashes <- c("bundle_id", "audit_manifest_sha256", "source_manifest_sha256")
  if (run$provider == "anthropic") hashes <- c(hashes, "create_proof_sha256")
  if (!identical(data[hashes], plan$original[hashes]) ||
      !identical(data$retry_id, plan$retry_id) ||
      !all(vapply(data[counts], result_count, logical(1))) ||
      data$selected_requests != length(plan$request_uids) ||
      data$eligible_requests < data$selected_requests ||
      data$retried_requests > data$selected_requests ||
      data$successful_requests > data$retried_requests ||
      data$successful_requests + data$remaining_failed_requests != data$selected_requests ||
      (response$status == "ok" && data$retried_requests != data$selected_requests)) invalid()
  # Registration may stop before any follow-up shard is sealed.
  if (data$retried_requests == 0L && identical(data$retry_shard_id, "")) return(invisible(NULL))
  shards <- data$retry_shard_ids %||% list(data$retry_shard_id)
  originals <- vapply(audit$jobs, function(job) job$preparation$shard_id, "")
  if (!retry_identity_list(shards) || !identical(shards[[1L]], data$retry_shard_id) ||
      any(unlist(shards, use.names = FALSE) %in% originals)) invalid()
}

study_retry_inspection_pages <- function(run, backend, args, uids, read_page,
                                         page_size = 1024L, progress = NULL) {
  # The installed CLI verifies named cuts and reads a private UID selector.
  # Bound each stdout envelope independently of whole-run size.
  completed <- 0
  read_selected <- function(selected) {
    arguments <- list(args = args, bytes = batch_retry_uid_bytes(selected))
    reply <- tryCatch(
      with_batch_retry_arguments(run, arguments, function(extra) {
        batch_call("retry", run, backend, extra, max_output_bytes = 8L * 1024L^2)
      }),
      rubricllm_backend_output_limit = function(e) e
    )
    if (inherits(reply, "rubricllm_backend_output_limit")) {
      if (length(selected) == 1L || !identical(reply$stream, "stdout")) stop(reply)
      middle <- length(selected) %/% 2L
      return(c(read_selected(utils::head(selected, middle)),
               read_selected(utils::tail(selected, -middle))))
    }
    if (reply$status == "error") batch_command_error(reply, run)
    page <- read_page(reply, selected)
    if (!is.null(progress)) {
      completed <<- completed + length(selected)
      progress("Checked retry inspection pages", completed, length(uids))
    }
    list(page)
  }
  pages <- split(uids, (seq_along(uids) - 1L) %/% page_size)
  unlist(lapply(pages, read_selected), recursive = FALSE, use.names = FALSE)
}

inspect_study_gemini_retry <- function(run, backend, bundle_id) {
  backend <- scoring_run_backend(run, backend)
  check_study_batch_backend(run, backend, inspect = TRUE)
  bundle_id <- bundle_id %||% read_batch_result_reference(run)$bundle_id
  if (!result_sha256(bundle_id)) stop("`bundle_id` must identify a named Batch audit.", call. = FALSE)
  members <- study_batch_member_count(run)
  # Gemini's UID filter requires every supplied UID to already be a verified
  # candidate. The pinned CLI has no paged discovery of unknown candidates.
  response <- tryCatch(
    batch_call("retry", run, backend, c("--inspect", "--bundle-id", bundle_id),
               max_output_bytes = 8L * 1024L^2),
    rubricllm_backend_output_limit = function(e) {
      e$message <- paste("Gemini retry diagnostics exceeded the inspection output limit.",
                         "This JudgmentLLM build cannot page discovery of verified candidates.")
      stop(e)
    }
  )
  if (response$status == "error") batch_command_error(response, run)
  data <- response$data
  if (!identical(response$run_id, run$run_id) || !identical(data$bundle_id, bundle_id) ||
      !identical(data$backend, "developer") || !identical(data$dispatch_qualified, FALSE) ||
      !is.list(data$candidates) || !is.null(names(data$candidates)) ||
      length(data$candidates) > members) {
    batch_protocol_error("Gemini Batch retry evidence", run, attr(response, "exit_status"))
  }
  data
}
