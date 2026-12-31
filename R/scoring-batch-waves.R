openai_retry_wait_role <- "openai_retry_wait_backend"
openai_partitioned_retry_role <- c("openai_partitioned_retry_backend", openai_retry_wait_role)
openai_wave_retry_backend_role <- c("openai_wave_retry_backend", openai_partitioned_retry_role,
                                    batch_retry_file_role)
openai_expanded_wave_role <- "openai_expanded_original_wave_backend"
openai_original_output_replay_role <- "openai_original_output_replay_backend"
openai_wave_wait_backend_role <- c("openai_original_wave_wait_backend", openai_wave_retry_backend_role)
# Keep the historical roles used by single-job retry separate from original wave admission.
openai_wave_backend_role <- c("ordinary_openai_multi_job_backend", openai_wave_wait_backend_role)
openai_original_wave_backend_role <- c(openai_wave_backend_role, openai_expanded_wave_role)

batch_original_waves <- function(run) {
  batch_study_waves(run) || !is.null(run$batch[["original_shards"]])
}

batch_openai_waves <- function(run) batch_original_waves(run) && identical(run$provider, "openai")

openai_original_replay_role <- function(run) {
  if (!isTRUE(batch_direct_responses(run)) || length(run$batch$original_shards) < 2L ||
      !result_string(run$batch$manifest) || !result_string(run$store) ||
      !dir.exists(batch_submit_claim(run)) || dir.exists(openai_retry_directory(run))) return(NULL)
  path <- run$batch$manifest
  # Read the envelope version from the exact preparation sealed by the saved run.
  # Match JudgmentLLM's Batch metadata limit.
  max_metadata_bytes <- 4L * 1024L * 1024L
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (!isTRUE(info$type == "file") || !isTRUE(info$size <= max_metadata_bytes) ||
      !identical(tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE),
                          error = function(e) NULL), path)) return(NULL)
  bytes <- tryCatch(readBin(path, "raw", n = max_metadata_bytes + 1L),
                    error = function(e) NULL)
  if (is.null(bytes) || length(bytes) != info$size ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE),
                 run$batch$manifest_sha256)) return(NULL)
  manifest <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  if (live_object(manifest) && live_object(manifest$ordinary_partition) &&
      identical(manifest$ordinary_partition$envelope_version, 2L)) openai_original_output_replay_role
}

batch_wave_shards <- function(shards) {
  is.list(shards) && is.null(names(shards)) && length(shards) %in% 1:32 &&
    all(vapply(shards, function(id) result_string(id) && nzchar(id), logical(1))) &&
    !anyDuplicated(unlist(shards, use.names = FALSE))
}

openai_wave_jobs <- function(response, run) {
  data <- response$data
  jobs <- data[["original_jobs"]]
  invalid <- function() batch_protocol_error(response$command, run, attr(response, "exit_status"))
  fields <- c("schema_version", "ordinal", "shard_id", "state", "acceptance")
  if (!batch_direct_responses(run) || !is.list(jobs) || !is.null(names(jobs)) ||
      length(jobs) > data$batch$jobs ||
      !identical(data$source_manifest_sha256, run$batch$manifest_sha256) ||
      !all(vapply(jobs, function(job) {
        result_has_fields(job, fields) && identical(job$schema_version, 1L) &&
          is.integer(job$ordinal) && result_count(job$ordinal) &&
          credential_choice(job$state, c("ready", "capacity_waiting", "upload_accepted",
                                         "acceptance_uncertain", "accepted")) &&
          ((job$state == "accepted") == !is.null(job$acceptance))
      }, logical(1)))) invalid()

  shards <- lapply(jobs, `[[`, "shard_id")
  if (!batch_wave_shards(shards) ||
      !identical(vapply(jobs, `[[`, 0L, "ordinal"), seq_along(jobs) - 1L) ||
      (batch_openai_waves(run) && !identical(shards, run$batch$original_shards))) invalid()

  accepted <- Filter(function(job) job$state == "accepted", jobs)
  identities <- lapply(accepted, function(job) {
    receipt <- job$acceptance
    if (!live_object(receipt) || !identical(receipt$schema_version, 1L) ||
        !identical(receipt$run_id, run$run_id) ||
        !identical(receipt$source_manifest_sha256, data$source_manifest_sha256) ||
        !identical(receipt$shard_id, job$shard_id) || !openai_create_receipt(receipt$create_receipt) ||
        !identical(receipt$submission_id, receipt$create_receipt$instance_id)) invalid()
    list(shard_id = job$shard_id, submission_id = receipt$submission_id,
         remote_id = receipt$create_receipt$remote_id)
  })
  # A durable receipt can be visible before it has been projected in the count.
  retry_jobs <- data$batch$jobs - length(jobs)
  if (!batch_job_identities(identities) ||
      length(identities) + retry_jobs < data$batch$accepted_jobs) invalid()
  list(shards = shards, accepted = identities)
}

batch_wave_jobs <- function(response, run) {
  if (batch_study_waves(run)) return(study_batch_jobs(response, run))
  if (batch_ordinary_anthropic(run)) anthropic_wave_jobs(response, run) else
    openai_wave_jobs(response, run)
}

# Keep the saved preparation immutable. The owned console is the authority for
# progress and receipts, so overlapping or interrupted calls cannot roll it back.
batch_wave_run_view <- function(run, response, success) {
  run$batch$summary <- response$data$batch
  run$batch["accepted_jobs"] <- list(batch_wave_jobs(response, run)$accepted)
  run$batch$original_jobs <- response$data$original_jobs
  run[c("outcome", "run_status", "exit_status", "category", "retryable")] <- list(
    if (response$status == "partial") "partial" else success,
    response$run_status, attr(response, "exit_status"), response$error$category, response$error$retryable
  )
  scoring_run(run)
}

#' Resume bounded original native Batch work
#'
#' @inheritParams prepare_scoring_batch
#' @param api_key Optional original provider key, passed only in the child environment.
#' @param deadline_seconds Positive deadline for the backend pass. Historical
#'   waves allow up to 30 seconds.
#' @param max_io_steps Positive whole-number limit for the pass. Historical
#'   waves allow up to 1,024 steps.
#' @return The JudgmentLLM response envelope, with an updated run view in
#'   the `run` attribute. Exit 3 carries the current partial state.
#' @details On the managed study backend, resume reconciles and collects
#'   existing Responses, Messages and Gemini Developer work. Use
#'   [collect_scoring_batch()] with a bounded `wait_seconds` and
#'   `advance_waves = TRUE` to start eligible queued originals, including
#'   a managed Responses first job that stopped before dispatch or has only
#'   its original upload receipt. Inspect the same store with [scoring_status()]
#'   first. An uncertain upload or create remains held for reconciliation.
#'   Messages replies identify the immutable original cut when the backend
#'   can publish it from the guarded pass.
#'
#'   For historical stores, use the `openai_expanded_original_wave_backend` wheel
#'   for expanded Responses jobs. Earlier Responses pins include
#'   `ordinary_openai_multi_job_backend`,
#'   `openai_original_wave_wait_backend`, `openai_wave_retry_backend`, or
#'   `openai_partitioned_retry_backend` wheel in
#'   `compatibility.json` for Responses. For Messages, use
#'   `anthropic_large_input_original_wave_backend` for 32 MiB original waves
#'   or `anthropic_verified_original_wave_wait_backend` for earlier seals.
#'   Earlier reviewed Messages wheels include `anthropic_expanded_original_wave_backend` and,
#'   for historical seals, `anthropic_original_wave_wait_backend`. Use the same
#'   key and store as submit. Resume can reconcile retained receipts and
#'   start at most one eligible original job in seal order on compatible
#'   historical waves. An uncertain operation holds capacity.
#'   First call [submit_scoring_batch()] on the prepared run. Use
#'   [scoring_status()] for local status and [collect_scoring_batch()] for
#'   collection of accepted jobs. Use `collect_scoring_batch(advance_waves = TRUE)`
#'   to authorize advancement during the wait. Resume makes one bounded call.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @seealso [collect_scoring_batch()]
#' @export
resume_scoring_batch <- function(run, backend = NULL, api_key = NULL, timeout = 60,
                                 deadline_seconds = 30, max_io_steps = 1024L, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Batch continuation")
  run <- scoring_saved_handle(run, backend)
  batch_require_qualified_cache(run)
  if (!batch_original_waves(run)) {
    batch_unsupported("Resume requires an ordinary OpenAI Responses or Anthropic Messages Batch wave run.", run)
  }
  if (!dir.exists(batch_submit_claim(run))) batch_submission_state_error(run)
  study <- batch_study_waves(run)
  if (study && missing(timeout)) timeout <- 3600
  bounds <- batch_submit_bounds(timeout, deadline_seconds, max_io_steps)
  if (!study && (deadline_seconds > 30 || max_io_steps > 1024L)) {
    batch_unsupported("Original wave resume allows at most 30 seconds and 1,024 I/O steps.", run)
  }
  backend <- scoring_run_backend(run, backend)
  if (!is.null(report_progress)) report_progress("Verifying the original job state")
  status <- scoring_batch_status(run, backend, checked = TRUE)
  if (study && isTRUE(status$data$batch$local_stop) && status$data$batch$accepted_jobs == 0L) {
    return(attach_stopped_local_batch_cut(run, backend, status, report_progress))
  }
  if (study && missing(max_io_steps)) bounds <- utils::head(bounds, -2L)
  if (study && missing(deadline_seconds)) bounds <- bounds[!seq_along(bounds) %in% 1:2]
  remote <- if (study) study_batch_original_args(run, backend, status, advancing = TRUE)
  response <- batch_call("resume", run, backend, c(bounds, remote), api_key = api_key,
                         timeout = timeout, progress = progress, reporter = report_progress)
  if (response$status == "error") batch_command_error(response, run)
  attr(response, "run") <- batch_wave_run_view(run, response, "resumed")
  if (!is.null(report_progress)) report_progress("Original job state verified")
  if ("--original-only" %in% remote) {
    return(finish_study_anthropic_original(run, backend, response))
  }
  response
}

check_batch_wave_audit <- function(audit, run, invalid) {
  shards <- lapply(audit$jobs, function(job) job$preparation$shard_id)
  ordinals <- lapply(audit$jobs, function(job) job$preparation$ordinal)
  expected <- if (batch_study_waves(run)) length(shards) == batch_original_job_count(run) else
    identical(shards, run$batch$original_shards)
  if (!expected ||
      !identical(ordinals, as.list(seq_along(shards) - 1L)) ||
      !all(audit$results$model %in% run$model) ||
      !all(audit$results$manifest_sha256 %in% run$batch$manifest_sha256)) invalid()
  jobs <- batch_audit_job_ids(audit$jobs, run, invalid)
  if (run$provider == "gemini") return(invisible(NULL))
  if (batch_anthropic_waves(run)) {
    return(check_anthropic_wave_audit(run, audit, jobs, invalid))
  }
  creates <- Filter(function(op) identical(op$intent$kind, "create") &&
                      identical(op$receipt$outcome, "accepted"), audit$operations)
  submissions <- vapply(creates, function(op) {
    if (!openai_create_receipt(op$receipt)) invalid()
    op$receipt$instance_id
  }, character(1))
  if (anyDuplicated(submissions)) invalid()
  for (job in jobs) {
    index <- match(job$submission_id, submissions)
    if (is.na(index)) invalid()
    create <- creates[[index]]
    intent <- create$intent
    if (!identical(create$receipt$remote_id, job$remote_id) ||
        !identical(intent$instance_id, job$submission_id) ||
        !identical(intent$run_id, run$run_id) ||
        !identical(intent$shard_id, job$shard_id) ||
        !identical(intent$manifest_sha256, run$batch$manifest_sha256)) invalid()
  }
}

batch_wave_reference <- function(run, audit) {
  named_batch_reference(run, audit, schema_version = 2L)
}

read_batch_wave_audit <- function(run, backend, bundle_id, reference = NULL, progress = NULL,
                                  published = NULL) {
  reply <- if (is.null(published)) {
    verify_batch_audit(run, backend, bundle_id, progress = progress)
  } else {
    batch_audit_manifest(published, run, bundle_id)
    published
  }
  invalid <- function() batch_protocol_error("results provenance", run, attr(reply, "exit_status"))
  audit <- read_audit_bundle(reply$data$manifest, batch_path(reply$data$manifest_path), progress = progress)
  check_batch_audit_receipt(audit, run, backend, openai = FALSE, invalid = invalid)
  check_batch_wave_audit(audit, run, invalid)
  if (!is.null(reference)) {
    check_batch_wave_complete(run, audit)
    if (!identical(reference, batch_wave_reference(run, audit))) {
      batch_result_reference_error("The named Batch cut differs from the saved reference.", run)
    }
  }
  audit$verification <- "verified"
  audit$provenance <- reply
  audit$original_multi_job <- TRUE
  structure(audit, class = "rubric_batch_audit")
}

check_batch_wave_complete <- function(run, audit) {
  usage <- batch_usage_rows(audit)
  if (!nrow(usage) || anyNA(usage$observation_id) ||
      any(!is.na(usage$parent_receipt_sha256)) ||
      any(vapply(audit$jobs, function(job) is.null(job$submission_id), logical(1)))) {
    batch_result_reference_error("A saved named Batch reference requires evidence for all original members.", run)
  }
}

collect_batch_waves <- function(run, backend, api_key, args, timeout, progress, save_reference,
                                replay = FALSE) {
  if (!dir.exists(batch_submit_claim(run))) batch_submission_state_error(run)
  backend <- scoring_run_backend(run, backend)
  if (batch_openai_waves(run) && "--advance-waves" %in% args) {
    roles <- c(openai_wave_wait_backend_role, openai_expanded_wave_role)
    check_named_batch_audit_backend(backend, 2L, run, roles)
    if (!scoring_progress_capability(backend, "openai-responses-original-wave-wait-v1")) {
      batch_unsupported("The installed JudgmentLLM console must advertise original OpenAI wave advancement.", run)
    }
  }
  scoring_batch_status(run, backend, checked = TRUE, replay = replay,
                       collect_only = !"--advance-waves" %in% args)
  response <- batch_call("collect", run, backend, args, api_key = api_key,
                         timeout = timeout, progress = progress)
  if (response$status == "error") batch_command_error(response, run)
  attr(response, "run") <- batch_wave_run_view(run, response, "collected")
  originals <- length(run$batch$original_shards)
  if (response$data$batch$jobs > originals) {
    if (batch_anthropic_waves(run)) {
      manifest <- read_anthropic_batch_preparation(run)
      check_anthropic_wave_preparation(run, manifest)
      roles <- anthropic_retry_wave_roles(manifest, reading = TRUE)
      identity <- check_named_batch_audit_backend(backend, 3L, run, roles)
      partitioned_roles <- if (anthropic_large_input_retry_role %in% roles) roles else
        anthropic_partitioned_retry_roles
      backend$anthropic_partitioned_retry <-
        batch_partitioned_retry_identity(identity, partitioned_roles)
      if (backend$anthropic_partitioned_retry) {
        response$next_action <- if (response$data$batch$unresolved_operations > 0L) {
          anthropic_retry_pending
        } else if (response$status == "partial") {
          batch_retry_collect_next
        } else batch_retry_report_next
        if (response$status == "partial") response$error$message <- response$next_action
      } else if (response$data$batch$accepted_jobs == originals) {
        if (response$status != "partial") batch_protocol_error("batch collect", run)
        response$error$message <- anthropic_retry_pending
        return(response)
      }
    } else {
      identity <- check_named_batch_audit_backend(backend, 2L, run, openai_wave_retry_backend_role)
      if (batch_partitioned_retry_identity(identity, openai_partitioned_retry_role)) {
        response$next_action <- if (response$status == "partial") {
          batch_retry_collect_next
        } else batch_retry_report_next
      }
    }
    return(collect_batch_retry_audit(run, backend, response, save_reference))
  }
  # The CLI owns named publication and verifies the cut independently of the
  # remote control response, which may have raced with another invocation.
  published <- batch_call("provenance", run, backend)
  if (published$status == "error") batch_command_error(published, run)
  bundle_id <- batch_audit_manifest(published, run)$bundle_id
  audit <- read_batch_wave_audit(run, backend, bundle_id)
  attach_batch_wave_cut(run, backend, response, audit, save_reference)
}

attach_batch_wave_cut <- function(run, backend, response, audit, save_reference, candidate = NULL) {
  attr(response, "bundle_id") <- audit$manifest$bundle_id
  attr(response, "cut_kind") <- "original"
  batch <- response$data$batch
  gemini <- batch_study_waves(run) && run$provider == "gemini"
  codes <- unlist(response$data$collection$codes, use.names = FALSE)
  outcomes_recorded <- gemini && length(codes) > 0L &&
    all(codes %in% c("row_provider_error", "row_invalid_output")) &&
    identical(response$data$collection$pending_sources, 0L) &&
    identical(response$data$collection$failed_sources, 0L)
  if (save_reference && !isTRUE(batch$local_stop) &&
      (response$status == "ok" || outcomes_recorded) &&
      batch$accepted_jobs == batch$jobs && batch$missing_members == 0L &&
      batch$unresolved_operations == 0L && batch$conflicts == 0L) {
    check_batch_wave_complete(run, audit)
    candidate <- candidate %||% batch_wave_reference(run, audit)
    if (gemini) {
      # Gemini can return a partial scientific outcome with every original
      # source settled. Require the backend's exact cut disposition.
      verified_rubric_batch_schedule(
        run, backend, candidate$bundle_id, candidate,
        normalizePath(tempdir(), winslash = "/", mustWork = TRUE),
        batch_audit_schema(run), read_records = FALSE
      )
      if (outcomes_recorded) {
        response$next_action <- "Original sources settled with recorded member failures. Reopen the saved reference to report coverage."
        response$error$message <- response$next_action
      }
    }
    reference <- save_batch_result_reference(run, candidate, keep_existing = TRUE)
    if (!identical(candidate, reference)) {
      read_batch_wave_audit(run, backend, reference$bundle_id, reference)
    }
    attr(response, "result_reference") <- reference
  }
  response
}
