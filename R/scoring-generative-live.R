#' Prepare an original generative scoring run
#'
#' @inheritParams score_responses
#' @return A saved `rubricllm_run` handle for the original run.
#' @details Select a `"live"` or `"bulk_live"` scoring specification and
#'   a compatible JudgmentLLM installation. Preparation validates the exact route
#'   without reading credentials. With private project storage, `run_dir`
#'   is the project reference and JudgmentLLM keeps the original run in
#'   private local storage. Use [list_scoring_runs()] if the reference is missing.
#'   Use [resume_scoring()] to start or continue the same sealed work. The
#'   backend preserves completed work and unresolved submissions. It sends
#'   only eligible original requests. Keep the staged inputs, configuration
#'   and original local store. Use the same provider account on continuation.
#'   For Gemini named caching, prepared previews report the protected prefix
#'   commitment and time-to-live. The final provider body depends on the cache
#'   resource resolved during execution.
#' @seealso [read_scoring_run()], [scoring_status()], [resume_scoring()]
#' @param automatic_retry Opt in to supported managed automatic retry. The default is off.
#' @export
prepare_scoring_live <- function(spec, run_dir = NULL, backend = NULL, timeout = NULL,
                                 progress = NULL, automatic_retry = FALSE) {
  automatic_retry <- scoring_value(automatic_retry, "bool", "automatic_retry")
  deadline <- scoring_deadline(timeout)
  wire <- scoring_wire(spec, rebase = TRUE)
  validate_original_scoring_wire(wire)
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  named <- !is.null(run_dir)
  original_backend <- backend
  run_dir <- scoring_study_location(run_dir)
  project <- if (original_scoring_route(wire)) scoring_project_location(run_dir, backend, TRUE, deadline)
  if (!is.null(project)) {
    run_dir <- project$location$workspace
    backend <- project$backend
  }
  if (named || !is.null(project)) {
    lock <- scoring_preparation_lock(run_dir, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  if (!is.null(project)) wire <- scoring_snapshot_project_sources(wire, run_dir,
    retain = !file.exists(file.path(run_dir, "scoring-study.json")))
  if (!is.null(project)) scoring_recover_unstarted_stage(run_dir, backend,
    scoring_study_fingerprint(wire, automatic_retry), deadline)
  if (dir.exists(run_dir)) {
    run <- scoring_matching_study(run_dir, wire, automatic_retry, original_backend)
    run <- reopen_original_scoring_preparation(run, original_backend, deadline, automatic_retry,
                                               project, wire)
    return(scoring_publish_project(project, run, deadline))
  }
  run <- stage_original_scoring(wire, run_dir, backend, deadline, progress, automatic_retry, project)
  run <- scoring_publish_project(project, run, deadline)
  if (isTRUE(progress) || (is.null(progress) && rubric_interactive())) {
    message("Saved run: ", attr(run, "project_location") %||% run$store, " (", run$counts$planned_tasks, " planned assessments)")
  }
  run
}

#' @rdname prepare_scoring_live
#' @param run A saved original generative scoring handle or its directory.
#' @param item_id Response ID from the original schedule.
#' @param trait Optional trait identifying the original request group.
#' @export
preview_scoring_live <- function(run, item_id, trait = NULL, backend = NULL,
                                 progress = NULL, timeout = 3600) {
  deadline <- scoring_deadline(timeout)
  report_progress <- scoring_work_progress(progress, "Prepared scoring preview")
  if (!is.null(report_progress)) report_progress("Checking the original preparation")
  target <- original_scoring_target(run, backend, deadline)
  args <- c("--item-id", assessment_text(item_id, "item_id", 1L, "id"),
            if (!is.null(trait)) c("--trait", assessment_text(trait, "trait", 1L, "id")),
            "--expected-seal", target$seal)
  report <- original_scoring_query(target, c("runs", "preview"), args,
                                   max_bytes = 16L * 1024L^2 + 4096L, timeout = timeout,
                                   on_poll = report_progress, deadline = deadline)$data
  if (!identical(report$prepared_request_preview_version, 1L) ||
      !credential_choice(report$availability, c("exact", "minimal_capture", "withheld")) ||
      (identical(report$availability, "exact") &&
       (!identical(report$preparation_run_id, target$run$run_id) ||
        !all(vapply(c("provider", "endpoint", "model", "mode"), function(field) {
          identical(report[[field]], target$run[[field]])
        }, logical(1))) ||
        !is.list(report$requests) || !length(report$requests) ||
        !all(vapply(report$requests, function(request) {
          prepared_byte_commitment(request$payload) && prepared_byte_commitment(request$prompt) &&
            prepared_bytes_match(request$payload_text, request$payload) &&
            prepared_bytes_match(request$prompt_text, request$prompt) &&
            (is.null(request$gemini_named_cache) ||
               valid_gemini_cache_preview(request$gemini_named_cache, target$run, request$prompt_text))
        }, logical(1)))))) original_scoring_error(target$run)
  if (!is.null(report_progress)) report_progress("Prepared request verified")
  report
}

valid_gemini_cache_preview <- function(cache, route, prompt_text, ttl_seconds = NULL) {
  if (!identical(route$provider, "gemini") || !identical(route$endpoint, "models.generate_content") ||
      !result_has_fields(cache, c("version", "protected_prefix", "ttl_seconds", "final_provider_wire")) ||
      !identical(cache$version, 1L) || !prepared_byte_commitment(cache$protected_prefix) ||
      !result_count(cache$ttl_seconds) || cache$ttl_seconds <= 0 ||
      (!is.null(ttl_seconds) && cache$ttl_seconds != ttl_seconds) ||
      !identical(cache$final_provider_wire, "deferred_until_cache_binding")) return(FALSE)
  bytes <- charToRaw(enc2utf8(prompt_text))
  prefix <- cache$protected_prefix
  prefix$byte_length > 0 && prefix$byte_length < length(bytes) &&
    identical(digest::digest(bytes[seq_len(prefix$byte_length)], algo = "sha256", serialize = FALSE),
              prefix$sha256)
}

original_scoring_run <- function(run) {
  is.list(run$original_live) && identical(run$original_live$reference_version, 1L)
}

original_scoring_diagnostic <- function(command, error) {
  if (identical(command, "runs prepare") && identical(error$category, "unsupported_capability")) {
    native <- c("Native output is unavailable for this provider, model, schema and settings.",
                "Native output requires reviewed exact-scope qualification.",
                "The reviewed native output scope excludes this assessment shape.")
    if (is.character(error$message) && length(error$message) == 1L && error$message %in% native) {
      return(error$message)
    }
  }
  original_key <- "Continue this original generative live run with its original provider credential."
  if (identical(command, "runs start") && identical(error$category, "validation") &&
      identical(error$message, original_key)) original_key
}

original_scoring_route <- function(wire) {
  paste(wire$provider, wire$endpoint) %in%
    c("openai responses", "anthropic messages", "gemini models.generate_content")
}

scoring_original_live_wire <- function(wire) {
  wire$execution$original_only <- TRUE
  wire
}

original_scoring_error <- function(run) {
  stop(errorCondition(
    "The original generative run reference or staged configuration could not be verified.",
    class = "rubricllm_run_identity_error", run = run
  ))
}

original_scoring_target <- function(run, backend, deadline = NULL) {
  run <- scoring_saved_handle(run, backend)
  if (!original_scoring_run(run)) original_scoring_error(run)
  target <- scoring_lifecycle_target(run, backend, inspect = TRUE, deadline = deadline)
  target$seal <- verify_original_scoring_reference(run, target$status)
  target
}

scoring_live_store <- function(run) run$original_live$catalog %||% run$store

original_scoring_query <- function(target, command, extra = character(), max_bytes = 1024L * 1024L,
                                   timeout = 30, on_poll = NULL, deadline = NULL) {
  run <- target$run
  process <- run_backend_process(
    target$backend$executable,
    c(command, "--run", run$run_id, "--store", scoring_live_store(run), extra, "--json"),
    max_output_bytes = max_bytes, timeout = timeout, on_poll = on_poll, deadline = deadline
  )
  report <- result_json(process$stdout, "Original live response")
  if (!identical(process$status, 0L) || !identical(report$schema_version, 1L) ||
      !identical(report$command, paste(command, collapse = " ")) ||
      !identical(report$status, "ok") || !is.null(report$error) ||
      (!is.null(report$run_id) && !identical(report$run_id, run$run_id))) {
    original_scoring_error(run)
  }
  report
}

validate_original_scoring_wire <- function(wire) {
  if (!identical(wire$schema_version, 3L) || !original_scoring_route(wire) ||
      !credential_choice(wire$execution$mode, live_modes)) {
    scoring_invalid("spec", "requires a supported V3 live route")
  }
}

stage_original_scoring <- function(wire, run_dir, backend, deadline, progress = NULL,
                                    automatic_retry = FALSE, project = NULL) {
  report_progress <- scoring_work_progress(progress, "Scoring preparation")
  if (!is.null(report_progress)) report_progress("Checking the local scoring contract")
  validate_original_scoring_wire(wire)
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- discover_scoring_backend(backend, managed = TRUE, deadline = deadline)
  if (identical(wire$execution$cache_policy, "explicit")) {
    features <- backend_ordinary_capabilities(backend, deadline)
    if (!("ordinary-native-live" %in% features &&
          backend_ordinary_cache_feature(wire$provider, "live") %in% features)) {
      scoring_invalid("cache_policy", "explicit caching needs a backend that supports this live route")
    }
  }
  if (!scoring_progress_capability(backend, "generative-original-live-v1", deadline)) {
    managed_backend_error("Use the reviewed JudgmentLLM backend with original generative live execution.")
  }
  automatic_retry <- scoring_value(automatic_retry, "bool", "automatic_retry")
  managed_retry <- scoring_progress_capability(backend, "managed-generative-live-retry-v1", deadline)
  if (automatic_retry && !managed_retry) {
    managed_backend_error("Automatic live retry needs the compatible managed generative backend.")
  }
  study_fingerprint <- scoring_study_fingerprint(wire, automatic_retry)
  if (!managed_retry) wire <- scoring_original_live_wire(wire)
  if (!is.null(report_progress)) report_progress("Staging the original inputs")
  run <- stage_scoring_run(wire, run_dir, backend, run_id = new_scoring_run_id(),
                           progress = report_progress, deadline = deadline,
                           study_fingerprint = study_fingerprint, live_managed_retry = managed_retry,
                           project = project)
  config <- file.path(run$store, "scoring.json")
  if (!is.null(report_progress)) report_progress("Sealing the original requests")
  remaining <- scoring_remaining_time(deadline, run)
  status <- scoring_lifecycle_call(c("runs", "prepare"), run, backend,
                                  extra = c("--config", config, if (automatic_retry) "--automatic-retry"),
                                  timeout = remaining,
                                  on_poll = report_progress, deadline = deadline)
  run <- save_original_scoring_seal(run, status)
  if (!is.null(report_progress)) report_progress("Original reference saved")
  run
}

scoring_live_preparation_receipt <- function(run, configuration_sha256, backend, managed_retry) {
  run$managed_backend_payload_sha256 <- backend$managed$package_payload_sha256
  run$original_live <- list(reference_version = 1L, configuration_file_sha256 = configuration_sha256,
                            source_manifest_sha256 = NULL)
  if (managed_retry) run$original_live$catalog <- file.path(run$store, "authority")
  run
}

restore_scoring_live_receipt <- function(run, project, wire, deadline) {
  backend <- project$backend
  authority <- c("authority", "authority.sqlite3", "authority-v1.json", "registry.sqlite3", "authority.lock")
  if (!identical(project$location$state, "reserved") || !is.null(project$location$seal) ||
      !is.null(run$managed_backend_payload_sha256) || !identical(run$outcome, "unknown") ||
      !is.null(run$run_status) || !is.null(run$exit_status) || !is.null(run$counts) ||
      !result_sha256(run$run_id) || !identical(run$backend_version, backend$version) ||
      any(authority %in% list.files(run$store, all.files = TRUE)) ||
      !all(vapply(c("provider", "endpoint", "model"), function(field) {
        identical(wire[[field]], run[[field]])
      }, logical(1))) || !identical(wire$execution$mode, run$mode)) original_scoring_error(run)
  config <- scoring_verify_staged_configuration(run)
  staged <- result_json(rubric_read_text(config, "Saved preparation"), "Saved preparation")
  managed_retry <- scoring_progress_capability(backend, "managed-generative-live-retry-v1", deadline)
  if (identical(isTRUE(staged$execution$original_only), managed_retry)) original_scoring_error(run)
  run <- scoring_live_preparation_receipt(run, digest::digest(config, algo = "sha256", file = TRUE),
                                           backend, managed_retry)
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  run
}

reopen_original_scoring_preparation <- function(run, backend, deadline, automatic_retry,
                                                project, wire) {
  if (!is.null(project) && !original_scoring_run(run)) {
    run <- restore_scoring_live_receipt(run, project, wire, deadline)
  }
  if (original_scoring_run(run) && is.null(run$original_live$source_manifest_sha256)) {
    backend <- scoring_run_backend(run, backend, deadline)
    config <- file.path(run$store, "scoring.json")
    if (!identical(digest::digest(config, algo = "sha256", file = TRUE),
                   run$original_live$configuration_file_sha256)) original_scoring_error(run)
    status <- tryCatch(scoring_lifecycle_call(c("runs", "status"), run, backend, deadline = deadline),
      rubricllm_backend_command_error = function(error) {
        if (!identical(error$category, "not_found") ||
            !backend_identity_matches(backend$managed, read_backend_pin(current_managed_backend_role))) stop(error)
        scoring_lifecycle_call(c("runs", "prepare"), run, backend,
          extra = c("--config", config, if (automatic_retry) "--automatic-retry"),
          timeout = scoring_remaining_time(deadline, run), deadline = deadline)
      })
    return(save_original_scoring_seal(run, status))
  }
  target <- original_scoring_target(run, backend, deadline)
  if (is.null(run$original_live$source_manifest_sha256)) {
    return(save_original_scoring_seal(target$run, target$status))
  }
  target$run
}

verify_original_scoring_reference <- function(run, status) {
  ref <- status$data$generative_run
  saved <- run$original_live
  fields <- c("reference_version", "run_id", "store", "mode",
              "source_manifest_sha256", "configuration_file_sha256")
  if (!is.null(saved$catalog)) fields <- c(fields, "managed_live_retry")
  if (!result_has_fields(ref, fields) ||
      !identical(ref$reference_version, 1L) || !identical(ref$run_id, run$run_id) ||
      !live_store_matches(ref, run) || !identical(ref$mode, run$mode) ||
      !identical(isTRUE(ref$managed_live_retry), !is.null(saved$catalog)) ||
      !identical(ref$configuration_file_sha256, saved$configuration_file_sha256) ||
      !result_sha256(ref$source_manifest_sha256) ||
      (!is.null(saved$source_manifest_sha256) &&
       !identical(saved$source_manifest_sha256, ref$source_manifest_sha256))) {
    original_scoring_error(run)
  }
  ref$source_manifest_sha256
}

save_original_scoring_seal <- function(run, status) {
  seal <- verify_original_scoring_reference(run, status)
  if (!identical(status$data$executor_active, FALSE) ||
      !identical(status$data$untouched_original_requests, status$data$planned_requests) ||
      !identical(status$data$attempts, status$data$untouched_original_requests) ||
      !identical(status$data$results, 0L) ||
      !identical(status$data$unresolved_submissions, 0L) ||
      !identical(status$run_status, "submitted")) original_scoring_error(run)
  run$original_live$source_manifest_sha256 <- seal
  run$run_status <- status$run_status
  run$outcome <- "prepared"
  run$exit_status <- 0L
  run$counts <- status$data[live_count_fields]
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  run
}

resume_original_scoring <- function(run, backend, deadline, progress, max_new_requests = NULL) {
  target <- scoring_lifecycle_target(run, backend, deadline = deadline)
  start_original_scoring(target, deadline, progress, max_new_requests)
}

start_original_scoring <- function(target, deadline, progress, max_new_requests = NULL) {
  run <- target$run
  if (is.null(run$original_live$source_manifest_sha256)) {
    run <- save_original_scoring_seal(run, target$status)
  }
  config <- file.path(run$store, "scoring.json")
  if (!isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file") ||
      !identical(digest::digest(config, algo = "sha256", file = TRUE),
                 run$original_live$configuration_file_sha256)) original_scoring_error(run)
  scoring_remaining_time(deadline, run)
  if (target$status$run_status %in% c("completed", "cancelled") &&
      identical(target$status$data$unresolved_submissions, 0L)) return(target$status)
  report_progress <- scoring_work_progress(progress, "Scoring execution")
  display <- NULL
  stream <- isTRUE(progress) || (is.null(progress) && rubric_interactive())
  if (stream && .Platform$OS.type == "unix") display <- scoring_progress_display()
  drain_display <- FALSE
  on.exit(scoring_progress_stop(display, drain_display), add = TRUE)
  callback <- if (!is.null(display)) {
    scoring_progress_reader(display$write_input, preparing = "verifying original inputs",
                            generative_mode = run$mode)
  } else if (stream && .Platform$OS.type == "windows") {
    scoring_progress_reader(function(line) cat(line, file = stderr()),
                            preparing = "verifying original inputs", generative_mode = run$mode)
  }
  if (!is.null(report_progress)) report_progress("Continuing eligible original work")
  remaining <- scoring_remaining_time(deadline, run)
  retain_interruption <- function(e) {
    if (is.null(run$original_live$catalog) ||
        !(inherits(e, c("interrupt", "rubricllm_scoring_interrupted")) ||
          isTRUE(e$exit_status %in% c(130L, -2L)))) return(invisible(NULL))
    run$outcome <- "interrupted"
    run$exit_status <- 130L
    run$category <- "interrupted"
    run$retryable <- FALSE
    suspendInterrupts(tryCatch(
      write_live_handle(run, file.path(run$store, "run-handle.json")),
      error = function(e) NULL
    ))
    invisible(NULL)
  }
  response <- withCallingHandlers(scoring_lifecycle_call(
    c("runs", "start"), run, target$backend, timeout = remaining, stderr_callback = callback,
    deadline = deadline,
    on_poll = if (is.null(callback)) report_progress,
    extra = c("--preparation-seal", run$original_live$source_manifest_sha256,
              if (!is.null(max_new_requests)) {
                c("--max-new-requests", as.character(as.integer(max_new_requests)))
              },
              if (!is.null(callback)) "--progress-jsonl")
  ), interrupt = retain_interruption, error = retain_interruption)
  drain_display <- TRUE
  verify_original_scoring_reference(run, response)
  run$run_status <- response$run_status
  run$outcome <- live_exit_outcome(attr(response, "exit_status"))
  run$exit_status <- attr(response, "exit_status")
  run$counts <- response$data[live_count_fields]
  run["category"] <- list(response$error$category)
  run["retryable"] <- list(response$error$retryable)
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  response
}
