#' Score responses in a live or managed bulk-live JudgmentLLM run
#'
#' @param spec A typed [scoring_spec()] with an explicit provider, endpoint,
#'   model and an explicit execution mode, `"live"` or `"bulk_live"`.
#' @param run_dir Path to a run on a local filesystem, or `NULL` to allocate a
#'   unique private run directory. An explicitly supplied directory's parent
#'   must exist. Keep this directory to inspect the run later.
#' @param backend `NULL` for [rubricllm_backend()] discovery, an executable
#'   path, or a descriptor returned by [rubricllm_backend()].
#' @param api_key Optional explicit key for the selected route. It goes only
#'   in the scoring subprocess environment. The backend resolves credentials.
#' @param timeout Optional positive elapsed limit in seconds. It covers
#'   backend discovery, preparation and execution together. The default
#'   supplies no overall deadline. Provider request timeouts still apply.
#' @param mock_fixture Optional path to a synthetic fixture for the installed
#'   CLI's `--mock-fixture` option on the unbound `mock` / `synthetic` path.
#'   Omit it for sealed Decisions start.
#' @param recovery_safe `NULL` selects saved-run recovery for compatible
#'   generative configurations and installations. Set `TRUE` to require
#'   verified preparation before starting a supported generative or Decisions
#'   run. Set `FALSE` to retain the earlier workflow selection. For a separate
#'   no-send generative preparation use [prepare_scoring_live()].
#' @param progress Logical scalar or `NULL`. The default (`NULL`) requests
#'   progress in interactive R. Use `FALSE` for quiet scoring or `TRUE` to
#'   request it in scripts as well. The reviewed managed backend supports
#'   advisory progress in live and bulk-live modes. Original generative bulk
#'   runs can report physical requests in flight and the observed peak.
#' @return A `rubricllm_run` handle. It records the store, exact character run
#'   ID, backend version, requested route and mode, backend run state, exit
#'   status, and available result counts. A partial handle also inherits from
#'   `rubricllm_partial_run`. Use `read_scoring_run()` to reopen the original from
#'   its project directory.
#' @details With a compatible JudgmentLLM installation, Decisions scoring
#'   prepares offline and records the verified original seal before dispatch. After an
#'   interruption, reopen that directory with [read_scoring_run()] and use
#'   [scoring_status()] to verify the backend reference. Explicit continuation
#'   through [resume_scoring()] uses the verified saved seal. Keep the staged
#'   inputs and original local directory.
#'
#'   The earlier scoring workflow blocks until one backend `run` command returns its
#'   typed scoring receipt. The version probe is credential-free. Scoring with
#'   a real provider can send assessment data and incur charges. Use the `mock`
#'   provider for offline exercises.
#'   Managed bulk-live schedules ordinary live requests with optional
#'   `execution_spec()` concurrency and bulk limits. JudgmentLLM validates
#'   capabilities for the requested mode. Native Batch uses a separate CLI
#'   workflow.
#'
#'   V4 Decisions defaults to one question per request. To let JudgmentLLM
#'   group eligible questions for the same response, set `request_grouping`
#'   to a list with `mode = "auto"` and a positive
#'   `max_questions_per_request`. Use [plan_scoring()] to inspect logical
#'   task and physical request counts before starting. The cap is the maximum
#'   questions in a request. Read logical attempts
#'   with [read_rubric_results()] and supported physical evidence bundles
#'   with [read_rubric_audit()].
#'
#'   Use the `scoring_receipt_progress_backend` wheel in `compatibility.json`
#'   for ordinary grouped OpenAI Decisions progress. The selected executable
#'   must advertise receipt-compatible progress. Summaries go to the process's
#'   standard error and may be dropped when that output is busy or closed.
#'   Ordinary live reports phase changes. Managed bulk-live can also report the
#'   first committed result group and later commits at least ten seconds apart.
#'   JudgmentLLM sets this cadence independently of provider and scheduler timing.
#'
#'   The default uses saved-run recovery for V3 Responses, Messages and
#'   Gemini Developer requests with cache off and a configured provider key
#'   when the selected backend advertises the saved workflow. Verification
#'   and preparation failures stop before dispatch. An earlier console that
#'   lacks the workflow keeps its earlier execution path and reports the
#'   choice before running. A supplied `api_key` or `mock_fixture` also
#'   selects the earlier workflow, subject to its usual restrictions. Set
#'   `recovery_safe = TRUE` to require the saved workflow and use the original
#'   configured provider key for continuation. [prepare_scoring_live()]
#'   stages a run for separate inspection and execution.
#'   [read_scoring_live_results()] reopens a verified cut and its usage.
#'
#'   V4 Decisions with `recovery_safe = TRUE` requires explicit request grouping in `"live"`
#'   or `"bulk_live"` and the installed Linux receipt-sync helper on
#'   persistent local storage. Receipt synchronization was verified on ext4.
#'   Use the verified `jev_decisions_results_backend` wheel in
#'   `compatibility.json` for OpenAI Decisions, Gemini Developer Decisions
#'   `gemini-decision-1` or TypeSafe Jev `typesafe` / `systemone` on
#'   `jev-1.14.0`. One console supports explicit `"single"` and eligible
#'   `"auto"` grouping, sealed start and recovery, and verified result
#'   publication and reopening. Calling this function starts execution
#'   with the session's configured provider credential, including from Rscript.
#'   Configure `TYPESAFE_API_KEY` for Jev. Omit `api_key` and `mock_fixture`.
#'   Preparation and identity checks are credential-free. JudgmentLLM verifies
#'   and starts the original preparation without a separate approval artifact.
#'   Earlier OpenAI and Gemini result pins remain usable for their routes.
#'   The earlier `grouped_decisions_backend` wheel supports stock mock execution
#'   and local OpenAI preparation for `"auto"` grouping.
#'   Older builds support local preparation for eligible grouped Gemini
#'   runs with `outcome = "prepared"`. Bound Jev requires the reviewed
#'   Jev payload before staging. Unsupported configurations and synchronization
#'   failures stop the bound path before dispatch. The reviewed managed
#'   backend can report recovery-safe progress for each eligible route.
#'
#'   After a lost reply, keep the original store and inputs. In a fresh R
#'   session, inspect the original preparation with [scoring_status()] and use
#'   [resume_scoring()] for bound OpenAI, Gemini, Jev or stock mock recovery
#'   with the corresponding wheel. The saved identity and seal
#'   bind recovery to the same run. Uncertain submissions stay with the
#'   original attempts.
#'   Read `counts$pending_tasks` for logical work still outstanding and
#'   `counts$unresolved_submissions` for physical submissions with unknown
#'   outcomes. `counts$unsuccessful_results` counts recorded result rows.
#'
#'   Relative source paths refer to the working directory at submission. The
#'   explicit `run_dir` controls the backend store, taking precedence over
#'   `spec$output_path` for that purpose.
#'
#'   The directory holds `run-handle.json`, the staged `scoring.json`, and
#'   JudgmentLLM's own durable files. Protect it as assessment data and keep the
#'   original source files referenced by the configuration. The handle records
#'   the outcome of this call and opening it performs no backend operation.
#'   Keep the executable run in its original location. For research results
#'   saved as a portable export, use [read_rubric_results()] on the exported
#'   files after copying or moving them.
#'
#'   A completed or partial submission returns its handle. Check `outcome`,
#'   `run_status`, and `counts` before analyzing results. A backend rejection or
#'   failure raises `rubricllm_backend_command_error` with `run`, `exit_status`,
#'   `category` and `retryable`. An interrupted call raises
#'   `rubricllm_scoring_interrupted`. Process and protocol errors also carry the
#'   `run` reference once the store is staged. If no compatible final response
#'   arrives, the saved outcome stays `"unknown"` and the run ID can be `NULL`.
#'   Inspect or recover the original store. A local interruption
#'   or timeout does not establish a provider outcome.
#' @seealso [validate_scoring()], [scoring_status()], [read_rubric_results()]
#' @param automatic_retry Opt in to supported managed automatic retry. The default is off.
#' @export
score_responses <- function(spec, run_dir = NULL, backend = NULL, api_key = NULL,
                            timeout = NULL, mock_fixture = NULL, recovery_safe = NULL,
                            progress = NULL, automatic_retry = FALSE) {
  automatic_retry <- scoring_value(automatic_retry, "bool", "automatic_retry")
  deadline <- scoring_deadline(timeout)
  wire <- scoring_wire(spec, rebase = TRUE)
  mode <- wire$execution$mode
  if (!credential_choice(mode, live_modes)) {
    scoring_invalid("execution.mode", "must be explicitly set to 'live' or 'bulk_live'")
  }
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  if (!is.null(recovery_safe)) recovery_safe <- scoring_value(recovery_safe, "bool", "recovery_safe")
  if (isTRUE(recovery_safe) && (!is.null(api_key) || !is.null(mock_fixture))) {
    if (identical(wire$schema_version, 3L)) {
      scoring_invalid("credentials", "use the configured credential for sealed V3 execution")
    }
    stop("Bound Decisions uses configured session credentials. Omit api_key and mock_fixture.",
         call. = FALSE)
  }
  if (isTRUE(recovery_safe) && identical(wire$schema_version, 4L)) {
    validate_grouped_decisions_wire(wire)
  }
  fixture_args <- live_fixture_args(wire, mock_fixture)
  provider <- if (wire$provider != "mock") wire$provider
  if (!is.null(api_key)) api_key <- validate_explicit_backend_key(provider, api_key)
  original_backend <- backend
  run_dir <- scoring_study_location(run_dir)
  project <- if (
    (identical(wire$schema_version, 3L) && original_scoring_route(wire) && is.null(api_key) ||
       identical(wire$schema_version, 4L) && grouped_decisions_route(wire) && wire$provider != "mock") &&
      is.null(mock_fixture) && !identical(recovery_safe, FALSE)
  ) {
    scoring_project_location(run_dir, backend, TRUE, deadline, allow_ordinary = function(selected) {
      (is.null(recovery_safe) || identical(wire$schema_version, 4L)) && !automatic_retry &&
        !identical(wire$execution$cache_policy, "explicit") &&
        scoring_ordinary_backend_identity(selected, deadline) &&
        (identical(wire$schema_version, 4L) ||
           !scoring_progress_capability(selected, "generative-original-live-v1", deadline))
    })
  }
  if (!is.null(project)) {
    run_dir <- project$location$workspace
    backend <- project$backend
    lock <- scoring_preparation_lock(run_dir, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  if (!is.null(project)) wire <- scoring_snapshot_project_sources(wire, run_dir,
    retain = !file.exists(file.path(run_dir, "scoring-study.json")))
  reused_storage <- !is.null(project) && scoring_recover_unstarted_stage(
    run_dir, backend, scoring_study_fingerprint(wire, automatic_retry), deadline)
  if (dir.exists(run_dir) && !reused_storage) {
    saved <- scoring_matching_study(run_dir, wire, automatic_retry, original_backend)
    if (wire$schema_version == 3L && original_scoring_route(wire) &&
        (original_scoring_run(saved) || !identical(saved$outcome, "completed"))) {
      saved <- reopen_original_scoring_preparation(saved, original_backend, deadline, automatic_retry,
                                                   project, wire)
    }
    if (grouped_decisions_handle(saved) && !result_sha256(saved$source_manifest_sha256)) {
      if (is.null(project) && !valid_grouped_decisions_identity(saved$preparation_identity)) {
        grouped_decisions_identity_error(saved)
      }
      backend <- scoring_run_backend(saved, original_backend, deadline)
      managed_pending <- !is.null(project) && !isTRUE(project$existing_only) &&
        identical(saved$outcome, "unknown") &&
        backend_identity_matches(backend$managed, read_backend_pin(current_managed_backend_role))
      status <- tryCatch(scoring_lifecycle_call(c("runs", "status"), saved, backend, deadline = deadline),
        rubricllm_backend_command_error = function(e) {
          if (!managed_pending || !identical(e$category, "not_found")) stop(e)
          NULL
        })
      saved <- if (is.null(status)) {
        scoring_verify_staged_configuration(saved)
        seal_grouped_decisions_run(saved, backend, common = TRUE, deadline = deadline)$run
      } else prove_grouped_decisions(saved, backend, status = status, deadline = deadline)$run
    }
    saved <- scoring_publish_project(project, saved, deadline)
    message("The original scoring run already exists. Use resume_scoring() to continue it.")
    return(saved)
  }
  if (is.null(recovery_safe) && identical(wire$schema_version, 3L) && original_scoring_route(wire) &&
             (wire$execution$cache_policy %||% "off") %in% c("off", "explicit") &&
             is.null(api_key) && is.null(mock_fixture)) {
    if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
    backend <- ordinary_scoring_backend(backend, deadline)
    recovery_safe <- scoring_progress_capability(backend, "generative-original-live-v1", deadline)
    if (identical(wire$execution$cache_policy, "explicit") && !recovery_safe) {
      scoring_invalid("cache_policy", "explicit caching needs the original saved-run backend")
    }
    if (!recovery_safe) {
      message("The selected backend uses the earlier generative workflow. Use a reviewed backend with saved-run recovery to preserve the original preparation before dispatch.")
    }
  }
  if (isTRUE(recovery_safe)) {
    if (identical(wire$schema_version, 3L)) {
      run <- stage_original_scoring(wire, run_dir, backend, deadline, progress, automatic_retry, project)
      run <- scoring_publish_project(project, run, deadline)
      resume_original_scoring(run, backend, deadline, progress)
      saved <- read_scoring_run(run$store, backend)
      attr(saved, "project_location") <- attr(run, "project_location")
      return(saved)
    }
    if (automatic_retry) scoring_invalid("automatic_retry", "requires managed generative live execution")
    return(score_grouped_decisions(wire, run_dir, backend, api_key,
                                   timeout, mock_fixture, progress, deadline = deadline,
                                   project = project, reused_storage = reused_storage))
  }
  if (automatic_retry) scoring_invalid("automatic_retry", "requires managed generative live execution")
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- if (identical(wire$schema_version, 4L) && grouped_decisions_route(wire)) {
    ordinary_scoring_backend(backend, deadline)
  } else if (is.null(deadline)) {
    rubricllm_backend(backend)
  } else {
    discover_scoring_backend(backend, deadline = deadline)
  }
  if (!identical(recovery_safe, FALSE) && identical(wire$schema_version, 4L) &&
      grouped_decisions_route(wire) &&
      common_study_backend(backend, deadline)) {
    fingerprint <- scoring_study_fingerprint(wire)
    if (is.null(wire$execution$request_grouping)) {
      wire$execution$request_grouping <- list(mode = "single")
    }
    if (identical(wire$provider, "mock") && identical(wire$execution$request_grouping$mode, "single")) {
      # Bound synthetic preparation accepts auto grouping. A cap of one
      # preserves the requested one-question-per-request schedule.
      wire$execution$request_grouping <- list(mode = "auto", max_questions_per_request = 1L)
    }
    return(score_grouped_decisions(wire, run_dir, backend, api_key, timeout,
                                   mock_fixture, progress, common = TRUE, deadline = deadline,
                                   study_fingerprint = fingerprint, project = project,
                                   reused_storage = reused_storage))
  }
  env <- backend_credential_env(provider, api_key)
  run <- stage_scoring_run(wire, run_dir, backend, deadline = deadline, project = project)
  store <- run$store
  config <- file.path(store, "scoring.json")
  handle_path <- file.path(store, "run-handle.json")

  args <- c("run", "--config", config, "--store", store, fixture_args, "--json", "--scoring-receipt")
  display <- NULL
  drain_display <- FALSE
  on.exit(scoring_progress_stop(display, drain_display), add = TRUE)
  run <- tryCatch({
    if (scoring_progress_supported(wire, backend, progress, deadline = deadline)) {
      # Keep the handle reachable by on.exit even if launch is interrupted.
      suspendInterrupts(display <- scoring_progress_display())
    }
    process <- if (is.null(display)) {
      run_backend_process(backend$executable, args, timeout = scoring_remaining_time(deadline, run),
                          env = env, deadline = deadline)
    } else {
      run_backend_process(backend$executable, c(args, "--progress-jsonl"),
                          timeout = scoring_remaining_time(deadline, run), env = env,
                          stderr_callback = scoring_progress_reader(display$write_input), deadline = deadline)
    }
    keys <- env[intersect(backend_key_variables[[wire$provider]], names(env))]
    live_run_outcome(process, run, keys[nzchar(keys)])
  },
    rubricllm_backend_process_error = function(e) {
      e$run <- run
      stop(e)
    },
    interrupt = function(e) {
      stop(errorCondition("Scoring was interrupted. Inspect the original store.",
                          class = c("rubricllm_scoring_interrupted", "interrupt"), run = run))
    }
  )
  write_live_handle(run, handle_path)
  drain_display <- TRUE
  if (run$outcome %in% c("failed", "interrupted")) {
    kind <- if (run$outcome == "interrupted") "rubricllm_scoring_interrupted"
    stop(errorCondition(
      sprintf("JudgmentLLM run returned %s (exit %d). Inspect the original store and configuration.",
              run$category, run$exit_status),
      class = c(kind, "rubricllm_backend_command_error"), command = "run", run = run,
      exit_status = run$exit_status, category = run$category, retryable = run$retryable
    ))
  }
  run
}

stage_scoring_run <- function(wire, run_dir, backend, run_id = NULL, bound = FALSE,
                              managed = NULL, progress = NULL, deadline = NULL,
                              study_fingerprint = scoring_study_fingerprint(wire),
                              reused_storage = FALSE, live_managed_retry = NULL, project = NULL) {
  run_dir <- path.expand(scoring_value(run_dir, "path", "run_dir"))
  scoring_remaining_time(deadline)
  if (!is.null(managed) &&
      !backend_identity_matches(managed, read_backend_pin(current_managed_backend_role))) {
    scoring_managed_upgrade()
  }
  if (!reused_storage) {
    if (is.null(project) && is.null(managed) && is.null(live_managed_retry)) {
      scoring_claim_ordinary_stage(run_dir, backend, deadline)
    } else {
      if (is.null(project) && wire$provider != "mock") scoring_managed_upgrade()
      if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
        stop("Supply a new run directory with an existing parent.", call. = FALSE)
      }
      if (!is.null(managed)) initialize_managed_scoring_store(backend, run_dir, deadline)
    }
  }
  store <- normalizePath(run_dir, winslash = "/", mustWork = TRUE)
  run <- scoring_run(list(
    schema_version = if (bound) 2L else 1L, store = store, backend_version = backend$version,
    provider = wire$provider, endpoint = wire$endpoint, model = wire$model, mode = wire$execution$mode,
    run_id = run_id, run_status = NULL, outcome = "unknown", exit_status = NULL,
    category = NULL, retryable = NULL, counts = NULL
  ))
  if (!is.null(managed)) run$managed_backend_payload_sha256 <- managed$package_payload_sha256
  if (identical(run$mode, "batch_native")) {
    run["batch"] <- list(NULL)
  }
  if (bound) run["preparation_identity"] <- list(NULL)
  wire <- stage_scoring_input(wire, store, run, progress, deadline)
  config <- file.path(store, "scoring.json")
  write_live_document(rubric_encode_json(wire), config, run)
  identity <- list(fingerprint = study_fingerprint,
                   configuration_sha256 = digest::digest(config, algo = "sha256", file = TRUE))
  write_live_document(rubric_encode_json(identity), file.path(store, "scoring-study.json"), run)
  if (!is.null(live_managed_retry)) {
    run <- scoring_live_preparation_receipt(run, identity$configuration_sha256, backend, live_managed_retry)
  }
  write_live_handle(run, file.path(store, "run-handle.json"))
  run
}

live_modes <- c("live", "bulk_live")
new_scoring_run_id <- function() digest::digest(list(tempfile(), Sys.getpid(), Sys.time()), algo = "sha256")

live_run_states <- c("created", "submitted", "running", "completed", "partial", "failed", "cancelled")
live_error_categories <- c("usage", "validation", "unsupported_capability", "not_found",
                           "execution", "partial_completion", "interrupted", "internal")
live_count_fields <- c("planned_tasks", "completed_tasks", "failed_tasks", "cancelled_tasks",
                       "blocked_tasks", "pending_tasks", "attempts", "successful_results",
                       "unsuccessful_results", "unresolved_submissions")
grouped_decisions_count_fields <- c(live_count_fields, "planned_requests")

live_timeout <- function(timeout) {
  if (!result_number(timeout) || timeout <= 0) {
    stop("`timeout` must be a positive finite number of seconds.", call. = FALSE)
  }
}

scoring_elapsed_time <- function() proc.time()[["elapsed"]]

scoring_deadline <- function(timeout) {
  if (is.null(timeout)) return(NULL)
  live_timeout(timeout)
  scoring_elapsed_time() + timeout
}

scoring_remaining_time <- function(deadline, run = NULL) {
  if (is.null(deadline)) return(Inf)
  remaining <- deadline - scoring_elapsed_time()
  if (remaining <= 0) {
    message <- "The requested scoring time limit expired."
    if (!is.null(run)) message <- paste(message, "Inspect the original run.")
    backend_process_error(message,
                          "rubricllm_backend_timeout", run = run)
  }
  remaining
}

live_fixture_args <- function(run, mock_fixture) {
  if (is.null(mock_fixture)) return(character())
  if (!identical(run$provider, "mock") || !identical(run$endpoint, "synthetic")) {
    stop("`mock_fixture` requires the mock/synthetic route.", call. = FALSE)
  }
  path <- scoring_value(mock_fixture, "path", "mock_fixture")
  c("--mock-fixture", normalizePath(path.expand(path), winslash = "/", mustWork = TRUE))
}

live_run_identity <- function(id, status) {
  valid_id <- result_string(id) && grepl("\\A[A-Za-z0-9][A-Za-z0-9._-]*\\z", id, perl = TRUE)
  if (is.null(status)) return(is.null(id) || valid_id)
  valid_id && credential_choice(status, live_run_states)
}

live_object <- function(x) is.list(x) && !is.null(names(x)) && !anyDuplicated(names(x))

live_run_scope <- function(artifacts, data, run) {
  if (!live_object(artifacts) || !live_object(data)) return(FALSE)
  live_store_matches(artifacts, run) && identical(data[["task_kind"]], "rubric") &&
    is.null(data[["batch"]]) &&
    all(vapply(c("provider", "endpoint", "model"), function(field) {
      identical(data[[field]], run[[field]])
    }, logical(1))) && live_counts(data[intersect(live_count_fields, names(data))])
}

live_store_matches <- function(artifacts, run) {
  store <- artifacts[["store"]]
  if (.Platform$OS.type == "windows" && result_string(store)) store <- chartr("\\", "/", store)
  identical(store, scoring_live_store(run))
}

live_flag <- function(x) identical(x, TRUE) || identical(x, FALSE)

live_exit_outcome <- function(exit_status) {
  if (is.null(exit_status)) return("unknown")
  if (!result_count(exit_status)) return(NULL)
  switch(as.character(exit_status), `0` = "completed", `3` = "partial",
         `130` = "interrupted", `1` = , `2` = "failed")
}

live_counts <- function(x) {
  result_has_fields(x, live_count_fields) && all(vapply(live_count_fields, function(field) {
    result_count(x[[field]]) || (field %in% c("planned_tasks", "pending_tasks") && is.null(x[[field]]))
  }, logical(1)))
}

scoring_run <- function(x) {
  structure(x, class = c(if (x$outcome == "partial") "rubricllm_partial_run", "rubricllm_run"))
}

write_live_document <- function(json, path, run) {
  write_live_file(path, run, function(staged) writeLines(enc2utf8(json), staged, useBytes = TRUE))
}

write_live_file <- function(path, run, write) {
  staged <- tempfile(".rubricllm-", tmpdir = dirname(path))
  on.exit(unlink(staged))
  tryCatch({
    write(staged)
    fs::file_move(staged, path)
  }, rubricllm_backend_timeout = function(e) stop(e), error = function(e) {
    stop(errorCondition("Could not save scoring metadata in the run directory.",
                        class = "rubricllm_run_storage_error", run = run))
  })
}

write_live_handle <- function(run, path) {
  document <- unclass(run)
  if (grouped_decisions_handle(run)) document$source_manifest_sha256 <- NULL
  json <- jsonlite::toJSON(document, auto_unbox = TRUE, null = "null", digits = NA)
  if (nchar(json, type = "bytes") >= scoring_handle_max_bytes) {
    stop(errorCondition("Scoring metadata exceeds the run handle size limit. Inspect the original store.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  write_live_document(json, path, run)
}

scoring_handle_max_bytes <- 1048576L

#' @rdname score_responses
#' @export
read_scoring_run <- function(run_dir, backend = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  invalid <- function() {
    stop(errorCondition("Expected a compatible run-handle.json in the original run directory.",
                        class = "rubricllm_run_storage_error"))
  }
  wrong_location <- function() {
    stop(errorCondition(
      paste("The saved run records a different original location.",
            "Reopen it in its original directory if available.",
            "Use read_rubric_results() for supported portable exports."),
      class = c("rubricllm_run_location_mismatch", "rubricllm_run_storage_error")
    ))
  }
  incompatible <- function() {
    stop(errorCondition("This version of rubricLLM cannot read the saved run handle format.",
                        class = c("rubricllm_run_format_unsupported", "rubricllm_run_storage_error")))
  }
  run_dir <- path.expand(scoring_value(run_dir, "path", "run_dir"))
  project <- scoring_project_location(run_dir, backend)
  if (!is.null(project)) run_dir <- project$location$workspace
  store <- tryCatch(normalizePath(run_dir, winslash = "/", mustWork = TRUE), error = function(e) invalid())
  run <- read_scoring_run_file(file.path(store, "run-handle.json"), store, invalid,
                               wrong_location, incompatible)
  if (run$mode == "batch_native") return(read_scoring_batch_handle(run, invalid))
  bound <- grouped_decisions_handle(run)
  if (bound) {
    outcome_path <- file.path(store, "run-outcome.json")
    # The launch outcome is optional. An incomplete outcome after a crash
    # must leave the original receipt available for proof-based recovery.
    outcome <- read_scoring_run_file(outcome_path, store, function() NULL)
    if (!is.null(outcome)) {
      identity <- c(scoring_identity_fields, "preparation_identity")
      if (!identical(run[identity], outcome[identity])) invalid()
      run <- outcome
    }
  }
  prepared <- (bound || original_scoring_run(run)) && identical(run$outcome, "prepared")
  if (prepared) {
    if (!identical(run$exit_status, 0L) || !identical(run$run_status, "submitted")) invalid()
  } else if (!identical(run$outcome, live_exit_outcome(run$exit_status))) invalid()
  if (is.null(run$run_status)) {
    if (!is.null(run$counts) || run$outcome %in% c("completed", "partial")) invalid()
  } else if (bound) {
    if (!grouped_decisions_counts(run$counts)) invalid()
  } else if (!live_counts(run$counts)) invalid()
  if (run$outcome %in% c("completed", "unknown", "prepared")) {
    if (!is.null(run$category) || !is.null(run$retryable)) invalid()
  } else if (!credential_choice(run$category, scoring_receipt_error_categories) || !live_flag(run$retryable)) invalid()
  if (bound) run <- read_grouped_decisions_receipt(run, invalid)
  scoring_run(run)
}

read_scoring_run_file <- function(path, store, invalid, wrong_location = invalid,
                                  incompatible = invalid) {
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (!isTRUE(info$type == "file") || !isTRUE(info$size <= scoring_handle_max_bytes)) return(invalid())
  run <- tryCatch(jsonlite::parse_json(rubric_read_text(path, "Run handle")), error = function(e) invalid())
  if (live_object(run) && result_count(run[["schema_version"]]) &&
      !run[["schema_version"]] %in% c(1L, 2L)) return(incompatible())
  fields <- c("schema_version", "store", "backend_version", "provider", "endpoint", "model", "mode",
              "run_id", "run_status", "outcome", "exit_status", "category", "retryable", "counts")
  if (is.list(run) && identical(run[["mode"]], "batch_native")) fields <- c(fields, "batch")
  bound <- is.list(run) && grouped_decisions_handle(run)
  ordinary <- is.list(run) && ordinary_decisions_handle(run)
  original <- is.list(run) && original_scoring_run(run)
  if ("managed_backend_payload_sha256" %in% names(run)) {
    fields <- c(fields, "managed_backend_payload_sha256")
  }
  if (bound) fields <- c(fields, "preparation_identity")
  if (ordinary) fields <- c(fields, "decisions_reference_version", "ordinary_store_identity")
  if (original) fields <- c(fields, "original_live")
  if (!result_has_fields(run, fields) ||
      (!bound && !identical(run$schema_version, 1L)) ||
      (bound && (!grouped_decisions_route(run) || !credential_choice(run$mode, live_modes))) ||
      !result_string(run$store) || !fs::is_absolute_path(run$store) ||
      !credential_choice(run$mode, c(live_modes, "batch_native")) ||
      !all(vapply(run[c("backend_version", "provider", "endpoint", "model")],
                  function(x) result_string(x) && nzchar(x), logical(1))) ||
      !live_run_identity(run$run_id, run$run_status) ||
      !result_string(run$outcome)) return(invalid())
  if (!identical(run$store, store)) return(wrong_location())
  if ("managed_backend_payload_sha256" %in% names(run) &&
      !result_sha256(run$managed_backend_payload_sha256)) return(invalid())
  if (original && (
      !original_scoring_route(run) || !run$mode %in% live_modes || is.null(run$run_id) ||
      !result_sha256(run$managed_backend_payload_sha256) ||
      !result_has_fields(run$original_live,
                         c("reference_version", "configuration_file_sha256", "source_manifest_sha256",
                           if (!is.null(run$original_live$catalog)) "catalog")) ||
      (!is.null(run$original_live$catalog) &&
       !identical(run$original_live$catalog, file.path(store, "authority"))) ||
      !result_sha256(run$original_live$configuration_file_sha256) ||
      (!is.null(run$original_live$source_manifest_sha256) &&
       !result_sha256(run$original_live$source_manifest_sha256)) ||
      (!identical(run$outcome, "unknown") && is.null(run$original_live$source_manifest_sha256))
  )) return(invalid())
  if (ordinary) {
    if (bound || !grouped_decisions_route(run) || !run$mode %in% live_modes ||
        !scoring_receipt_run_id(run$run_id)) return(invalid())
    identity <- ordinary_decisions_store_identity(store)
    if (is.null(identity) || !identical(run$ordinary_store_identity, identity)) {
      ordinary_decisions_location_error()
    }
  }
  run
}

#' @rdname score_responses
#' @param x A scoring handle.
#' @param ... Additional arguments (unused).
#' @export
print.rubricllm_run <- function(x, ...) {
  cat("<rubricllm_run>", x$outcome, "\n")
  cat("Mode", x$mode, "\n")
  if (!is.null(x$run_id)) cat("Run ID", x$run_id, "\n")
  if (!is.null(x$run_status)) cat("Backend state", x$run_status, "\n")
  if (batch_anthropic_waves(x)) {
    cat(batch_original_job_count(x), "original Messages Batch jobs\n")
    jobs <- x$batch[["original_jobs"]]
    if (length(jobs)) print(table(vapply(jobs, `[[`, "", "state")))
  }
  cat("Store", x$store, "\n")
  invisible(x)
}
