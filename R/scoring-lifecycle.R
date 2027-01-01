#' Inspect or control a saved scoring run
#'
#' Inspect the original run locally with `scoring_status()`. Resume when
#' you intend to send eligible work using the original provider account.
#' A local stop and a provider cancellation are separate operations.
#'
#' @param run A [rubricllm_run][read_scoring_run] handle or the path to its
#'   original run directory.
#' @param backend `NULL` for [rubricllm_backend()] discovery, an executable
#'   path, or a descriptor returned by [rubricllm_backend()].
#' @param api_key Optional explicit key for the original route. It goes only
#'   in the resume or cancel subprocess environment. Use the original provider/account
#'   context for recovery.
#' @param timeout Optional positive elapsed limit in seconds for discovery,
#'   verification and continuation together. The default supplies no overall
#'   deadline for continuation. Provider request timeouts still apply.
#' @param mock_fixture Original synthetic fixture file, if supplied to
#'   [score_responses()].
#' @param retry_task_ids Optional character vector of distinct task IDs from
#'   an explicit results export. Select members of one original request
#'   on the `mock` / `synthetic` route in ordinary live mode.
#' @param retry_id Stable retry-operation ID, required with `retry_task_ids`.
#'   Reuse the same ID and selection to recover that operation.
#' @param allow_completed Logical. Use `TRUE` to authorize retrying selected
#'   tasks that already completed. `TRUE` requires `retry_task_ids`.
#' @param use_frozen_snapshot Logical. Use `TRUE` to authorize the backend to
#'   restore the sealed configuration from verified original full-capture
#'   snapshots without loading the staged configuration. Minimal capture
#'   requires ordinary resume with the unchanged original sources.
#' @param progress Logical scalar or `NULL`, which shows progress by
#'   default in interactive sessions. Use `TRUE` in scripts or `FALSE` to
#'   suppress progress messages. Supported generative runs may show in-flight
#'   physical requests.
#' @param max_new_requests Optional positive integer for a sealed generative
#'   run. Pause after admitting at most this many new physical requests in
#'   this call. Reconcile the original store before explicitly continuing.
#' @return For status, resume, local stop and cancel, the version-1 CLI control
#'   envelope with `backend_version` and `exit_status` attributes. When the
#'   saved receipt lacks an ID, `scoring_status()` can return a list with
#'   `candidate_run_id` and its control envelope in `candidate_status`. Resume
#'   can return `status = "partial"` with unresolved work. Inspect
#'   `data$unresolved_submissions`, `data$submission_certainty`,
#'   `data$executor_active` and `data$recovery_required` alongside
#'   `run_status`. The saved handle remains the receipt of the original launch.
#'   For Gemini named caching, `data$gemini_cache_usage`, when available,
#'   reports confirmed resources, unresolved and rejected creation attempts,
#'   and any creation intents proven to remain unsent. It also reports prefix
#'   tokens and estimated storage token-seconds when available. Actual charges
#'   can remain unknown. Keep the saved run if cache creation is unresolved.
#' @details `scoring_status()` reads committed local state without credentials
#'   or the original assessment files. If the launch outcome is unknown or
#'   interrupted and the receipt lacks an ID, status can show the sole matching
#'   record in the dedicated store as a candidate. A failed receipt without an ID
#'   signals `rubricllm_run_identity_error` before backend lookup.
#'   For native Batch, status reads the original preparation's local snapshot
#'   and reports the backend's counts in `data$batch`. After a lost prepare
#'   response, it can save a preparation receipt for the exact preassigned ID
#'   when the backend verifies the seal and reports no submissions. See
#'   [prepare_scoring_batch()] for the Batch handle and accepted job IDs.
#'
#'   A candidate is read-only. Resume and stop require the original ID in
#'   the saved launch receipt. Store membership and a matching route alone
#'   cannot establish that identity.
#'
#'   For bound Decisions, status and recovery verify the original
#'   preparation identity and seal before using the run. Status is read-only
#'   and does not require receipt synchronization. If R saved the original
#'   seal before the call was interrupted, reopen the original directory in
#'   a fresh R session to verify the run. An unverifiable preparation signals
#'   `rubricllm_run_identity_error` and requires reconciliation. Stock mock
#'   and supported OpenAI, Gemini and TypeSafe Jev Decisions recovery use the same
#'   sealed start. Use the reviewed wheel for the original grouping and the
#'   configured credential for the original provider in the recovery session.
#'   For Gemini and Jev, the seal binds the declared credential source and any account
#'   scope. The backend cannot verify account continuity across sessions. The
#'   backend preserves successful and unresolved sends without creating another
#'   attempt for them. Keep the original inputs and omit `api_key`, `mock_fixture`,
#'   frozen snapshot and explicit retry options in the bound workflow.
#'
#'   `resume_scoring()` uses the original ID and store with the original mode,
#'   grouping and limits. Preserve the staged configuration and source files
#'   for ordinary resume. Explicit snapshot recovery uses the sealed
#'   configuration even if the staged file still exists. Pass the same mock
#'   fixture again if one was used.
#'   Decisions continuation requires the original preparation seal saved
#'   before dispatch. If R stopped before saving it, keep the store for
#'   reconciliation. Start in a new directory only for confirmed unsent work.
#'   Recovery can use the provider and incur charges for eligible unfinished
#'   work. For an explicit retry, JudgmentLLM checks request membership,
#'   eligibility and operation identity, and retains earlier attempts in the
#'   export. An uncertain submission alone confers no retry authority.
#'   Explicit production retries, including OpenAI Decisions, require a
#'   backend check that the credential belongs to the original account.
#'   The reviewed pin lacks this check and R signals
#'   `rubricllm_scoring_retry_unsupported` before starting the CLI.
#'   Explicit managed bulk-live retries signal the same error because the
#'   pinned backend can stall on a synthetic retry.
#'
#'   `stop_scoring()` irreversibly stops new local work for a managed generative
#'   live, bulk-live or Batch run. Call it from a second R session during an
#'   active run. Local stop needs no provider credential and sends no provider
#'   request. Work admitted before the stop can still settle. Ctrl+C or a timeout
#'   interrupts the current call without itself recording a durable stop.
#'   Inspect the original saved run to see what committed. Earlier live and
#'   Decisions handles use their existing idle stop.
#'
#'   `cancel_scoring()` uses the original credential to explicitly request
#'   provider cancellation of verified accepted jobs on managed OpenAI Responses
#'   and Anthropic Messages native Batch. Saving a valid cancellation snapshot
#'   durably stops local scheduling. A busy executor or unsupported route
#'   refuses the request without queuing it. For a busy run, stop locally and
#'   wait for the executor to drain before requesting cancellation. Gemini
#'   Developer Batch supports local stop and original collection. Its remote
#'   cancellation is unavailable.
#'
#'   `data$cancel_pass` reports this invocation's checked set of targets.
#'
#'   - `selected` counts the jobs in the snapshot, up to 128.
#'     `additional_eligible` is true if another eligible job was detected beyond
#'     the snapshot. A false value still allows selected targets to be unfinished.
#'   - `unattempted` counts selected jobs for which no cancellation was sent
#'     before the budget ended, including jobs whose status was already checked.
#'     `read_failed` counts jobs whose provider status could not be verified.
#'     `refused_before_forward` counts jobs with a checked refusal before any
#'     cancellation send. `budget_exhausted` reports that the invocation reached
#'     its execution budget during the pass.
#'   - `skipped_terminal` and `skipped_cancel_pending` count jobs already observed
#'     as terminal or already being cancelled, respectively.
#'   - `acknowledged` counts jobs whose cancellation request the provider acknowledged.
#'     Check the job's later status to establish its terminal outcome.
#'     `unknown` counts requests with unverified outcomes after possible sends.
#'     These unresolved intents are never resent.
#'
#'   A fresh explicit cancellation can address jobs left untouched, status
#'   reads that failed, or newly verified eligible jobs. Collection can recover
#'   late successful results from the original accepted jobs.
#'   See [collect_scoring_batch()] to publish and reopen a named cut.
#'
#'   Command failures carry `run`, `exit_status`, `category`, `retryable`,
#'   and the validated envelope in `response`. Local R interruption raises
#'   `rubricllm_scoring_interrupted` with the run reference. A timeout or missing
#'   control response leaves the operation outcome unknown. Inspect the store
#'   again to get committed state.
#' @param original_job_offset Zero-based local study Batch status cursor.
#'   Use the `next_job_ordinal` returned in the provider's capacity descriptor
#'   to read the next page. The default reads the first page.
#' @seealso [score_responses()], [read_scoring_run()]
#' @export
scoring_status <- function(run, backend = NULL, original_job_offset = 0L) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  run <- scoring_saved_handle(run, backend)
  if (!result_count(original_job_offset) || original_job_offset > .Machine$integer.max) {
    stop("`original_job_offset` must be a nonnegative integer.", call. = FALSE)
  }
  if (run$mode == "batch_native") {
    status <- scoring_batch_status(run, backend, original_job_offset = as.integer(original_job_offset))
    if (interactive()) report_gemini_cache_recovery(status$data)
    if (interactive() && !is.null(status$data$original_progress)) {
      jobs <- status$data$original_progress
      message(sprintf("Batch originals: %d prepared, %d accepted, %d unsubmitted, %d uncertain.",
                      jobs$prepared, jobs$accepted, jobs$unsubmitted, jobs$uncertain))
      message(sprintf("%d observed processing, %d observed terminal, %d accepted awaiting provider status.",
                      jobs$observed_processing, jobs$observed_terminal, jobs$accepted_without_status))
      message(sprintf("%d physical attempts lack a local result.", status$data$batch$missing_members))
      if (isTRUE(status$data$batch$accepted_collection_pending)) {
        message("Accepted jobs still have results to collect locally.")
      }
      if (jobs$previously_capacity_deferred > 0L) {
        message(sprintf("%d originals remain unsubmitted after a recorded local capacity deferral.",
                        jobs$previously_capacity_deferred))
      }
      capacity <- status$data$processing_capacity
      if (!is.null(capacity)) message(sprintf(
        "Configured %s allowance: %s %s. Known local reservations: %s. Known local remaining: %s.",
        capacity$basis, capacity$amount, gsub("_", " ", capacity$unit),
        capacity$known_reserved %||% "unavailable", capacity$known_remaining %||% "unavailable"))
      if (isTRUE(status$data$batch$local_stop) && isTRUE(status$data$executor_active)) {
        message("The active executor is settling work admitted before local stop.")
      }
      cancel <- status$data$batch$managed_cancellation
      if (!is.null(cancel)) {
        message(sprintf("Provider cancel acknowledged for %d job(s). %d request(s) remain unresolved.",
                        cancel$acknowledged, cancel$unresolved))
      }
      if (length(status$data$provider_pressure)) {
        message("A rate-limit response was recorded for an unresolved provider operation. Acceptance remains uncertain.")
      }
      if (jobs$uncertain > 0L) {
        message("Keep this saved run and collect accepted jobs. Reconcile the uncertain operation before submitting replacement work.")
      } else if (isTRUE(status$data$batch$local_stop)) {
        message("Local scheduling stopped. Collect the original jobs to recover available results.")
      } else if (jobs$unsubmitted > 0L) {
        message("After submitting this saved run, use collect_scoring_batch() with wait_seconds and advance_waves = TRUE to advance when capacity is available.")
      }
      return(invisible(status))
    }
    return(status)
  }
  if (original_job_offset != 0L) batch_unsupported("Job paging requires a study Batch run.", run)
  target <- scoring_lifecycle_target(run, backend, inspect = TRUE, allow_unsealed_status = TRUE)
  if (is.null(target$run$run_id)) {
    return(list(candidate_run_id = target$status$run_id, candidate_status = target$status))
  }
  if (interactive()) report_gemini_cache_recovery(target$status$data)
  target$status
}

valid_gemini_cache_usage <- function(usage, provider) {
  if (is.null(usage)) return(TRUE)
  counts <- c("create_intents", "confirmed_resources", "unresolved_creates",
              "rejected_creates", "resources_with_usage", intersect("unsent_creates", names(usage)))
  estimates <- c("confirmed_prefix_tokens", "estimated_storage_token_seconds")
  schema <- intersect("schema_version", names(usage))
  if (!identical(provider, "gemini") ||
      !result_has_fields(usage, c(schema, "usage_version", counts, estimates, "actual_charge_usd")) ||
      (length(schema) && !identical(usage$schema_version, 1L)) ||
      !identical(usage$usage_version, 1L) ||
      !all(vapply(usage[counts], result_count, logical(1))) ||
      !all(vapply(usage[estimates], function(value) is.null(value) || result_count(value), logical(1)))) {
    return(FALSE)
  }
  charge <- usage$actual_charge_usd
  (is.null(charge) || (result_number(charge) && charge >= 0)) &&
    usage$resources_with_usage <= usage$confirmed_resources &&
    sum(usage$confirmed_resources, usage$unresolved_creates, usage$rejected_creates,
        usage$unsent_creates %||% 0L) <= usage$create_intents
}

gemini_cache_recovery_guidance <- function(data) {
  unresolved <- data$gemini_cache_usage$unresolved_creates
  if (!is.null(unresolved) && unresolved > 0) {
    "Gemini cache creation is unresolved and may have incurred a charge. Keep the saved run and reconcile the original creation evidence before continuing."
  }
}

report_gemini_cache_recovery <- function(data) {
  hint <- gemini_cache_recovery_guidance(data)
  if (!is.null(hint)) message(hint)
}

#' @rdname scoring_status
#' @export
resume_scoring <- function(run, backend = NULL, api_key = NULL, timeout = NULL,
                           mock_fixture = NULL, retry_task_ids = NULL, retry_id = NULL,
                           allow_completed = FALSE, use_frozen_snapshot = FALSE, progress = NULL,
                           max_new_requests = NULL) {
  deadline <- scoring_deadline(timeout)
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  completed <- if (!missing(allow_completed)) scoring_value(allow_completed, "bool", "allow_completed")
  retry_args <- scoring_retry_args(retry_task_ids, retry_id, completed)
  frozen_args <- if (!missing(use_frozen_snapshot)) {
    if (scoring_value(use_frozen_snapshot, "bool", "use_frozen_snapshot")) {
      "--use-frozen-snapshot"
    } else {
      "--no-use-frozen-snapshot"
    }
  }
  run <- scoring_saved_handle(run, backend)
  if (!is.null(max_new_requests) &&
      (!original_scoring_run(run) || !result_count(max_new_requests) ||
       max_new_requests < 1 || max_new_requests > .Machine$integer.max)) {
    stop("Supply a positive integer new-request limit for a sealed generative run.", call. = FALSE)
  }
  if (original_scoring_run(run)) {
    if (length(retry_args) || isTRUE(use_frozen_snapshot) ||
        !is.null(mock_fixture) || !is.null(api_key)) {
      stop("Sealed generative continuation uses original requests, original inputs, and the configured credential.",
           call. = FALSE)
    }
    return(resume_original_scoring(run, backend, deadline, progress, max_new_requests))
  }
  if (grouped_decisions_handle(run)) {
    if (!is.null(retry_task_ids) || isTRUE(use_frozen_snapshot) ||
        !is.null(mock_fixture) || !is.null(api_key)) {
      grouped_decisions_unsupported(
        "Bound Decisions recovery uses the original inputs. Omit key, fixture, snapshot and explicit retry options.",
        run
      )
    }
    target <- scoring_lifecycle_target(run, backend, deadline = deadline)
    if (!grouped_decisions_can_start(target$run, target$backend, deadline)) {
      grouped_decisions_unsupported(
        paste(c(
          "Bound production rubric dispatch is unavailable for this route on the selected backend.",
          "The original local preparation is saved.",
          if (gemini_bound_decisions_route(target$run)) decisions_backend_hint(gemini_decisions_backend_roles)
        ), collapse = " "),
        target$run
      )
    }
    return(start_grouped_decisions(target, scoring_remaining_time(deadline, run), progress,
                                   deadline = deadline))
  }
  if (identical(run$mode, "bulk_live") && !is.null(retry_task_ids)) {
    stop(errorCondition("Explicit retry requires an ordinary live run on the reviewed JudgmentLLM pin.",
                        class = "rubricllm_scoring_retry_unsupported", run = run))
  }
  if (identical(run$mode, "live") && !is.null(retry_task_ids) &&
      !(identical(run$provider, "mock") && identical(run$endpoint, "synthetic"))) {
    stop(errorCondition("Explicit production retry requires backend verification of the original provider account. See JudgmentLLM #144.",
                        class = "rubricllm_scoring_retry_unsupported", run = run))
  }
  target <- scoring_lifecycle_target(run, backend, deadline = deadline)
  run <- target$run
  config_args <- if (!use_frozen_snapshot) {
    config <- file.path(run$store, "scoring.json")
    if (!isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file")) {
      stop(errorCondition("Resume requires the original scoring.json in the run directory.",
                          class = "rubricllm_run_storage_error", run = run))
    }
    c("--config", config)
  }
  fixture_args <- live_fixture_args(run, mock_fixture)
  scoring_lifecycle_call("resume", run, target$backend,
                         extra = c(config_args, frozen_args, retry_args, fixture_args),
                         api_key = api_key, timeout = scoring_remaining_time(deadline, run),
                         deadline = deadline)
}

scoring_retry_args <- function(task_ids, retry_id, allow_completed) {
  if (is.null(task_ids)) {
    if (!is.null(retry_id) || isTRUE(allow_completed)) {
      scoring_invalid("retry_task_ids", "is required with retry_id or allow_completed = TRUE")
    }
  } else {
    task_ids <- assessment_text(task_ids, "retry_task_ids", kind = "id")
    if (!length(task_ids)) scoring_invalid("retry_task_ids", "must contain at least one task ID")
    assessment_unique(task_ids, "retry_task_ids")
    if (is.null(retry_id)) scoring_invalid("retry_id", "is required with retry_task_ids")
    retry_id <- scoring_value(retry_id, "id", "retry_id")
  }
  c(if (length(task_ids)) paste0("--retry-task=", task_ids),
    if (!is.null(retry_id)) paste0("--retry-id=", retry_id),
    if (!is.null(allow_completed)) {
      if (allow_completed) "--allow-completed" else "--no-allow-completed"
    })
}

#' @rdname scoring_status
#' @export
stop_scoring <- function(run, backend = NULL) {
  run <- scoring_saved_handle(run, backend)
  if (run$mode == "batch_native") return(scoring_batch_execution_control(run, backend, "stop"))
  target <- scoring_lifecycle_target(run, backend)
  extra <- if (original_scoring_run(run) && scoring_progress_capability(
      target$backend, "managed-execution-controls-v1")) {
    paste0("--expected-seal=", target$status$data$generative_run$source_manifest_sha256)
  }
  status <- scoring_lifecycle_call(c("runs", "cancel"), target$run, target$backend, extra = extra)
  if (length(extra) && !identical(status$data$local_scheduling_stopped, TRUE)) {
    stop(errorCondition("The checked local stop is unavailable. Inspect the original store.",
                        class = "rubricllm_backend_protocol_error", run = run))
  }
  status
}

#' @rdname scoring_status
#' @export
cancel_scoring <- function(run, backend = NULL, api_key = NULL, timeout = NULL, progress = NULL) {
  run <- scoring_saved_handle(run, backend)
  if (run$mode != "batch_native") {
    stop(errorCondition("Use stop_scoring() to stop local live or bulk-live scheduling.",
      class = "rubricllm_scoring_cancel_unsupported", run = run))
  }
  scoring_batch_execution_control(run, backend, "cancel", api_key, timeout, progress)
}

scoring_identity_fields <- c("schema_version", "run_id", "backend_version", "provider", "endpoint", "model", "mode",
                             "managed_backend_payload_sha256")

scoring_saved_handle <- function(run, backend = NULL) {
  if (!inherits(run, "rubricllm_run")) return(read_scoring_run(run, backend))
  saved <- read_scoring_run(run[["store"]])
  if (!identical(unclass(run)[scoring_identity_fields], unclass(saved)[scoring_identity_fields]) ||
      !identical(original_scoring_run(run), original_scoring_run(saved)) ||
      (original_scoring_run(saved) &&
       (!identical(run$original_live$catalog, saved$original_live$catalog) ||
        !identical(run$original_live$configuration_file_sha256,
                   saved$original_live$configuration_file_sha256) ||
        (!is.null(run$original_live$source_manifest_sha256) &&
         !identical(run$original_live$source_manifest_sha256,
                    saved$original_live$source_manifest_sha256)))) ||
      (grouped_decisions_handle(saved) &&
       ((!is.null(run$preparation_identity) && !identical(run$preparation_identity, saved$preparation_identity)) ||
        (!is.null(run$source_manifest_sha256) && !identical(run$source_manifest_sha256, saved$source_manifest_sha256)))) ||
      (!is.null(run$batch) && !identical(run$batch$manifest_sha256, saved$batch$manifest_sha256)) ||
      !identical(run$batch[["original_shards"]], saved$batch[["original_shards"]]) ||
      (!batch_anthropic_waves(saved) &&
       (batch_ordinary_sonnet(saved) || batch_ordinary_openai(saved) ||
        batch_gemini_route(saved) || (batch_ordinary_haiku(saved) &&
         (!is.null(run$batch$create_proof_sha256) || !is.null(saved$batch$create_proof_sha256)))) &&
       ((!is.null(run$batch$create_receipt) &&
         !identical(run$batch$create_receipt, saved$batch$create_receipt)) ||
        (!is.null(run$batch$create_proof_sha256) &&
         !identical(run$batch$create_proof_sha256, saved$batch$create_proof_sha256)) ||
        (length(run$batch$accepted_jobs) &&
         !identical(run$batch$accepted_jobs, saved$batch$accepted_jobs))))) {
    stop(errorCondition("The supplied handle disagrees with the original run-handle.json.",
                        class = "rubricllm_run_storage_error", run = saved))
  }
  saved
}

reject_batch_in_live_lifecycle <- function(run) {
  if (run$mode == "batch_native") {
    batch_unsupported("This operation requires a live or managed bulk-live run.", run)
  }
}

scoring_lifecycle_target <- function(run, backend, inspect = FALSE, deadline = NULL,
                                     allow_unsealed_status = FALSE) {
  reject_batch_in_live_lifecycle(run)
  # Early OpenAI launch receipts could lose their run ID on interruption.
  # Only status can look up the sole candidate for that historical receipt.
  interrupted_openai <- allow_unsealed_status && openai_decisions_route(run) &&
    !ordinary_decisions_handle(run) && is.null(run$run_id) && identical(run$outcome, "unknown")
  if (!interrupted_openai && unsealed_decisions_handle(run)) require_saved_decisions_seal(run)
  if (grouped_decisions_handle(run)) {
    require_saved_decisions_seal(run)
    if (is.null(run$preparation_identity)) grouped_decisions_identity_error(run)
    backend <- scoring_run_backend(run, backend, deadline)
    return(prove_grouped_decisions(run, backend, inspect = inspect, deadline = deadline))
  }
  identity_error <- function(message) {
    stop(errorCondition(message, class = "rubricllm_run_identity_error", run = run))
  }
  run_id <- run$run_id
  if (is.null(run_id)) {
    if (identical(run$outcome, "failed")) {
      identity_error("The launch failed without recording a run ID. Inspect the saved launch receipt.")
    }
    if (!inspect) {
      identity_error("Resume and stop require the original run ID in the saved launch receipt. Use scoring_status() for read-only inspection.")
    }
  }

  backend <- scoring_run_backend(run, backend, deadline)
  if (is.null(run_id)) {
    page <- scoring_lifecycle_call(c("runs", "list"), run, backend, extra = c("--limit", "2"),
                                   deadline = deadline)
    records <- page$data[["runs"]]
    if (length(records) != 1L || !is.null(page$data[["next_cursor"]])) {
      identity_error("The original store does not identify a sole candidate. Inspect it with JudgmentLLM runs list.")
    }
    record <- records[[1L]]
    if (!live_object(record) || !identical(record[["schema_version"]], 1L) ||
        is.null(record[["run_status"]]) ||
        !live_run_identity(record[["run_id"]], record[["run_status"]]) ||
        !live_run_scope(record[["artifacts"]], record, run)) {
      identity_error("The run listed in the original store does not match the route in the scoring receipt.")
    }
    run_id <- record[["run_id"]]
  }
  status <- scoring_lifecycle_call(c("runs", "status"), run, backend, run_id = run_id, deadline = deadline)
  if (original_scoring_run(run)) {
    verify_original_scoring_reference(run, status)
  } else if (!is.null(status$data[["generative_run"]])) {
    identity_error("Use the original generative scoring reference to reopen this run.")
  }
  # A legacy receipt may lack a schema marker or its staged configuration.
  # Backend status may identify a Decisions run, but cannot provide its seal
  # as authorization for any action.
  if (!allow_unsealed_status &&
      (!is.null(status$data[["saved_run"]]) || !is.null(status$data[["decisions"]]))) {
    require_saved_decisions_seal(run)
  }
  list(run = run, backend = backend, status = status)
}

scoring_run_backend <- function(run, backend, deadline = NULL) {
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  check <- function(path) {
    selected <- if (is.null(deadline)) rubricllm_backend(path) else discover_scoring_backend(path, deadline = deadline)
    check_scoring_run_backend(run, selected, deadline)
  }
  if (!is.null(run$managed_backend_payload_sha256) && implicit_backend_selection(backend)) {
    matched <- find_compatible_backend(check, deadline = deadline)
    if (!is.null(matched)) return(matched)
  }
  check(backend)
}

check_scoring_run_backend <- function(run, backend, deadline = NULL) {
  if (!identical(backend$version, run$backend_version)) {
    stop(errorCondition("Use the backend version recorded in the original scoring handle.",
                        class = "rubricllm_unsupported_backend_version", run = run))
  }
  if (!is.null(run$managed_backend_payload_sha256)) {
    backend$managed <- verify_managed_backend(backend, deadline = deadline)
    if (!identical(backend$managed$package_payload_sha256, run$managed_backend_payload_sha256)) {
      managed_backend_error("Use the exact managed JudgmentLLM backend recorded for this run.")
    }
  }
  backend
}

scoring_lifecycle_call <- function(command, run, backend, extra = character(),
                                   api_key = NULL, timeout = 30, run_id = run$run_id,
                                   stderr_callback = NULL, on_poll = NULL, deadline = NULL) {
  name <- paste(command, collapse = " ")
  args <- c(command, if (!is.null(run_id)) c("--run", run_id),
            "--store", scoring_live_store(run), extra, "--json")
  process <- tryCatch(
    if (name %in% c("resume", "runs resume")) {
      provider <- if (run$provider != "mock") run$provider
      run_backend_credential_process(backend$executable, args, provider, api_key, timeout = timeout,
                                     stderr_callback = stderr_callback, on_poll = on_poll, deadline = deadline)
    } else if (identical(name, "runs start") &&
               (bound_rubric_decisions_route(run) || original_scoring_run(run))) {
      run_backend_credential_process(backend$executable, args, run$provider, api_key,
                                     check_configured = TRUE, timeout = timeout,
                                     stderr_callback = stderr_callback, on_poll = on_poll, deadline = deadline)
    } else if (!is.null(stderr_callback)) {
      run_backend_process(backend$executable, args, timeout = timeout, stderr_callback = stderr_callback,
                          on_poll = on_poll, deadline = deadline)
    } else {
      run_backend_process(backend$executable, args, timeout = timeout, on_poll = on_poll, deadline = deadline)
    },
    rubricllm_backend_process_error = function(e) {
      e$run <- run
      e$command <- name
      stop(e)
    },
    interrupt = function(e) {
      stop(errorCondition("The scoring operation was interrupted. Inspect the original store.",
                          class = c("rubricllm_scoring_interrupted", "interrupt"),
                          command = name, run = run))
    }
  )
  response <- scoring_lifecycle_response(process, name, run, run_id)
  attr(response, "backend_version") <- backend$version
  attr(response, "exit_status") <- process$status
  if (response$status == "error") {
    error <- response$error
    kind <- if (error$category == "interrupted") "rubricllm_scoring_interrupted"
    hint <- if (name == "runs prepare-identity") grouped_decisions_backend_hint else "Inspect the original store."
    if (original_scoring_run(run)) {
      hint <- original_scoring_diagnostic(name, error) %||% hint
    }
    hint <- gemini_cache_recovery_guidance(response$data) %||% hint
    hint <- scoring_storage_guidance(response$data$storage_failure) %||% hint
    identity <- response$data[["storage_identity"]]
    identity_hint <- scoring_storage_identity_guidance(identity)
    if (!is.null(identity_hint)) {
      hint <- identity_hint
      kind <- "rubricllm_storage_identity_error"
    }
    stop(errorCondition(
      sprintf("JudgmentLLM %s returned %s (exit %d). %s",
              name, error$category, process$status, hint),
      class = c(kind, "rubricllm_backend_command_error"), command = name, run = run,
      exit_status = process$status, category = error$category, retryable = error$retryable,
      response = response, storage_identity_code = if (!is.null(identity_hint)) identity$code
    ))
  }
  response
}

scoring_lifecycle_response <- function(process, command, run, run_id) {
  invalid <- function() {
    hint <- if (command == "runs prepare-identity") grouped_decisions_backend_hint else "Inspect the original store."
    stop(errorCondition(paste("JudgmentLLM returned no compatible lifecycle response.", hint),
                        class = "rubricllm_backend_protocol_error", command = command,
                        exit_status = process$status, run = run))
  }
  response <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  outcome <- live_exit_outcome(process$status)
  fields <- c("schema_version", "command", "status", "run_id", "run_status", "artifacts", "data", "error")
  if (is.null(outcome) || outcome == "unknown" ||
      !result_has_fields(response, fields) || !identical(response$schema_version, 1L) ||
      !identical(response$command, command) ||
      !identical(response$status, switch(outcome, completed = "ok", partial = "partial", "error")) ||
      !live_run_identity(response$run_id, response$run_status) ||
      (!is.null(response$run_id) && !identical(response$run_id, run_id))) invalid()

  error <- response$error
  if (outcome == "completed") {
    if (!is.null(error)) invalid()
  } else {
    if (!result_has_fields(error, c("category", "message", "retryable")) ||
        !credential_choice(error$category, live_error_categories) ||
        !result_string(error$message) || !live_flag(error$retryable) ||
        (outcome == "interrupted") != (error$category == "interrupted") ||
        (outcome == "partial") != (error$category == "partial_completion")) invalid()
    safe_message <- if (original_scoring_run(run)) original_scoring_diagnostic(command, error)
    response$error$message <- safe_message %||% "See the original store for lifecycle evidence."
  }

  if (!is.null(scoring_storage_identity_response(response, process$status, invalid))) return(response)
  if (grouped_decisions_handle(run) && outcome == "completed" &&
      command %in% c("runs prepare-identity", "runs preparation-proof")) {
    if (!valid_grouped_decisions_binding(response, run)) invalid()
    return(response)
  }
  if (!is.null(response$run_status)) {
    data <- response$data
    if (!live_run_scope(response$artifacts, data, run)) invalid()
    if (!valid_gemini_cache_usage(data$gemini_cache_usage, run$provider)) invalid()
    certainty <- data[["submission_certainty"]]
    if (!result_has_fields(certainty, c("not_started", "not_submitted", "unknown", "accepted")) ||
        !all(vapply(certainty, result_count, logical(1))) ||
        !"executor_active" %in% names(data) ||
        (!is.null(data[["executor_active"]]) && !live_flag(data[["executor_active"]])) ||
        !live_flag(data[["recovery_required"]]) ||
        (!is.null(gemini_cache_recovery_guidance(data)) && !data[["recovery_required"]])) invalid()
  } else {
    if (!result_has_fields(response$artifacts, character())) invalid()
    if (command == "runs list" && outcome == "completed") {
      if (!result_has_fields(response$data, c("runs", "next_cursor")) ||
          !is.list(response$data$runs) || !is.null(names(response$data$runs)) ||
          length(response$data$runs) > 2L ||
          (!is.null(response$data$next_cursor) && !result_string(response$data$next_cursor))) invalid()
    } else {
      empty <- result_has_fields(response$data, character())
      storage <- identical(outcome, "failed") && identical(error$category, "execution") &&
        result_has_fields(response$data, "storage_failure") &&
        !is.null(scoring_storage_guidance(response$data$storage_failure))
      if (outcome %in% c("completed", "partial") || !(empty || storage)) invalid()
    }
  }
  if (outcome == "partial" && !command %in% c("resume", "runs resume", "runs start")) invalid()
  response
}
