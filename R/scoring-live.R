#' Score responses in a live or managed bulk-live JudgmentLLM run
#'
#' @param spec A typed [scoring_spec()] with an explicit provider, endpoint,
#'   model and an explicit execution mode, `"live"` or `"bulk_live"`.
#' @param run_dir Path to a new directory on a local filesystem. Its parent
#'   must exist. Keep this directory to inspect the run later.
#' @param backend `NULL` for [rubricllm_backend()] discovery, an executable
#'   path, or a descriptor returned by [rubricllm_backend()].
#' @param api_key Optional explicit key for the selected route. It goes only
#'   in the scoring subprocess environment. The backend resolves credentials.
#' @param timeout Positive finite time limit in seconds for the scoring process.
#'   For recovery-safe scoring it applies separately to prepare and start.
#' @param mock_fixture Optional path to a synthetic fixture for the installed
#'   CLI's `--mock-fixture` option. Available for `mock` / `synthetic` only.
#' @param recovery_safe Logical. Set to `TRUE` to require a durable preparation
#'   identity and verified seal before starting an eligible V4 Decisions run.
#' @param progress Logical scalar or `NULL`. The default (`NULL`) requests
#'   progress in interactive R. Use `FALSE` for quiet scoring or `TRUE` to
#'   request it in scripts as well. A compatible backend supports progress for
#'   ordinary grouped V4 OpenAI Decisions on POSIX and for recovery-safe grouped
#'   V4 OpenAI Decisions on Linux. Both support live and managed bulk-live.
#' @return A `rubricllm_run` handle. It records the store, exact character run
#'   ID, backend version, requested route and mode, backend run state, exit
#'   status, and available result counts. A partial handle also inherits from
#'   `rubricllm_partial_run`. `read_scoring_run()` reads the saved handle using
#'   only R.
#' @details Ordinary scoring uses the `scoring_receipt_backend` wheel in
#'   `compatibility.json` and blocks until one backend `run` command returns its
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
#'   `recovery_safe = TRUE` requires explicit V4 request grouping in `"live"`
#'   or `"bulk_live"` and the installed Linux receipt-sync helper on
#'   persistent local storage. Receipt synchronization was verified on ext4.
#'   Use the `bound_decisions_progress_backend` wheel in `compatibility.json`
#'   for `openai` / `decisions` with `request_grouping = list(mode = "single")`
#'   or eligible `"auto"` grouping. The earlier `openai_decisions_results_backend`
#'   wheel also supports both groupings. When listed, the verified Gemini
#'   wheel below supports the same OpenAI start, recovery, grouped progress
#'   and result handoff through one console. Calling this function starts execution with the
#'   session's configured OpenAI credential, including from Rscript.
#'   Omit `api_key` and `mock_fixture`.
#'   Preparation and identity checks are credential-free. JudgmentLLM verifies
#'   and starts the original preparation without a separate approval artifact.
#'   The earlier `grouped_decisions_backend` wheel supports stock mock execution
#'   and local OpenAI preparation for `"auto"` grouping.
#'   Gemini Developer `gemini-decision-1` uses the verified
#'   `gemini_decisions_results_backend` entry in `compatibility.json` when
#'   available. It supports both explicit `"auto"` and `"single"` grouping in
#'   either mode. Start uses the configured Gemini Developer credential.
#'   Older builds support local preparation for eligible grouped Gemini
#'   runs with `outcome = "prepared"`. Grouped TypeSafe Jev also stops at
#'   preparation. Unsupported
#'   configurations and synchronization failures stop the bound path before
#'   dispatch. Recovery-safe progress describes opening and executing the
#'   original preparation. The same sealed start runs quietly when progress
#'   is unavailable. Gemini and independent bound runs use quiet execution.
#'
#'   After a lost reply, keep the original store and inputs. In a fresh R
#'   session, inspect the original preparation with [scoring_status()] and use
#'   [resume_scoring()] for OpenAI Decisions, Gemini Developer Decisions or stock mock recovery with the
#'   corresponding wheel. The saved identity and seal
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
#' @export
score_responses <- function(spec, run_dir, backend = NULL, api_key = NULL,
                            timeout = 3600, mock_fixture = NULL, recovery_safe = FALSE,
                            progress = NULL) {
  wire <- scoring_wire(spec, rebase = TRUE)
  mode <- wire$execution$mode
  if (!credential_choice(mode, live_modes)) {
    scoring_invalid("execution.mode", "must be explicitly set to 'live' or 'bulk_live'")
  }
  live_timeout(timeout)
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  if (scoring_value(recovery_safe, "bool", "recovery_safe")) {
    return(score_grouped_decisions(wire, run_dir, backend, api_key, timeout, mock_fixture, progress))
  }
  fixture_args <- live_fixture_args(wire, mock_fixture)
  provider <- if (wire$provider != "mock") wire$provider
  env <- backend_credential_env(provider, api_key)
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- rubricllm_backend(backend)
  run <- stage_scoring_run(wire, run_dir, backend)
  store <- run$store
  config <- file.path(store, "scoring.json")
  handle_path <- file.path(store, "run-handle.json")

  args <- c("run", "--config", config, "--store", store, fixture_args, "--json", "--scoring-receipt")
  display <- NULL
  drain_display <- FALSE
  on.exit(scoring_progress_stop(display, drain_display), add = TRUE)
  run <- tryCatch({
    if (scoring_progress_supported(wire, backend, progress)) {
      # Keep the handle reachable by on.exit even if launch is interrupted.
      suspendInterrupts(display <- scoring_progress_display())
    }
    process <- if (is.null(display)) {
      run_backend_process(backend$executable, args, timeout = timeout, env = env)
    } else {
      run_backend_process(backend$executable, c(args, "--progress-jsonl"), timeout = timeout,
                          env = env, stderr_callback = scoring_progress_reader(display$write_input))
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

stage_scoring_run <- function(wire, run_dir, backend, run_id = NULL, bound = FALSE) {
  config <- rubric_encode_json(wire)
  run_dir <- path.expand(scoring_value(run_dir, "path", "run_dir"))
  if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
    stop("Supply a new run directory with an existing parent.", call. = FALSE)
  }
  store <- normalizePath(run_dir, winslash = "/", mustWork = TRUE)
  run <- scoring_run(list(
    schema_version = if (bound) 2L else 1L, store = store, backend_version = backend$version,
    provider = wire$provider, endpoint = wire$endpoint, model = wire$model, mode = wire$execution$mode,
    run_id = run_id, run_status = NULL, outcome = "unknown", exit_status = NULL,
    category = NULL, retryable = NULL, counts = NULL
  ))
  if (identical(run$mode, "batch_native")) {
    run["batch"] <- list(NULL)
  }
  if (bound) run["preparation_identity"] <- list(NULL)
  write_live_document(config, file.path(store, "scoring.json"), run)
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
  identical(store, run$store)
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
  staged <- tempfile(".rubricllm-", tmpdir = dirname(path))
  on.exit(unlink(staged))
  tryCatch({
    writeLines(enc2utf8(json), staged, useBytes = TRUE)
    fs::file_move(staged, path)
  }, error = function(e) {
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
read_scoring_run <- function(run_dir) {
  invalid <- function() {
    stop(errorCondition("Expected a compatible run-handle.json in the original run directory.",
                        class = "rubricllm_run_storage_error"))
  }
  run_dir <- path.expand(scoring_value(run_dir, "path", "run_dir"))
  store <- tryCatch(normalizePath(run_dir, winslash = "/", mustWork = TRUE), error = function(e) invalid())
  run <- read_scoring_run_file(file.path(store, "run-handle.json"), store, invalid)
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
  prepared <- bound && identical(run$outcome, "prepared")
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

read_scoring_run_file <- function(path, store, invalid) {
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (!isTRUE(info$type == "file") || !isTRUE(info$size <= scoring_handle_max_bytes)) return(invalid())
  run <- tryCatch(jsonlite::parse_json(rubric_read_text(path, "Run handle")), error = function(e) invalid())
  fields <- c("schema_version", "store", "backend_version", "provider", "endpoint", "model", "mode",
              "run_id", "run_status", "outcome", "exit_status", "category", "retryable", "counts")
  if (is.list(run) && identical(run[["mode"]], "batch_native")) fields <- c(fields, "batch")
  bound <- is.list(run) && grouped_decisions_handle(run)
  if (bound) fields <- c(fields, "preparation_identity")
  if (!result_has_fields(run, fields) ||
      (!bound && !identical(run$schema_version, 1L)) ||
      (bound && (!grouped_decisions_route(run) || !credential_choice(run$mode, live_modes))) ||
      !identical(run$store, store) || !credential_choice(run$mode, c(live_modes, "batch_native")) ||
      !all(vapply(run[c("backend_version", "provider", "endpoint", "model")],
                  function(x) result_string(x) && nzchar(x), logical(1))) ||
      !live_run_identity(run$run_id, run$run_status) ||
      !result_string(run$outcome)) return(invalid())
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
  cat("Store", x$store, "\n")
  invisible(x)
}
