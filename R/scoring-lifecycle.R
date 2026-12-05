#' Inspect, resume, or stop live scoring
#'
#' @param run A [rubricllm_run][read_scoring_run] handle or the path to its
#'   original run directory.
#' @param backend `NULL` for [rubricllm_backend()] discovery, an executable
#'   path, or a descriptor returned by [rubricllm_backend()].
#' @param api_key Optional explicit key for the original route. It goes only
#'   in the resume subprocess environment. Use the original provider/account
#'   context for recovery.
#' @param timeout Positive finite time limit in seconds for the resume process.
#' @param mock_fixture Original synthetic fixture file, if supplied to
#'   [score_responses()].
#' @param confirm_run_id Exact character run ID independently verified by the
#'   owner against evidence from the original launch. If the receipt lacks an ID
#'   after interruption or an unknown outcome, supply this on each resume or
#'   stop. Leave it `NULL` when the saved receipt already contains the ID.
#' @return For status, resume and local stop, the version-1 CLI control
#'   envelope with `backend_version` and `exit_status` attributes. When the
#'   saved receipt lacks an ID, `scoring_status()` can return a list with
#'   `candidate_run_id` and its control envelope in `candidate_status`. Resume
#'   can return `status = "partial"` with unresolved work. Inspect
#'   `data$unresolved_submissions`, `data$submission_certainty`,
#'   `data$executor_active` and `data$recovery_required` alongside
#'   `run_status`. The saved handle remains the receipt of the original launch.
#' @details `scoring_status()` reads committed local state without credentials
#'   or the original assessment files. If the launch outcome is unknown or
#'   interrupted and the receipt lacks an ID, status can show the sole matching
#'   record in the dedicated store as a candidate. A failed receipt without an ID
#'   signals `rubricllm_run_identity_error` before backend lookup.
#'
#'   Before resuming or stopping a candidate, verify its exact ID using
#'   independent evidence from the original launch, such as a retained CLI
#'   receipt. Store membership and a matching route alone cannot establish
#'   identity. Supply that exact ID as `confirm_run_id`. R checks that it still
#'   identifies the sole matching record in the dedicated store. Without
#'   independent evidence, use status only. Confirmation never updates the
#'   saved receipt.
#'
#'   `resume_scoring()` uses the original ID, store and staged configuration.
#'   Keep the original source files and pass the same mock fixture again if
#'   one was used. JudgmentLLM verifies frozen commitments and decides which
#'   work can proceed. Recovery can use the provider and incur charges for
#'   eligible unfinished work. An uncertain submission alone confers no retry
#'   authority.
#'
#'   `stop_scoring()` asks JudgmentLLM to stop scheduling an idle run under
#'   its ownership lock. For an active foreground call, interrupt the R call
#'   instead. Earlier accepted observations can still be recovered. Neither a
#'   local stop nor interruption provides evidence of provider cancellation.
#'   `cancel_scoring()` signals `rubricllm_scoring_cancel_unsupported` for live
#'   handles. The pinned CLI supports provider cancellation on specific native
#'   Batch routes.
#'
#'   Command failures carry `run`, `exit_status`, `category`, `retryable`,
#'   and the validated envelope in `response`. Local R interruption raises
#'   `rubricllm_scoring_interrupted` with the run reference. A timeout or missing
#'   control response leaves the operation outcome unknown. Inspect the store
#'   again to get committed state.
#' @seealso [score_responses()], [read_scoring_run()]
#' @export
scoring_status <- function(run, backend = NULL) {
  target <- scoring_lifecycle_target(run, backend, inspect = TRUE)
  if (is.null(target$run$run_id)) {
    return(list(candidate_run_id = target$run_id, candidate_status = target$status))
  }
  target$status
}

#' @rdname scoring_status
#' @export
resume_scoring <- function(run, backend = NULL, api_key = NULL, timeout = 3600,
                           mock_fixture = NULL, confirm_run_id = NULL) {
  live_timeout(timeout)
  target <- scoring_lifecycle_target(run, backend, confirm_run_id = confirm_run_id)
  run <- target$run
  config <- file.path(run$store, "scoring.json")
  if (!isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file")) {
    stop(errorCondition("Resume requires the original scoring.json in the run directory.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  fixture_args <- live_fixture_args(run, mock_fixture)
  scoring_lifecycle_call("resume", run, target$backend,
                         extra = c("--config", config, fixture_args),
                         api_key = api_key, timeout = timeout, run_id = target$run_id)
}

#' @rdname scoring_status
#' @export
stop_scoring <- function(run, backend = NULL, confirm_run_id = NULL) {
  target <- scoring_lifecycle_target(run, backend, confirm_run_id = confirm_run_id)
  scoring_lifecycle_call(c("runs", "cancel"), target$run, target$backend, run_id = target$run_id)
}

#' @rdname scoring_status
#' @export
cancel_scoring <- function(run) {
  run <- scoring_saved_handle(run)
  stop(errorCondition(
    "JudgmentLLM has no public provider cancellation command for live runs. Use stop_scoring() to stop local scheduling.",
    class = "rubricllm_scoring_cancel_unsupported", run = run
  ))
}

scoring_saved_handle <- function(run) {
  if (!inherits(run, "rubricllm_run")) return(read_scoring_run(run))
  saved <- read_scoring_run(run[["store"]])
  identity <- c("run_id", "backend_version", "provider", "endpoint", "model", "mode")
  if (!identical(unclass(run)[identity], unclass(saved)[identity])) {
    stop(errorCondition("The supplied handle disagrees with the original run-handle.json.",
                        class = "rubricllm_run_storage_error", run = saved))
  }
  saved
}

scoring_lifecycle_target <- function(run, backend, inspect = FALSE, confirm_run_id = NULL) {
  run <- scoring_saved_handle(run)
  identity_error <- function(message) {
    stop(errorCondition(message, class = "rubricllm_run_identity_error", run = run))
  }
  run_id <- run$run_id
  if (is.null(run_id)) {
    if (identical(run$outcome, "failed")) {
      identity_error("The launch failed without recording a run ID. Inspect the saved launch receipt.")
    }
    if (!inspect && is.null(confirm_run_id)) {
      identity_error("Inspect the candidate with scoring_status() and independently verify its original ID before confirming it.")
    }
    if (!live_run_identity(confirm_run_id, NULL)) {
      identity_error("`confirm_run_id` must be the exact character run ID from the original launch.")
    }
  } else if (!is.null(confirm_run_id)) {
    identity_error("This receipt already records the original run ID. Omit `confirm_run_id`.")
  }

  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- rubricllm_backend(backend)
  if (!identical(backend$version, run$backend_version)) {
    stop(errorCondition("Use the backend version recorded in the original scoring handle.",
                        class = "rubricllm_unsupported_backend_version", run = run))
  }
  if (is.null(run_id)) {
    page <- scoring_lifecycle_call(c("runs", "list"), run, backend, extra = c("--limit", "2"))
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
    if (!is.null(confirm_run_id) && !identical(confirm_run_id, run_id)) {
      identity_error("The confirmed run ID does not match the sole candidate in the original store.")
    }
  }
  status <- scoring_lifecycle_call(c("runs", "status"), run, backend, run_id = run_id)
  list(run = run, run_id = run_id, backend = backend, status = status)
}

scoring_lifecycle_call <- function(command, run, backend, extra = character(),
                                   api_key = NULL, timeout = 30, run_id = run$run_id) {
  name <- paste(command, collapse = " ")
  args <- c(command, if (!is.null(run_id)) c("--run", run_id),
            "--store", run$store, extra, "--json")
  process <- tryCatch(
    if (identical(name, "resume")) {
      provider <- if (run$provider != "mock") run$provider
      run_backend_credential_process(backend$executable, args, provider, api_key, timeout = timeout)
    } else {
      run_backend_process(backend$executable, args, timeout = timeout)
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
    stop(errorCondition(
      sprintf("JudgmentLLM %s returned %s (exit %d). Inspect the original store.",
              name, error$category, process$status),
      class = c(kind, "rubricllm_backend_command_error"), command = name, run = run,
      exit_status = process$status, category = error$category, retryable = error$retryable,
      response = response
    ))
  }
  response
}

scoring_lifecycle_response <- function(process, command, run, run_id) {
  invalid <- function() {
    stop(errorCondition("JudgmentLLM returned no compatible lifecycle response. Inspect the original store.",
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
    # Diagnostic text is not needed to preserve the durable outcome.
    response$error$message <- "See the original store for lifecycle evidence."
  }

  if (!is.null(response$run_status)) {
    data <- response$data
    if (!live_run_scope(response$artifacts, data, run)) invalid()
    certainty <- data[["submission_certainty"]]
    if (!result_has_fields(certainty, c("not_started", "not_submitted", "unknown", "accepted")) ||
        !all(vapply(certainty, result_count, logical(1))) ||
        !"executor_active" %in% names(data) ||
        (!is.null(data[["executor_active"]]) && !live_flag(data[["executor_active"]])) ||
        !live_flag(data[["recovery_required"]])) invalid()
  } else {
    if (!result_has_fields(response$artifacts, character())) invalid()
    if (command == "runs list" && outcome == "completed") {
      if (!result_has_fields(response$data, c("runs", "next_cursor")) ||
          !is.list(response$data$runs) || !is.null(names(response$data$runs)) ||
          length(response$data$runs) > 2L ||
          (!is.null(response$data$next_cursor) && !result_string(response$data$next_cursor))) invalid()
    } else if (outcome %in% c("completed", "partial") ||
               !result_has_fields(response$data, character())) invalid()
  }
  if (outcome == "partial" && command != "resume") invalid()
  response
}
