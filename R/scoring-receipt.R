# JudgmentLLM's closed v1 view of the original `run` invocation. The R handle
# separately records the caller's store and configuration scope.
scoring_receipt_error_categories <- c(live_error_categories, "retry_account_unverified")
scoring_receipt_rejection_categories <- c("usage", "validation", "unsupported_capability",
                                          "retry_account_unverified", "not_found")
scoring_receipt_error_message <- "Scoring command did not complete. Inspect the original store."

scoring_receipt_run_id <- function(id) {
  result_string(id) && grepl("\\A[0-9a-f]{12}4[0-9a-f]{3}[89ab][0-9a-f]{15}\\z", id, perl = TRUE)
}

live_run_outcome <- function(process, run, keys) {
  envelope <- read_scoring_receipt(process, run$mode)
  # Only the run ID is variable text once the entire stdout object is validated.
  # Check that field and all stderr. Treat invalid stdout as unrecognized output.
  stdout <- if (is.null(envelope)) process$stdout else envelope$run_id %||% ""
  if (any(vapply(keys, function(key) backend_output_has_key(stdout, process$stderr, key),
                 logical(1)))) {
    backend_process_error("JudgmentLLM returned unsafe process output.",
                          "rubricllm_backend_output_invalid")
  }
  if (is.null(envelope) ||
      (ordinary_decisions_handle(run) && !is.null(envelope$run_id) &&
       !identical(envelope$run_id, run$run_id))) {
    stop(errorCondition(paste("JudgmentLLM run returned no compatible scoring receipt.",
                             "Inspect the original store and use the reviewed scoring receipt wheel."),
                        class = "rubricllm_backend_protocol_error", command = "run",
                        exit_status = process$status, run = run))
  }
  run[c("run_id", "run_status", "outcome", "exit_status", "category", "retryable", "counts")] <-
    list(envelope$run_id %||% run$run_id, envelope$run_status, live_exit_outcome(process$status), process$status,
         envelope$error$category, envelope$error$retryable, envelope$data$counts[live_count_fields])
  scoring_run(run)
}

read_scoring_receipt <- function(process, mode) {
  envelope <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL,
                       warning = function(w) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status", "artifacts", "data", "error")
  outcome <- live_exit_outcome(process$status)
  if (is.null(outcome) || outcome == "unknown" || !result_has_fields(envelope, fields) ||
      !identical(envelope$schema_version, 1L) || !identical(envelope$command, "run") ||
      !identical(envelope$status, switch(outcome, completed = "ok", partial = "partial", "error")) ||
      !result_has_fields(envelope$artifacts, character()) ||
      !live_run_identity(envelope$run_id, envelope$run_status)) return(NULL)
  id <- envelope$run_id
  if (!is.null(id) && !scoring_receipt_run_id(id)) {
    return(NULL)
  }

  data <- envelope$data
  if (!result_has_fields(data, c("schema_version", "mode", "task_kind", "counts")) ||
      !identical(data$schema_version, 1L) ||
      (!is.null(data$mode) && !identical(data$mode, mode))) return(NULL)

  status <- envelope$run_status
  counts <- data$counts
  if (is.null(status)) {
    if (!identical(envelope$status, "error") || !is.null(data$task_kind) || !is.null(counts)) return(NULL)
  } else {
    if (is.null(data$mode) || !identical(data$task_kind, "rubric") || !scoring_receipt_counts(counts)) {
      return(NULL)
    }
    # Reject non-integer JSON number literals before accepting counts rounded by R.
    unquoted <- gsub(r"("(?:[^"\\]|\\.)*")", "", process$stdout, perl = TRUE)
    if (grepl("[0-9][.eE]", unquoted)) return(NULL)
    expected <- if (status == "completed" && counts$unresolved_submissions == 0) {
      "ok"
    } else if (counts$successful_results > 0 || counts$unsuccessful_results > 0 ||
               status %in% c("partial", "cancelled")) {
      "partial"
    } else {
      "error"
    }
    if (envelope$status != expected ||
        (expected == "ok" && any(unlist(counts[c("failed_tasks", "cancelled_tasks", "blocked_tasks")]) > 0))) {
      return(NULL)
    }
  }

  error <- envelope$error
  if (outcome == "completed") {
    if (!is.null(error)) return(NULL)
  } else {
    categories <- switch(as.character(process$status), `1` = c("execution", "internal"),
                         `2` = scoring_receipt_rejection_categories, `3` = "partial_completion",
                         `130` = "interrupted")
    if (!result_has_fields(error, c("category", "message", "retryable")) ||
        !credential_choice(error$category, categories) ||
        !identical(error$message, scoring_receipt_error_message) || !live_flag(error$retryable) ||
        (!is.null(counts) && (error$retryable ||
          (outcome != "partial" && !identical(error$category, "execution"))))) return(NULL)
  }
  envelope
}

scoring_receipt_counts <- function(counts) {
  if (!live_counts(counts) || any(unlist(counts) > 2^53 - 1)) return(FALSE)
  plan <- counts$planned_tasks
  pending <- counts$pending_tasks
  attempts <- counts$attempts
  success <- counts$successful_results
  failure <- counts$unsuccessful_results
  if (counts$completed_tasks > success || counts$failed_tasks > failure ||
      counts$unresolved_submissions > attempts ||
      (attempts == 0 && any(c(success, failure, counts$blocked_tasks) > 0))) return(FALSE)
  if (is.null(plan)) return(is.null(pending))
  if (is.null(pending) || (plan == 0 && attempts > 0) || counts$blocked_tasks > pending) return(FALSE)
  remaining <- as.double(plan) - counts$completed_tasks - counts$failed_tasks
  if (remaining < counts$cancelled_tasks || pending != remaining - counts$cancelled_tasks) return(FALSE)

  # Compare in halves to keep sums and products exact near the count limit.
  result_remainder <- success %% 2 + failure %% 2
  results_half <- success %/% 2 + failure %/% 2 + result_remainder %/% 2
  capacity_half <- (plan %/% 2) * attempts + (plan %% 2) * (attempts %/% 2)
  results_half < capacity_half || (results_half == capacity_half &&
    result_remainder %% 2 <= (plan %% 2) * (attempts %% 2))
}
