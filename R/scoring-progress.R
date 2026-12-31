# Display only local phase and count information. The reporter does not own
# the process deadline, cadence of provider polling, or recovery state.
scoring_work_progress <- function(progress, operation, clock = proc.time) {
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  if (identical(progress, FALSE) || (is.null(progress) && !rubric_interactive())) return(NULL)
  started <- last <- clock()[["elapsed"]]
  phase <- NULL
  active <- TRUE
  function(stage = NULL, completed = NULL, total = NULL, unit = "records") {
    if (!active) return(invisible(NULL))
    now <- clock()[["elapsed"]]
    changed <- !is.null(stage) && !identical(stage, phase)
    if (!is.null(stage)) phase <<- stage
    if (is.null(phase) || (!changed && now - last < 15)) return(invisible(NULL))
    last <<- now
    counts <- if (!is.null(completed)) sprintf(" (%.0f/%.0f %s)", completed, total, unit) else ""
    elapsed <- max(0, floor(now - started))
    tryCatch(message(sprintf("%s | %s%s | %.0f s elapsed", operation, phase, counts, elapsed)),
             error = function(e) active <<- FALSE)
    invisible(NULL)
  }
}

scoring_progress_supported <- function(wire, backend, progress, os_type = .Platform$OS.type,
                                        deadline = NULL) {
  openai_decisions_route(wire) && grouped_decisions_spec(wire) &&
    scoring_progress_requested(progress, os_type) &&
    scoring_progress_capability(backend, "openai-decisions-grouped-rubric-scoring-receipt-progress-v1",
                                 deadline)
}

scoring_progress_requested <- function(progress, os_type = .Platform$OS.type) {
  os_type == "unix" && (isTRUE(progress) || (is.null(progress) && rubric_interactive()))
}

scoring_progress_capability <- function(backend, capability, deadline = NULL) {
  capabilities <- tryCatch({
    reply <- run_backend_information(
      backend$executable, "--capabilities",
      env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
      timeout = 5, max_output_bytes = 4096L, deadline = deadline
    )
    if (identical(reply$status, 0L)) jsonlite::parse_json(reply$stdout)
  }, error = function(e) NULL, warning = function(w) NULL)
  scoring_remaining_time(deadline)
  is.list(capabilities) && is.null(names(capabilities)) &&
    all(vapply(capabilities, result_string, logical(1))) &&
    capability %in% capabilities
}

scoring_progress_display <- function() {
  helper <- backend_exec_helper()
  if (is.null(helper)) return(NULL)
  tryCatch(suppressWarnings({
    # processx makes inherited standard streams blocking. Pass stderr as
    # the helper's fd 3 to keep the caller's open file status flags intact.
    # This connection borrows fd 2. An explicit close() would close fd 2.
    sink <- processx::conn_create_fd(2L, close = FALSE)
    processx::process$new(helper, "--display-scoring-progress", stdin = "|",
                          connections = list(sink), poll_connection = FALSE,
                          env = backend_process_env(), cleanup = FALSE)
  }), error = function(e) NULL)
}

scoring_progress_stop <- function(display, drain) {
  if (is.null(display)) return(invisible(NULL))
  ignore_error <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) NULL)
  # processx's kill() and automatic cleanup can wait indefinitely on POSIX.
  # Signal the relay directly and put a deadline on reaping it.
  on.exit(suspendInterrupts({
    ignore_error(display$signal(tools::SIGKILL))
    ignore_error(display$wait(50L))
  }))
  ignore_error(close(display$get_input_connection()))
  if (drain) ignore_error(display$wait(50L))
  invisible(NULL)
}

scoring_progress_reader <- function(write, preparing = "preparing sources", decisions_mode = NULL,
                                    generative_mode = NULL) {
  pending <- raw()
  discarding <- FALSE
  function(bytes) {
    if (is.null(write)) return(invisible(NULL))
    start <- 1L
    for (end in c(which(bytes == as.raw(10L)), length(bytes) + 1L)) {
      size <- end - start
      if (!discarding && size > 0L) {
        discarding <<- length(pending) + size > 511L
        pending <<- if (discarding) raw() else c(pending, bytes[seq.int(start, end - 1L)])
      }
      if (end <= length(bytes)) {
        line <- if (!discarding && length(pending)) {
          scoring_progress_line(pending, preparing, decisions_mode, generative_mode)
        }
        pending <<- raw()
        discarding <<- FALSE
        if (!is.null(line)) {
          # A partial write could leave a fragment in the relay. Stop sending
          # so it cannot attach to another line. Interrupts still propagate.
          written <- tryCatch(length(write(line)) == 0L, error = function(e) FALSE)
          if (!written) {
            write <<- NULL
            break
          }
        }
      }
      start <- end + 1L
    }
    invisible(NULL)
  }
}

scoring_progress_line <- function(bytes, preparing, decisions_mode = NULL, generative_mode = NULL) {
  if (length(bytes) && bytes[[length(bytes)]] == as.raw(13L)) {
    bytes <- bytes[-length(bytes)]
  }
  if (any(bytes < as.raw(32L) | bytes > as.raw(126L) | bytes == as.raw(92L))) return(NULL)
  event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL,
                    warning = function(w) NULL)
  fields <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "local")
  physical <- c("physical_in_flight", "peak_physical_concurrency")
  if (identical(generative_mode, "bulk_live")) fields <- c(fields, intersect(physical, names(event)))
  stages <- c(preparing = preparing, executing = "executing",
              settled = "settled", partial = "partial", failed = "failed",
              interrupted = "interrupted")
  decisions <- !is.null(decisions_mode)
  if (decisions) stages <- c(stages, prepared = "prepared", recovering = "recovering", retrying = "retrying")
  counter <- function(x) is.integer(x) && result_count(x)
  if (!result_has_fields(event, fields) || !identical(event$schema_version, 1L) ||
      !identical(event$event, if (decisions) "decisions_progress" else "live_progress") ||
      !identical(event$mode, decisions_mode %||% generative_mode %||% "live") ||
      !credential_choice(event$stage, names(stages)) || !counter(event$elapsed_seconds)) return(NULL)

  labels <- c(planned_tasks = "logical tasks planned", planned_requests = "physical requests planned",
              completed_tasks = "logical tasks completed", failed_tasks = "logical tasks failed",
              unresolved_submissions = "physical submissions unresolved")
  if (decisions) labels <- c(planned_assessments = "assessments planned",
    planned_requests = "physical requests planned", observed_responses = "responses observed",
    verified_successes = "verified successes", terminal_failures = "terminal failures",
    unresolved_requests = "requests unresolved", untouched_requests = "requests untouched",
    admitted_results = "results admitted", eligible_retries = "retries eligible",
    selected_retry_assessments = "assessments selected for retry")
  local <- event$local
  counts <- ""
  if (!is.null(local)) {
    if (!result_has_fields(local, names(labels)) ||
        !all(vapply(local, function(x) is.null(x) || counter(x), logical(1)))) return(NULL)
    available <- names(labels)[!vapply(local[names(labels)], is.null, logical(1))]
    if (length(available)) {
      summary <- sprintf("%s %d", labels[available], unlist(local[available], use.names = FALSE))
      counts <- paste0(". Local counts (", paste(summary, collapse = ", "), ")")
    }
  }
  transport <- ""
  if (any(physical %in% fields)) {
    if (!all(physical %in% fields) || !all(vapply(event[physical], counter, logical(1))) ||
        event$physical_in_flight > event$peak_physical_concurrency) return(NULL)
    transport <- sprintf(". Physical requests in flight %d, observed peak %d",
                         event$physical_in_flight, event$peak_physical_concurrency)
  }
  sprintf("Scoring %s (%d s)%s%s.\n", stages[[event$stage]], event$elapsed_seconds, counts, transport)
}
