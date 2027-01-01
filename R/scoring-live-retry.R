#' Inspect or retry an ordinary managed scoring run
#'
#' Supply a saved run or its original run directory. Inspection and saved
#' outcome retrieval are local. An explicit retry uses the configured original
#' provider credential and resubmits only verified eligible complete requests.
#' @param run A saved managed generative scoring run.
#' @param selection A data frame with character columns `item_id` and `trait`.
#'   Omit to select all eligible requests. Include every assessment of a group.
#' @param backend The ordinary installed backend, or `NULL` for discovery.
#' @param inspect Set to `TRUE` for local eligibility inspection. The
#'   default `FALSE` can send eligible requests and incur provider charges
#'   when retrying. A retry is optional.
#' @param timeout Optional elapsed deadline in seconds.
#' @param progress Enable or suppress progress, or use the interactive default.
#' @param action One of `"retry"`, `"new"`, `"resume"`, or `"outcome"`.
#'   Repeating a selection can advance its saved operation. Use `"new"`
#'   for a disjoint selection after it settles and `"resume"` to continue
#'   an active operation.
#' @param selection_file Optional UTF-8 JSONL file of item and trait selectors.
#' @param page_size Maximum requests per inspection page.
#' @param cursor The continuation cursor from an inspection page with the
#'   same selection.
#' @param operation_id For `action = "outcome"`, the saved ID reported in
#'   `operation$operation_id`. Omit to read the latest operation.
#' @return The verified eligibility or operation report.
#' @details Use a private local directory and the configured original provider credential
#'   when advancing a run. The original cut freezes when the first nonempty retry
#'   is registered. The cumulative cut includes later verified attempts and results.
#'   Inspection `counts` cover all matching requests in the run. The
#'   `requests` list holds only the current page of physical groups.
#' @examples
#' \dontrun{
#' # Run from the directory containing your V3 scoring configuration.
#' spec <- read_scoring_spec("scoring.json")
#' run <- prepare_scoring_live(spec, "scoring")
#' resume_scoring(run)
#' page <- retry_scoring_live(run, inspect = TRUE, page_size = 1L)
#' page$counts
#' page$requests
#' if (!is.null(page$cursor)) {
#'   next_page <- retry_scoring_live(run, inspect = TRUE, page_size = 1L,
#'                                   cursor = page$cursor)
#'   next_page$requests
#' }
#' reasons <- c("eligible_pacing", "eligible_terminal")
#' # Opt in only if you intend to send eligible requests and incur charges.
#' retry_requested <- FALSE
#' retried <- NULL
#' if (retry_requested) {
#'   eligible <- Filter(function(group) group$disposition$reason %in% reasons,
#'                      page$requests)
#'   if (length(eligible)) {
#'     members <- unlist(lapply(eligible, `[[`, "members"), recursive = FALSE)
#'     selected <- data.frame(item_id = vapply(members, `[[`, "", "item_id"),
#'                            trait = vapply(members, `[[`, "", "trait"))
#'     retried <- retry_scoring_live(run, selection = selected)
#'   }
#' }
#' if (!is.null(retried$operation)) {
#'   retry_scoring_live(run, action = "outcome",
#'                      operation_id = retried$operation$operation_id)
#' }
#' original <- read_scoring_live_results("scoring", view = "original")
#' combined <- read_scoring_live_results("scoring", view = "cumulative")
#' scoring_usage(combined)
#' }
#' @export
retry_scoring_live <- function(run, selection = NULL, backend = NULL, inspect = FALSE,
                               timeout = NULL, progress = NULL, action = "retry",
                               selection_file = NULL, page_size = 256L, cursor = NULL,
                               operation_id = NULL) {
  scoring_saved_retry(run, selection, backend, inspect, timeout, progress, action,
                      selection_file, page_size, cursor, operation_id, decisions = FALSE)
}

scoring_saved_retry <- function(run, selection, backend, inspect, timeout, progress,
                                action, selection_file, page_size, cursor, operation_id,
                                decisions) {
  deadline <- scoring_deadline(timeout)
  inspect <- scoring_value(inspect, "bool", "inspect")
  if (!credential_choice(action, c("retry", "new", "resume", "outcome"))) {
    scoring_invalid("action", "use retry, new, resume, or outcome")
  }
  if (inspect && action != "retry") {
    scoring_invalid("action", "inspect requires the default retry action")
  }
  if (!is.null(cursor) && !inspect) {
    scoring_invalid("cursor", "use a cursor only when inspecting eligibility")
  }
  if (!is.null(operation_id)) {
    if (action != "outcome") {
      scoring_invalid("operation_id", "use an operation ID only when reading an outcome")
    }
    operation_id <- scoring_value(operation_id, "nonblank", "operation_id")
  }
  if (action %in% c("resume", "outcome") &&
      (!is.null(selection) || !is.null(selection_file))) {
    scoring_invalid("selection", "use a selector only for inspection, retry, or new")
  }
  if (!is.null(selection) && !is.null(selection_file)) {
    scoring_invalid("selection", "choose a data frame or a selector file")
  }
  if (!is.null(selection)) {
    if (!is.data.frame(selection) || !identical(sort(names(selection)), c("item_id", "trait")) ||
        !is.character(selection$item_id) || !is.character(selection$trait) ||
        (!decisions && !nrow(selection))) {
      scoring_invalid("selection", "supply item_id and trait character columns")
    }
    staged <- tempfile("rubric-live-retry-", fileext = ".jsonl")
    on.exit(unlink(staged), add = TRUE)
    if (nrow(selection)) jsonlite::stream_out(selection, file(staged), verbose = FALSE) else file.create(staged)
    selection_file <- staged
  }
  scoring_remaining_time(deadline)
  if (decisions) {
    target <- scoring_lifecycle_target(scoring_saved_handle(run, backend), backend, inspect = TRUE,
                                       deadline = deadline)
    run <- target$run
    if (is.null(run$managed_backend_payload_sha256) || !grouped_decisions_route(run)) {
      scoring_invalid("run", "use the original managed Decisions scoring reference")
    }
    operation <- "retry-decisions"
    store <- run$store
  } else {
    target <- original_scoring_target(run, backend, deadline)
    run <- target$run
    if (is.null(run$original_live$catalog)) {
      scoring_invalid("run", "this saved run supports original continuation only")
    }
    operation <- "live-retry"
    store <- scoring_live_store(run)
  }
  args <- c("runs", operation, "--run", run$run_id, "--store", store,
            if (inspect) c("--inspect", "--page-size", as.character(page_size)) else c("--action", action),
            if (!is.null(cursor)) c("--cursor", cursor),
            if (!is.null(operation_id)) c("--operation-id", operation_id),
            if (!is.null(selection_file)) c("--selection-file", path.expand(selection_file)), "--json")
  report <- scoring_work_progress(progress, "Scoring retry")
  remaining <- scoring_remaining_time(deadline, run)
  if (decisions && is.finite(remaining)) {
    args <- c(args, "--deadline-seconds", rubric_encode_json(remaining))
  }
  process <- if (decisions || inspect || identical(action, "outcome")) {
    run_backend_process(target$backend$executable, args, timeout = remaining,
                        on_poll = report, deadline = deadline)
  } else {
    run_backend_credential_process(target$backend$executable, args, run$provider,
                                   check_configured = TRUE, timeout = remaining,
                                   on_poll = report, deadline = deadline)
  }
  reply <- result_json(process$stdout, "Managed scoring retry")
  if (!identical(process$status, 0L) || !identical(reply$status, "ok") ||
      !identical(reply$command, paste("runs", operation)) ||
      !identical(reply$run_id, run$run_id)) {
    stop(errorCondition(reply$error$message %||% "The verified scoring retry did not settle.",
                        class = "rubricllm_scoring_retry_error", run = run))
  }
  reply$data
}
