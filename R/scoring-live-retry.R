#' Inspect or retry an ordinary managed scoring run
#'
#' Supply a saved run or its original run directory. Inspection and saved
#' outcome retrieval are local. An explicit retry uses the configured original
#' provider credential and resubmits only verified eligible complete requests.
#' @param run A saved managed generative scoring run.
#' @param selection A data frame with character columns `item_id` and `trait`.
#'   Omit to select all eligible requests. Include every assessment of a group.
#' @param backend The ordinary installed backend, or `NULL` for discovery.
#' @param inspect Return a bounded eligibility page without dispatch.
#' @param timeout Optional elapsed deadline in seconds.
#' @param progress Enable or suppress progress, or use the interactive default.
#' @param action One of `"retry"`, `"new"`, `"resume"`, or `"outcome"`.
#'   Repeating a selection recovers its original operation.
#' @param selection_file Optional UTF-8 JSONL file of item and trait selectors.
#' @param page_size Maximum requests per inspection page.
#' @param cursor The continuation cursor from an inspection page.
#' @return The verified eligibility or operation report.
#' @details Use a private local directory and the configured original provider credential
#'   when advancing a run. The original cut freezes when the first nonempty retry
#'   is registered. The cumulative cut includes later verified attempts and results.
#' @examples
#' \dontrun{
#' # Run from the directory containing your V3 scoring configuration.
#' spec <- read_scoring_spec("scoring.json")
#' run <- prepare_scoring_live(spec, "scoring")
#' resume_scoring(run)
#' retry_scoring_live("scoring", inspect = TRUE)
#' retry_scoring_live("scoring")
#' retry_scoring_live("scoring", action = "outcome")
#' original <- read_scoring_live_results("scoring", view = "original")
#' combined <- read_scoring_live_results("scoring", view = "cumulative")
#' scoring_usage(combined)
#' }
#' @export
retry_scoring_live <- function(run, selection = NULL, backend = NULL, inspect = FALSE,
                               timeout = NULL, progress = NULL, action = "retry",
                               selection_file = NULL, page_size = 256L, cursor = NULL) {
  deadline <- scoring_deadline(timeout)
  target <- original_scoring_target(run, backend, deadline)
  run <- target$run
  if (is.null(run$original_live$catalog)) {
    scoring_invalid("run", "this saved run supports original continuation only")
  }
  inspect <- scoring_value(inspect, "bool", "inspect")
  if (!credential_choice(action, c("retry", "new", "resume", "outcome"))) {
    scoring_invalid("action", "use retry, new, resume, or outcome")
  }
  if (!is.null(selection) && !is.null(selection_file)) {
    scoring_invalid("selection", "choose a data frame or a selector file")
  }
  if (!is.null(selection)) {
    if (!is.data.frame(selection) || !identical(sort(names(selection)), c("item_id", "trait")) ||
        !is.character(selection$item_id) || !is.character(selection$trait) || !nrow(selection)) {
      scoring_invalid("selection", "supply item_id and trait character columns")
    }
    staged <- tempfile("rubric-live-retry-", fileext = ".jsonl")
    on.exit(unlink(staged), add = TRUE)
    jsonlite::stream_out(selection, file(staged), verbose = FALSE)
    selection_file <- staged
  }
  args <- c("runs", "live-retry", "--run", run$run_id, "--store", scoring_live_store(run),
            if (inspect) c("--inspect", "--page-size", as.character(page_size)) else c("--action", action),
            if (!is.null(cursor)) c("--cursor", cursor),
            if (!is.null(selection_file)) c("--selection-file", path.expand(selection_file)), "--json")
  report <- scoring_work_progress(progress, "Scoring retry")
  remaining <- scoring_remaining_time(deadline, run)
  process <- if (inspect || identical(action, "outcome")) {
    run_backend_process(target$backend$executable, args, timeout = remaining,
                        on_poll = report, deadline = deadline)
  } else {
    run_backend_credential_process(target$backend$executable, args, run$provider,
                                   check_configured = TRUE, timeout = remaining,
                                   on_poll = report, deadline = deadline)
  }
  reply <- result_json(process$stdout, "Managed scoring retry")
  if (!identical(process$status, 0L) || !identical(reply$status, "ok") ||
      !identical(reply$command, "runs live-retry") ||
      !identical(reply$run_id, run$run_id)) {
    stop(errorCondition(reply$error$message %||% "The verified scoring retry did not settle.",
                        class = "rubricllm_scoring_retry_error", run = run))
  }
  reply$data
}
