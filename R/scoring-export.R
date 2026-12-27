#' Save a portable export of recorded scoring results
#'
#' Publish the recorded results of an ordinary live or managed bulk-live
#' run and copy the normalized results and their export record to a new
#' directory. Both files can be moved and read in a fresh R session with
#' [read_rubric_results()].
#'
#' @param run A saved [score_responses()] handle or its original directory.
#' @param directory A new directory under an existing parent.
#' @param backend `NULL` for ordinary [rubricllm_backend()] discovery or the
#'   path or descriptor of a reviewed JudgmentLLM console.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @param timeout Seconds to allow for the local backend export.
#' @return Invisibly, a list with paths `results` and `export` to the two files.
#' @details JudgmentLLM publishes a derived snapshot locally. This operation
#'   does not collect from a provider, continue scheduling, or retry work.
#'   The exported results include unsuccessful attempts as supplied by the
#'   backend. Keep the planned assessment list alongside these files to
#'   account for planned tasks with no result row. The export record marks
#'   the snapshot incomplete when completeness cannot be confirmed from a
#'   completed, idle run and a matching result count before publication.
#'
#'   This function uses the original store to publish the snapshot. Copying the
#'   resulting files gives access to the research data. It does not move the
#'   original run. A Decisions export requires the original saved preparation
#'   seal. For its planned assessments and physical usage, use
#'   [publish_scoring_results()] and [scoring_results()]. For a verified Batch
#'   cut, use [scoring_batch_coverage()] and its assessment and usage tables.
#' @export
export_scoring_results <- function(run, directory, backend = NULL, progress = NULL,
                                   timeout = 3600) {
  report_progress <- scoring_work_progress(progress, "Scoring export")
  live_timeout(timeout)
  if (!is.null(report_progress)) report_progress("Checking the saved run")
  run <- scoring_saved_handle(run, backend)
  if (!run$mode %in% live_modes) {
    stop("Use the verified cut reader for a native Batch run.",
         call. = FALSE)
  }
  sealed <- grouped_decisions_handle(run) || unsealed_decisions_handle(run)
  if (sealed) require_saved_decisions_seal(run)
  if (is.null(run$run_id)) {
    stop("The saved reference does not identify an original run to export.", call. = FALSE)
  }
  directory <- path.expand(scoring_value(directory, "path", "directory"))
  if (!dir.create(directory, mode = "0700", showWarnings = FALSE)) {
    stop("Supply a new export directory with an existing parent.", call. = FALSE)
  }
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  files <- list(results = file.path(directory, "results.jsonl"),
                export = file.path(directory, "export.json"))
  complete <- FALSE
  on.exit({
    if (!complete) {
      unlink(unlist(files, use.names = FALSE))
      if (!length(list.files(directory, all.files = TRUE, no.. = TRUE))) {
        unlink(directory, recursive = TRUE)
      }
    }
  }, add = TRUE)

  if (is.null(run$managed_backend_payload_sha256)) backend <- saved_run_backend(backend)
  target <- scoring_lifecycle_target(run, backend, inspect = TRUE)
  if (!is.null(report_progress)) report_progress("Publishing the original results")
  reply <- run_backend_process(
    target$backend$executable,
    c("results", "export", "--run", run$run_id, "--store", scoring_live_store(run), "--json"),
    timeout = timeout, on_poll = report_progress
  )
  if (!identical(reply$status, 0L)) {
    stop("JudgmentLLM could not publish results from the original run.", call. = FALSE)
  }
  envelope <- result_json(reply$stdout, "Export envelope")
  artifact <- result_export_file(envelope)
  source <- batch_path(artifact$path)
  run_directory <- batch_path(target$status$artifacts$run_directory)
  if (!identical(envelope$run_id, run$run_id) || !live_store_matches(envelope$artifacts, run) ||
      !identical(envelope$data$format, "jsonl") || !identical(envelope$data$view, "canonical") ||
      !result_string(run_directory) || !fs::path_has_parent(run_directory, run$store) ||
      !fs::path_has_parent(source, run_directory) || !identical(saved_run_real_path(source), source) ||
      !isTRUE(fs::file_info(source, follow = FALSE, fail = FALSE)$type == "file")) {
    stop("JudgmentLLM returned an export outside the verified original run.", call. = FALSE)
  }
  if (!is.null(report_progress)) report_progress("Copying and verifying the export")
  if (!isTRUE(file.copy(source, files$results, copy.mode = FALSE, copy.date = FALSE))) {
    stop("Could not copy the published results into the export directory.", call. = FALSE)
  }
  check_result_export(envelope, files$results)
  if (sealed) {
    rows <- read_rubric_results(files$results)$results
    if (anyNA(rows$manifest_sha256) || !all(rows$manifest_sha256 == run$source_manifest_sha256)) {
      grouped_decisions_identity_error(run)
    }
    grouped_decisions_preparation_seal(run, target$backend)
  }
  metadata <- reply$stdout
  if (!envelope$data$incomplete_source && !complete_scoring_export(target$status, envelope)) {
    envelope$data$incomplete_source <- TRUE
    metadata <- rubric_encode_json(envelope)
  }
  writeLines(enc2utf8(metadata), files$export, useBytes = TRUE)
  complete <- TRUE
  if (!is.null(report_progress)) report_progress("Verified export saved")
  invisible(files)
}

complete_scoring_export <- function(status, export) {
  data <- status$data
  # The backend's flag reflects the state at reporting time. A run can
  # finish after the export has already selected its result rows.
  identical(status$run_status, "completed") && identical(export$run_status, "completed") &&
    isFALSE(data$executor_active) && isFALSE(data$recovery_required) &&
    isTRUE(data$unresolved_submissions == 0L) &&
    result_count(data$results) && export$data$row_count == data$results
}
