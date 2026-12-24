#' Report request-level rubric usage offline
#'
#' @param audit A verified cut from [scoring_results()] or
#'   [read_scoring_live_results()], a `mock/synthetic`
#'   Decisions v1 rubric bundle from
#'   [read_rubric_audit()], or a list of those bundles with one snapshot per run.
#'   Use `read_rubric_audit(..., usage_only = TRUE)` for a larger question
#'   companion when you need only the usage report.
#' @return A data frame with one row per physical attempt for generative cuts
#'   or per physical submission for Decisions cuts, in audit order.
#'   `source_manifest_sha256` and `run_id` scope the local IDs, and `bundle_id`
#'   identifies the selected snapshot. `request_uid` and `attempt_id` link to
#'   normalized results. `task_ids` lists the logical score slots assigned to
#'   the submission, and `n_score_slots` counts them, including slots with no
#'   result yet. Token fields are numeric and unavailable values are `NA`.
#'   `reported_cost_amount` preserves the backend's decimal string alongside
#'   its currency and source. Unavailable cost fields are `NA_character_`.
#'   Verified Gemini and Jev cuts include a `transport_rejection` list-column with
#'   the original definitive rejection evidence or `NULL` for each submission.
#' @details For a verified cut, returns its already verified physical usage.
#'   A generative cut includes `store`, `provider`, `endpoint`,
#'   `requested_model`, `reported_model`, `submission_id`, `observation_id`,
#'   `attempt_state`, `submission_state`, `submission_certainty`,
#'   `invocation_kind`, `observation_kind`, `usage_source` and
#'   `usage_semantics_version`. A prepared attempt remains in the table before
#'   evidence of invocation or usage exists. A prepared submission can already
#'   have an ID. Use `submission_certainty` to count accepted submissions.
#'   Estimated charges, when supplied,
#'   use the separate `estimated_cost_*` fields. Keep the `store`, `run_id` and
#'   `source_manifest_sha256` together when combining independent executions.
#'   A verified Decisions table carries its exact cut digest in
#'   `attr(x, "handoff_sha256")`.
#'   This view also supports the synthetic Decisions v1 format from the
#'   general JudgmentLLM `0.1.0a3` pin in `compatibility.json`.
#'   A retry with a new `submission_id` contributes its own row. The
#'   same logical task can occur in several submissions, so count distinct
#'   task IDs within each run to reconcile logical slots after retries.
#'   The manifest's `physical_requests` counts planned requests. The table
#'   includes the original submissions and their retries.
#'   `invocation_evidence` records what the backend knows about the invocation.
#'   The ledger also includes submissions that were never invoked.
#'   Usage comes from the backend's selected evidence for that submission.
#'   Unavailable totals stay missing even if component counters are reported.
#'
#'   After recovery, replace the earlier snapshot with the new one. Supplying
#'   the same run twice, including different snapshots, raises an error. Keep
#'   `source_manifest_sha256` and `run_id` together when combining independent
#'   runs from different stores. For run totals and completeness of reported
#'   usage and cost, see `audit$manifest$totals` in the original bundle.
#' @seealso [read_rubric_audit()], [read_rubric_results()]
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
scoring_usage <- function(audit, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Scoring usage")
  if (inherits(audit, "rubric_scoring_live_results")) return(audit$usage)
  if (inherits(audit, "rubric_scoring_results")) {
    return(structure(audit$usage, handoff_sha256 = audit$handoff_sha256))
  }
  if (is.list(audit) && live_object(audit[["manifest"]]) &&
      "provenance_manifest_version" %in% names(audit[["manifest"]])) audit <- list(audit)
  if (!is.list(audit) || !length(audit) || !all(vapply(audit, function(bundle) {
    result_has_fields(bundle, c("manifest", "physical", "questions")) &&
      live_object(bundle$manifest) &&
      identical(bundle$manifest[["provenance_manifest_version"]], 1L) &&
      result_sha256(bundle$manifest[["source_manifest_sha256"]]) &&
      result_sha256(bundle$manifest[["bundle_id"]]) &&
      result_string(bundle$manifest[["run_id"]]) &&
      is.list(bundle$physical) && is.list(bundle$questions)
  }, logical(1)))) {
    stop("Supply a verified generative or Decisions cut, a synthetic (mock/synthetic) Decisions v1 rubric audit bundle from read_rubric_audit(), or a list of those bundles.",
         call. = FALSE)
  }

  manifest <- lapply(audit, `[[`, "manifest")
  run_keys <- data.frame(
    source_manifest_sha256 = vapply(manifest, `[[`, "", "source_manifest_sha256"),
    run_id = vapply(manifest, `[[`, "", "run_id"), row.names = NULL
  )
  if (anyDuplicated(run_keys)) {
    stop("Supply only one audit snapshot per run. After recovery, replace the earlier snapshot.",
         call. = FALSE)
  }
  rows <- lapply(seq_along(audit), function(index) {
    if (!is.null(report_progress)) report_progress("Aggregating verified physical usage",
                                                   index - 1L, length(audit), unit = "cuts")
    decisions_usage_rows(audit[[index]])
  })
  usage <- do.call(rbind, rows)
  if (!is.null(report_progress)) report_progress("Verified usage ready")
  usage
}

decisions_usage_counters <- c("input_tokens", "output_tokens", "total_tokens",
                              "cache_read_tokens", "cache_write_tokens", "reasoning_tokens")

decisions_usage_rows <- function(audit) {
  manifest <- audit$manifest
  physical <- audit$physical
  identities <- lapply(physical, `[[`, "identity")
  question_ids <- lapply(audit$questions, `[[`, "identity")
  check_audit_identities(identities, "submission_id", manifest$run_id)
  check_audit_identities(question_ids, "submission_id", manifest$run_id, unique = FALSE)
  submission_id <- vapply(identities, `[[`, "", "submission_id")
  request_uid <- vapply(identities, `[[`, "", "request_uid")
  attempt_id <- vapply(identities, `[[`, "", "attempt_id")
  submission <- match(vapply(question_ids, `[[`, "", "submission_id"), submission_id)
  if (anyNA(submission) ||
      !identical(request_uid[submission], vapply(question_ids, `[[`, "", "request_uid")) ||
      !identical(attempt_id[submission], vapply(question_ids, `[[`, "", "attempt_id"))) {
    stop("Decisions audit questions must match their physical submission identities.", call. = FALSE)
  }
  tasks <- vapply(audit$questions, decisions_usage_task, character(1))
  if (anyDuplicated(data.frame(submission, tasks))) {
    stop("Duplicate score task in one Decisions submission.", call. = FALSE)
  }
  task_ids <- unname(split(tasks, factor(submission, levels = seq_along(physical))))

  usage <- lapply(physical, `[[`, "selected_usage")
  cost <- lapply(usage, `[[`, "reported_cost")
  tokens <- decisions_usage_counters
  counts <- stats::setNames(lapply(tokens, function(field) {
    vapply(usage, function(record) {
      value <- record[[field]]
      if (is.null(value)) return(NA_real_)
      if (!result_count(value)) stop("Invalid Decisions usage counter: ", field, call. = FALSE)
      value
    }, numeric(1))
  }), tokens)
  text_field <- function(records, field) {
    vapply(records, function(record) {
      value <- record[[field]]
      if (is.null(value)) NA_character_ else value
    }, character(1))
  }
  data.frame(
    source_manifest_sha256 = rep(manifest$source_manifest_sha256, length(physical)),
    run_id = rep(manifest$run_id, length(physical)),
    bundle_id = rep(manifest$bundle_id, length(physical)),
    request_uid = request_uid, attempt_id = attempt_id, submission_id = submission_id,
    n_score_slots = lengths(task_ids), task_ids = I(task_ids),
    invocation_evidence = text_field(physical, "invocation_evidence"),
    usage_selection = text_field(physical, "usage_selection"),
    usage_source = text_field(usage, "usage_source"),
    as.data.frame(counts),
    reported_cost_amount = text_field(cost, "amount"),
    reported_cost_currency = text_field(cost, "currency"),
    reported_cost_source = text_field(cost, "source")
  )
}

decisions_usage_task <- function(row) {
  question <- row[["question"]]
  if (!live_object(question) || !identical(question[["kind"]], "score") ||
      !result_string(question[["trait_id"]]) || !result_string(question[["task_id"]])) {
    stop("Expected Decisions rubric score questions with trait and task IDs.", call. = FALSE)
  }
  question[["task_id"]]
}
