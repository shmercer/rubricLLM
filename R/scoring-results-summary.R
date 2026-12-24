#' Summarize a verified Decisions rubric cut offline
#'
#' @param object The verified cut returned by [scoring_results()].
#' @param ... Unused.
#' @return A printable list with the run ID, source manifest SHA-256, handoff
#'   SHA-256 and bundle ID, and the following summaries:
#'   * `outcomes` counts logical results by status.
#'   * `scores` gives the count and observed primary-score range for each trait
#'     and score kind among complete results.
#'   * `evidence` counts logical results with native probabilities, reported
#'     confidence and a reported category selection. Use [as_score_table()]
#'     for the actual confidence and selection values and
#'     [as_probability_table()] for each published distribution and its codes.
#'   * `invocations` counts physical submissions by invocation evidence.
#'   * `tokens` gives the number of physical submissions reporting each counter
#'     and its total. A total is `NA` when any submission lacks that counter.
#'     Cache and reasoning counters can overlap other counters.
#'   * `reported_charges` counts submissions by exact reported decimal amount,
#'     currency and source. `n_submissions_without_reported_charge` gives the
#'     count with no reported charge. `estimated_cost` is `NA` because the
#'     verified Decisions contract has no applicable cost estimate.
#' @details The summary operates entirely on the cut already in memory.
#'   A grouped request contributes one physical usage row irrespective of
#'   how many trait questions it contains. Zero counters and zero charges
#'   contribute only when reported. Score ranges use the original rubric
#'   codes and expectations without pooling traits or score kinds.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
summary.rubric_scoring_results <- function(object, ..., progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Scoring summary")
  if (!is.null(report_progress)) report_progress("Checking scores and physical usage")
  scores <- as_score_table(object, progress = FALSE)
  usage <- scoring_usage(object, progress = FALSE)

  counters <- usage[decisions_usage_counters]
  tokens <- data.frame(
    counter = names(counters),
    n_submissions_reporting = unname(colSums(!is.na(counters))),
    total = unname(vapply(counters, function(x) if (length(x)) sum(x) else NA_real_, numeric(1)))
  )
  reported <- !is.na(usage$reported_cost_amount)
  charges <- usage[reported, c("reported_cost_amount", "reported_cost_currency",
                               "reported_cost_source")]
  charge_groups <- unique(charges)
  charge_group <- match(analysis_key(charges, names(charges)),
                        analysis_key(charge_groups, names(charges)))
  row.names(charge_groups) <- NULL
  charge_groups$n_submissions <- tabulate(charge_group, nrow(charge_groups))

  if (!is.null(report_progress)) report_progress("Summarizing the verified result cut")
  structure(list(
    run_id = unique(usage$run_id),
    source_manifest_sha256 = unique(usage$source_manifest_sha256),
    handoff_sha256 = object$handoff_sha256,
    bundle_id = object$bundle_id,
    outcomes = table(scores$status),
    scores = scoring_summary_ranges(scores),
    evidence = c(
      native_probabilities = sum(lengths(scores$probabilities) > 0L),
      reported_confidence = sum(!is.na(scores$confidence)),
      reported_selection = sum(!is.na(scores$category_label))
    ),
    invocations = table(usage$invocation_evidence),
    tokens = tokens,
    reported_charges = charge_groups,
    n_submissions_without_reported_charge = sum(!reported),
    estimated_cost = NA_real_
  ), class = "summary_rubric_scoring_results")
}

scoring_summary_ranges <- function(scores) {
  complete <- scores[scores$status == "complete", ]
  groups <- unique(complete[c("trait_id", "primary_score_kind")])
  group <- match(analysis_key(complete, names(groups)), analysis_key(groups, names(groups)))
  values <- split(complete$primary_score, factor(group, levels = seq_len(nrow(groups))))
  row.names(groups) <- NULL
  groups$n_scores <- lengths(values)
  groups$min_score <- vapply(values, min, numeric(1))
  groups$max_score <- vapply(values, max, numeric(1))
  groups
}

#' @export
print.summary_rubric_scoring_results <- function(x, ...) {
  cat("Decisions results for run ", encodeString(x$run_id, quote = '"'), "\n",
      "Handoff SHA-256 ", x$handoff_sha256, "\n\n", sep = "")
  cat(sum(x$outcomes), "logical results\n")
  print(x$outcomes)
  if (nrow(x$scores)) print(x$scores, row.names = FALSE)
  cat("\nLogical results with evidence\n")
  print(x$evidence)
  cat("\n", sum(x$invocations), " physical submissions\n", sep = "")
  print(x$invocations)
  print(x$tokens, row.names = FALSE, na.print = "unavailable")
  cat("\nReported charges\n")
  if (nrow(x$reported_charges)) print(x$reported_charges, row.names = FALSE)
  cat(x$n_submissions_without_reported_charge, "submissions without a reported charge\n")
  cat("Estimated cost unavailable\n")
  invisible(x)
}
