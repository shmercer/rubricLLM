#' Summarize a verified native Batch cut offline
#'
#' @param object The verified audit returned by [scoring_batch_provenance()].
#' @param ... Unused.
#' @return A printable list with the run ID, source manifest SHA-256, bundle
#'   ID and the following summaries:
#'   * `outcomes` counts committed logical result rows by recorded status.
#'   * `scores` gives the count and primary-score range for complete rows
#'     by trait and score kind, in the original rubric codes.
#'   * `members` counts prepared member attempts by receipt state. Members of
#'     accepted jobs without receipts are `"pending"`. Prepared members
#'     without accepted jobs or receipts are `"no_accepted_job"`.
#'     `n_observed_attempts` counts attempts with a retained member receipt.
#'   * `tokens` gives the number of attempts reporting each counter and its
#'     total. A total is `NA` if any prepared member lacks the counter, or
#'     if the cut is empty. Cache and reasoning counters can overlap other
#'     counters. For ordinary multi-job Responses and combined retry cuts, `known_total` also
#'     gives the subtotal from attempts reporting that counter. An empty
#'     set of reports gives an unavailable subtotal.
#'   * `reported_charges` counts attempts by exact reported decimal amount,
#'     currency and source. `n_observed_attempts_without_reported_charge`
#'     counts observed attempts without a reported amount. `estimated_cost`
#'     is `NA` because the verified usage reader supplies no cost estimate.
#' @details The summary uses the verified cut in memory. A grouped response
#'   contributes one set of physical usage counters. An observed retry
#'   contributes its own counters. Reported zeros remain zero. Use
#'   `object$results` for exact result identities and score codes.
#' @examples
#' \dontrun{
#' audit <- scoring_batch_provenance("messages-batch")
#' summary(audit)
#' }
#' @seealso [scoring_batch_usage()]
#' @export
summary.rubric_batch_audit <- function(object, ...) {
  if (!identical(object$verification, "verified")) {
    stop("Expected a verified audit from scoring_batch_provenance().", call. = FALSE)
  }
  batch_audit_summary(object, batch_usage_rows(object),
                      known_tokens = isTRUE(object$original_multi_job) || isTRUE(object$includes_retries))
}

batch_audit_summary <- function(object, usage, known_tokens = FALSE) {
  counters <- usage[batch_usage_counters]
  n_reporting <- unname(colSums(!is.na(counters)))
  known <- unname(vapply(counters, sum, numeric(1), na.rm = TRUE))
  known[n_reporting == 0L] <- NA_real_
  tokens <- data.frame(
    counter = names(counters),
    n_attempts_reporting = n_reporting,
    total = ifelse(n_reporting == nrow(usage), known, NA_real_)
  )
  if (known_tokens) tokens$known_total <- known

  observed <- !is.na(usage$observation_id)
  reported <- !is.na(usage$reported_cost_amount)
  charges <- usage[reported, c("reported_cost_amount", "reported_cost_currency",
                               "reported_cost_source")]
  charge_groups <- unique(charges)
  charge_group <- match(analysis_key(charges, names(charges)),
                        analysis_key(charge_groups, names(charges)))
  row.names(charge_groups) <- NULL
  charge_groups$n_attempts <- tabulate(charge_group, nrow(charge_groups))

  structure(list(
    run_id = object$manifest$run_id,
    source_manifest_sha256 = object$manifest$cut$source_manifest_sha256,
    bundle_id = object$manifest$bundle_id,
    outcomes = table(object$results$status),
    scores = scoring_summary_ranges(object$results),
    members = table(usage$member_state),
    n_observed_attempts = sum(observed),
    tokens = tokens,
    reported_charges = charge_groups,
    n_observed_attempts_without_reported_charge = sum(observed & !reported),
    estimated_cost = NA_real_
  ), class = "summary_rubric_batch_audit")
}

#' @export
print.summary_rubric_batch_audit <- function(x, ...) {
  cat("Native Batch results for run ", encodeString(x$run_id, quote = '"'), "\n",
      "Bundle ID ", x$bundle_id, "\n\n", sep = "")
  cat(sum(x$outcomes), "committed logical result rows\n")
  if (length(x$outcomes)) print(x$outcomes)
  if (nrow(x$scores)) {
    scores <- stats::setNames(x$scores, c("Trait", "Score kind", "Scores", "Min", "Max"))
    print(scores, row.names = FALSE)
  }
  cat("\n", x$n_observed_attempts, " of ", sum(x$members),
      " prepared member attempts with receipts\n", sep = "")
  if (length(x$members)) print(x$members)
  tokens <- stats::setNames(x$tokens, c("Counter", "Attempts reporting", "Total",
                                       if ("known_total" %in% names(x$tokens)) "Known subtotal"))
  tokens$Total <- ifelse(is.na(tokens$Total), "unavailable", format(tokens$Total, trim = TRUE))
  print(tokens, row.names = FALSE, na.print = "unavailable")
  cat("\nReported provider charges\n")
  if (nrow(x$reported_charges)) {
    charges <- stats::setNames(x$reported_charges, c("Amount", "Currency", "Source", "Attempts"))
    print(charges, row.names = FALSE)
  }
  cat(x$n_observed_attempts_without_reported_charge, "observed attempts without a reported charge\n")
  cat("Estimated cost unavailable\n")
  invisible(x)
}
