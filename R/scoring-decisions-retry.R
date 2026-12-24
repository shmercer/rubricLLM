#' Inspect or continue a saved Decisions retry selection
#'
#' @param run Original managed Decisions scoring run or saved run directory.
#' @param selection Data frame with character `item_id` and `trait` columns.
#'   Select every member of a physical request together. Omit the selector to
#'   select all eligible groups. An empty data frame selects no groups.
#' @param backend Optional trusted JudgmentLLM console.
#' @param inspect Logical. Inspect eligibility and current group membership offline.
#' @param timeout Optional elapsed time limit in seconds.
#' @param progress Logical or `NULL` for interactive progress.
#' @param action One of `"retry"`, `"new"`, `"resume"` or `"outcome"`.
#' @param selection_file Optional JSON Lines file with one item/trait object per row.
#' @param page_size Maximum physical groups on an inspection page.
#' @param cursor Cursor returned by the preceding page.
#' @param operation_id Optional saved operation ID when reading an earlier outcome.
#' @return Eligibility counts and groups, or the saved operation disposition.
#' @details Production Luna, Gemini Decision 1 and JEV retry remains closed.
#'   Status, eligibility and outcome reads are credential-free. Use
#'   [resume_scoring()] for original recovery. The synthetic route can run one
#'   additional attempt per fully eligible physical group. Repeating a selector
#'   recovers its saved operation. Use `action = "new"` for a later disjoint
#'   selection. When an original cut ID is returned, pass it to
#'   [publish_scoring_results()] with a separate export directory.
#'   A settled nonempty operation supplies `operation$result_reference` and
#'   `operation$usage_reference`. Both name the same cut, which includes results
#'   and usage through the saved operation. Use its `cut_id` to publish that cut.
#' @examples
#' # With a saved synthetic Decisions score run:
#' if (exists("decisions_run", inherits = FALSE)) {
#'   page <- retry_scoring_decisions(decisions_run, inspect = TRUE, page_size = 1L)
#'   if (!is.null(page$cursor)) {
#'     next_page <- retry_scoring_decisions(decisions_run, inspect = TRUE,
#'                                          cursor = page$cursor)
#'   }
#'   retry_scoring_decisions(decisions_run, action = "outcome")
#'   if (any(vapply(page$requests, function(group) {
#'     identical(group$disposition$reason, "eligible_terminal")
#'   }, logical(1)))) {
#'     retried <- retry_scoring_decisions(decisions_run)
#'     retry_scoring_decisions(decisions_run, action = "resume")
#'     outcome <- retry_scoring_decisions(decisions_run, action = "outcome")
#'     if (!is.null(outcome$operation$result_reference)) {
#'       publish_scoring_results(decisions_run,
#'         cut_id = outcome$operation$result_reference$cut_id,
#'         destination = tempfile("decisions-outcome-"), save_reference = FALSE)
#'     }
#'   }
#' }
#' @seealso [scoring_status()], [publish_scoring_results()]
#' @export
retry_scoring_decisions <- function(run, selection = NULL, backend = NULL, inspect = FALSE,
                                    timeout = NULL, progress = NULL, action = "retry",
                                    selection_file = NULL, page_size = 256L, cursor = NULL,
                                    operation_id = NULL) {
  scoring_saved_retry(run, selection, backend, inspect, timeout, progress, action,
                      selection_file, page_size, cursor, operation_id, decisions = TRUE)
}
