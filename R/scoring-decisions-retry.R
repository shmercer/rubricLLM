#' Inspect or continue a saved Decisions retry selection
#'
#' @param run Original managed Decisions scoring run or saved run directory.
#' @param selection Data frame with character `item_id` and `trait` columns.
#'   Select every member of a physical request together. Omit the selector to
#'   select all eligible groups. An explicit empty selector such as
#'   `data.frame(item_id = character(), trait = character())` dispatches nothing.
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
#'   first_page <- retry_scoring_decisions(decisions_run, inspect = TRUE, page_size = 1L)
#'   eligible_groups <- first_page$counts$eligible_terminal$physical
#'   if (is.null(eligible_groups)) eligible_groups <- 0L
#'
#'   # Opt in only if you intend to send eligible requests and incur charges.
#'   retry_requested <- FALSE
#'   # When retrying, TRUE selects one eligible group.
#'   retry_one_group <- FALSE
#'   if (retry_requested && eligible_groups > 0L) {
#'     retried <- if (retry_one_group) {
#'       page <- first_page
#'       repeat {
#'         eligible <- Filter(function(group) {
#'           identical(group$disposition$reason, "eligible_terminal")
#'         }, page$requests)
#'         if (length(eligible) || is.null(page$cursor)) break
#'         page <- retry_scoring_decisions(decisions_run, inspect = TRUE,
#'                                         page_size = 1L, cursor = page$cursor)
#'       }
#'       if (length(eligible)) {
#'         # Supply every saved member of this physical group.
#'         members <- eligible[[1L]]$members
#'         selection <- data.frame(
#'           item_id = vapply(members, `[[`, character(1), "item_id"),
#'           trait = vapply(members, `[[`, character(1), "trait"))
#'         retry_scoring_decisions(decisions_run, selection = selection)
#'       }
#'     } else {
#'       # Omitting selection retries all eligible groups across all pages.
#'       retry_scoring_decisions(decisions_run)
#'     }
#'     if (!is.null(retried)) {
#'       # Use action = "resume" to continue an interrupted selection.
#'       outcome <- retry_scoring_decisions(decisions_run, action = "outcome",
#'                                          operation_id = retried$operation$operation_id)
#'       if (!is.null(outcome$operation$result_reference)) {
#'         publish_scoring_results(decisions_run,
#'           cut_id = outcome$operation$result_reference$cut_id,
#'           destination = tempfile("decisions-outcome-"), save_reference = FALSE)
#'       }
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
