#' Build offline score and probability tables
#'
#' @param results The list returned by [read_rubric_results()], the verified
#'   cut returned by [scoring_results()], or coverage from
#'   [scoring_batch_coverage()].
#' @param layout Score table layout, `"long"` or `"wide"`.
#' @param value For a wide score table, the exact field to put in each cell.
#'   Choose `"category_label"`, `"numeric_category_value"`,
#'   `"modal_category_label"`, `"modal_numeric_category_value"`,
#'   `"expected_value"`, or `"primary_score"`. The last can mix score kinds.
#' @param attempt_ids Optional data frame with character columns `run_id`,
#'   `task_id`, and `attempt_id`. Each row must match an imported result and
#'   each run/task can have at most one explicit choice.
#' @return A data frame. `attr(x, "attempts")` contains the original attempt
#'   keys, request IDs, item and trait IDs, status, errors, audit references,
#'   score kind and selection flag for every imported row. Use these fields
#'   to link back to the normalized results or the original audit exports.
#'   `attr(x, "attempt_counts")` gives `n_attempts`, `n_complete`, and
#'   `n_failed` per run/task in first appearance order. Each imported status
#'   other than `complete` counts toward `n_failed`. `attr(x, "export")` is the
#'   original control envelope if supplied at import, including its
#'   completeness flag. Wide tables record the score field in `attr(x, "value")`.
#'   Tables from a verified cut also carry `handoff_sha256` and `bundle_id`
#'   attributes when available. Tables from Batch coverage carry the verified
#'   `planned_assessments` and exact `bundle_id` as attributes.
#' @details A task is identified by `run_id` and `task_id`. For tasks without
#'   an explicit choice, the sole `complete` attempt is selected when present.
#'   Multiple complete attempts for one task require an explicit choice. A
#'   task with only unsuccessful attempts has no default selection. Explicit
#'   choices can refer to unsuccessful attempts. Row order and attempt IDs
#'   carry no timestamp meaning.
#'
#'   Long scores retain the original columns for the chosen attempts and all
#'   unsuccessful attempts in export order. `selected_attempt` records the
#'   choice separately from status. The probability table uses the same rows
#'   and gives one row per resolved level in rubric order, with `level_order`
#'   (starting at 1), `label`, `numeric_value`, and `probability`. An absent
#'   distribution has `NA` for each probability. Reported values are copied
#'   directly, including zeros.
#'
#'   Wide scores have one row per observed run/item and one `trait_` column
#'   per observed trait ID, both in first appearance order. More than one
#'   logical task for a run/item/trait cell is an error. Cells contain the
#'   supplied field from the chosen complete attempt, or a typed `NA` for a
#'   missing task, unsuccessful selection, or unavailable value. The attempt
#'   attribute retains the identities and outcomes behind these cells.
#'
#'   With [scoring_batch_coverage()] input, both score layouts use the
#'   verified plan. The long table has one row with missing outcome and
#'   score fields for each assessment with no result in the selected cut.
#'   The wide table includes completely missing essays and traits. Missing
#'   assessments add no attempts or probability rows.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
#' @examples
#' path <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
#' results <- read_rubric_results(path)
#' choices <- data.frame(run_id = "synthetic-run", task_id = "rubric-task-002",
#'                       attempt_id = "attempt-1")
#' scores <- as_score_table(results, layout = "wide", value = "expected_value",
#'                          attempt_ids = choices)
#' scores
#' attr(scores, "attempt_counts")
#' as_probability_table(results, attempt_ids = choices)
as_score_table <- function(results, layout = c("long", "wide"), value = NULL,
                           attempt_ids = NULL, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Score table")
  layout <- match.arg(layout)
  if (layout == "wide") {
    fields <- c("category_label", "numeric_category_value", "modal_category_label",
                "modal_numeric_category_value", "expected_value", "primary_score")
    if (!result_string(value) || !value %in% fields) {
      stop("Wide scores require an explicit `value`. Choose ",
           paste(fields, collapse = ", "), ".", call. = FALSE)
    }
  } else if (!is.null(value)) {
    stop("`value` applies only to wide scores.", call. = FALSE)
  }

  if (!is.null(report_progress)) report_progress("Checking result and attempt identities")
  analysis <- rubric_analysis(results, attempt_ids)
  if (!is.null(report_progress)) report_progress("Assembling the score table")
  if (layout == "wide") {
    table <- wide_score_table(analysis, value)
    attr(table, "value") <- value
  } else {
    table <- analysis$rows[analysis$visible, ]
    if (!is.null(analysis$plan)) table <- analysis_include_missing(table, analysis$plan)
    row.names(table) <- NULL
  }
  if (!is.null(report_progress)) report_progress("Score table ready")
  analysis_metadata(table, analysis)
}

#' @rdname as_score_table
#' @export
as_probability_table <- function(results, attempt_ids = NULL, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Probability table")
  if (!is.null(report_progress)) report_progress("Checking result and attempt identities")
  analysis <- rubric_analysis(results, attempt_ids)
  visible <- which(analysis$visible)
  levels <- analysis$rows$resolved_levels[visible]
  probabilities <- analysis$rows$probabilities[visible]
  if (!is.null(report_progress)) report_progress("Expanding the reported rubric probabilities")
  sizes <- vapply(levels, nrow, integer(1))
  table <- analysis$attempts[rep(visible, sizes), ]
  table$level_order <- sequence(sizes)
  table$label <- as.character(unlist(lapply(levels, `[[`, "label")))
  table$numeric_value <- as.numeric(unlist(lapply(levels, `[[`, "numeric_value")))
  table$probability <- as.numeric(unlist(Map(function(p, size) {
    if (is.null(p)) rep(NA_real_, size) else p
  }, probabilities, sizes)))
  row.names(table) <- NULL
  if (!is.null(report_progress)) report_progress("Probability table ready")
  analysis_metadata(table, analysis)
}

analysis_task_fields <- c("run_id", "task_id")
analysis_attempt_fields <- c(analysis_task_fields, "attempt_id")
analysis_cell_fields <- c("run_id", "item_id", "trait_id")

rubric_analysis <- function(results, attempt_ids) {
  rows <- if (is.list(results)) results[["results"]] else NULL
  if (!is.data.frame(rows) || !identical(names(rows), names(result_schema)) ||
      !all(rows$schema_version %in% 1) || !all(rows$task_kind %in% "rubric")) {
    stop(paste("`results` must come from `read_rubric_results()`,",
               "`scoring_results()`, or `scoring_batch_coverage()`."),
         call. = FALSE)
  }
  for (field in unique(c(analysis_attempt_fields, analysis_cell_fields, "request_uid"))) {
    assessment_text(rows[[field]], field, kind = "id")
  }

  task_key <- analysis_key(rows, analysis_task_fields)
  attempt_key <- analysis_key(rows, analysis_attempt_fields)
  if (anyDuplicated(attempt_key)) {
    stop("Duplicate rubric result for the same run, task and attempt.", call. = FALSE)
  }
  first <- !duplicated(task_key)
  group <- match(task_key, task_key[first])
  counts <- rows[first, c(analysis_task_fields, "item_id", "trait_id")]
  if (anyDuplicated(unique(rows[names(counts)])[analysis_task_fields])) {
    stop("A run/task must refer to one item and trait.", call. = FALSE)
  }
  complete <- rows$status == "complete"
  counts$n_attempts <- tabulate(group, nrow(counts))
  counts$n_complete <- tabulate(group[complete], nrow(counts))
  counts$n_failed <- counts$n_attempts - counts$n_complete
  row.names(counts) <- NULL

  explicit <- analysis_choices(attempt_ids, attempt_key)
  overridden <- group %in% group[explicit]
  ambiguous <- which(counts$n_complete[group] > 1L & !overridden)
  if (length(ambiguous)) {
    i <- ambiguous[[1L]]
    stop(sprintf("Multiple complete attempts for run %s, task %s. Supply `attempt_ids`.",
                 encodeString(rows$run_id[[i]], quote = '"'),
                 encodeString(rows$task_id[[i]], quote = '"')), call. = FALSE)
  }
  rows$selected_attempt <- complete & !overridden
  rows$selected_attempt[explicit] <- TRUE
  attempts <- rows[c(analysis_attempt_fields, "request_uid", "item_id", "trait_id",
                     "status", "error_kind", "error_message", "raw_response_path",
                     "prompt_path", "manifest_sha256", "primary_score_kind",
                     "selected_attempt")]
  row.names(attempts) <- NULL

  plan <- if (inherits(results, "rubric_batch_coverage")) batch_analysis_plan(results, rows)
  cut <- if (!is.null(plan)) results$cut else if (inherits(results, "rubric_scoring_results")) {
    results[c("handoff_sha256", "bundle_id")]
  }
  list(rows = rows, visible = rows$selected_attempt | !complete,
       attempts = attempts, counts = counts, export = results[["export"]], cut = cut,
       plan = plan)
}

batch_analysis_plan <- function(coverage, rows) {
  plan <- coverage$assessments
  fields <- c(analysis_task_fields, "item_id", "trait_id", "request_uid")
  if (!is.data.frame(plan) || !all(c(fields, "requested_model") %in% names(plan)) ||
      anyDuplicated(plan[analysis_task_fields]) || anyDuplicated(plan[analysis_cell_fields]) ||
      !all(plan$run_id %in% coverage$cut$run_id)) {
    stop("The Batch coverage does not contain one assessment per planned scoring cell.",
         call. = FALSE)
  }
  for (field in fields) assessment_text(plan[[field]], field, kind = "id")
  if (!all(analysis_key(rows, fields) %in% analysis_key(plan, fields))) {
    stop("The Batch results do not match the original assessment plan.", call. = FALSE)
  }
  plan
}

analysis_include_missing <- function(table, plan) {
  plan_key <- analysis_key(plan, analysis_task_fields)
  observed <- analysis_key(table, analysis_task_fields)
  missing <- plan[!plan_key %in% observed, , drop = FALSE]
  blank <- table[rep(NA_integer_, nrow(missing)), , drop = FALSE]
  fields <- c(analysis_task_fields, "item_id", "trait_id", "request_uid")
  blank[fields] <- missing[fields]
  blank$model <- missing$requested_model
  blank$mode <- rep("batch_native", nrow(blank))
  blank$task_kind <- rep("rubric", nrow(blank))
  blank$selected_attempt <- rep(FALSE, nrow(blank))
  scores <- rbind(table, blank)
  scores[order(match(analysis_key(scores, analysis_task_fields), plan_key)), , drop = FALSE]
}

analysis_choices <- function(attempt_ids, attempt_key) {
  if (is.null(attempt_ids)) {
    return(integer())
  }
  if (!is.data.frame(attempt_ids) || anyDuplicated(names(attempt_ids)) ||
      !setequal(names(attempt_ids), analysis_attempt_fields)) {
    stop("`attempt_ids` must be a data frame with `run_id`, `task_id` and `attempt_id`.",
         call. = FALSE)
  }
  for (field in analysis_attempt_fields) {
    assessment_text(attempt_ids[[field]], paste0("attempt_ids$", field), kind = "id")
  }
  if (anyDuplicated(attempt_ids[analysis_task_fields])) {
    stop("Supply at most one choice in `attempt_ids` for each run/task.", call. = FALSE)
  }
  index <- match(analysis_key(attempt_ids, analysis_attempt_fields), attempt_key)
  if (anyNA(index)) {
    assessment_invalid("attempt_ids", "must match an imported run/task/attempt", is.na(index))
  }
  index
}

analysis_key <- function(rows, fields) {
  # Validated IDs cannot contain tabs, including inside an ID.
  do.call(paste, c(unname(as.list(rows[fields])), sep = "\t", recycle0 = TRUE))
}

wide_score_table <- function(analysis, value) {
  if (anyDuplicated(analysis$counts[analysis_cell_fields])) {
    stop("Duplicate wide score cell. Each run/item/trait must have one logical task.",
         call. = FALSE)
  }
  rows <- analysis$rows
  item_fields <- c("run_id", "item_id")
  item_key <- analysis_key(rows, item_fields)
  first <- !duplicated(item_key)
  items <- rows[first, item_fields]
  traits <- unique(rows$trait_id)
  if (!is.null(analysis$plan)) {
    items <- unique(analysis$plan[item_fields])
    traits <- unique(analysis$plan$trait_id)
  }
  columns <- paste0("trait_", traits, recycle0 = TRUE)
  values <- matrix(rows[[value]][NA_integer_], nrow(items), length(traits),
                   dimnames = list(NULL, columns))
  chosen <- rows$selected_attempt & rows$status == "complete"
  cells <- cbind(match(item_key[chosen], analysis_key(items, item_fields)),
                 match(rows$trait_id[chosen], traits))
  values[cells] <- rows[[value]][chosen]
  row.names(items) <- NULL
  cbind(items, as.data.frame(values, check.names = FALSE))
}

analysis_metadata <- function(table, analysis) {
  structure(table, attempts = analysis$attempts, attempt_counts = analysis$counts,
            export = analysis$export, handoff_sha256 = analysis$cut$handoff_sha256,
            bundle_id = analysis$cut$bundle_id, planned_assessments = analysis$plan)
}
