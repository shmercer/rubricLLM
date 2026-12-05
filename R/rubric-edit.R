#' Start an editable rubric
#'
#' @param n_traits Number of traits, a positive whole number.
#' @param n_levels Number of categories per trait (at least two). Supply one
#'   whole number for a common size or one per trait in trait order.
#' @return A validated [rubric_spec()] with placeholder IDs, names and category
#'   labels, empty guidance and descriptors, and implicit zero-based codes.
#' @details Use [as_rubric_table()] to get an editable data frame or
#'   [write_rubric()] with a CSV, TSV, Markdown or other supported file path
#'   to create an editable file. Replace the placeholders and supply your own
#'   assessment guidance before using the rubric.
#' @export
#' @examples
#' draft <- rubric_template(n_traits = 2, n_levels = c(3, 2))
#' as_rubric_table(draft, "wide")
#' markdown <- tempfile(fileext = ".md")
#' write_rubric(draft, markdown)
#' identical(read_rubric(markdown), draft)
#' unlink(markdown)
rubric_template <- function(n_traits = 1L, n_levels = 2L) {
  whole_counts <- function(x, minimum) {
    is.vector(x, "numeric") &&
      all(is.finite(x) & x >= minimum & x <= .Machine$integer.max & x == floor(x))
  }
  if (length(n_traits) != 1L || !whole_counts(n_traits, 1L)) {
    stop("`n_traits` must be one positive whole number.", call. = FALSE)
  }
  if (!length(n_levels) %in% c(1L, n_traits) || !whole_counts(n_levels, 2L)) {
    stop("`n_levels` must supply one whole number of at least two, or one per trait.",
         call. = FALSE)
  }
  n_levels <- rep_len(n_levels, n_traits)
  traits <- lapply(seq_len(n_traits), function(i) {
    levels <- lapply(paste("Level", seq_len(n_levels[[i]])), rubric_level)
    rubric_trait(paste0("trait-", i), paste("Trait", i), "", levels)
  })
  rubric_spec("rubric", "Rubric name", traits)
}

#' Edit a copy of a rubric
#'
#' @param rubric A [rubric_spec()] object.
#' @param edit A function that takes an [as_rubric_table()] data frame and
#'   returns the edited data frame. Return `NULL` to cancel. If `edit` is
#'   `NULL`, open a temporary Markdown copy in R's configured file editor.
#' @param layout Table layout for the edit function, `"long"` (default if
#'   `NULL`) or `"wide"`. Applies only when supplying an edit function.
#' @return The validated edited `rubric_spec`, or the original rubric when
#'   the edit is canceled.
#' @details The function form works in scripts. Opening a file editor
#'   requires an interactive R session and an editor configured to wait
#'   until you close the file. Save the temporary file in the editor to
#'   accept the edit. Closing without changes cancels it. Invalid edits raise
#'   an error. For a draft file you can keep editing after a validation error,
#'   use [write_rubric()] and [read_rubric()] with a path of your choice.
#'
#'   Edits return a separate in-memory rubric. To persist a revision, call
#'   [write_rubric()] with an explicit destination. Replacing an existing file
#'   requires `overwrite = TRUE`. Use a new path for a revision of a rubric
#'   already used in a sealed run.
#' @export
#' @examples
#' draft <- rubric_template()
#' revised <- edit_rubric(draft, function(table) {
#'   table$trait_name <- "Evidence"
#'   table$descriptor[table$level_order == 1L] <- "No evidence is given."
#'   table
#' })
#' print(revised)
edit_rubric <- function(rubric, edit = NULL, layout = NULL) {
  rubric <- validate_rubric_object(rubric)
  if (is.function(edit)) {
    layout <- if (is.null(layout)) "long" else match.arg(layout, c("long", "wide"))
    edited <- edit(as_rubric_table(rubric, layout))
    if (is.null(edited)) {
      return(rubric)
    }
    return(rubric_from_data_frame(edited, layout))
  }
  if (!is.null(edit)) {
    stop("`edit` must be a function or NULL.", call. = FALSE)
  }
  if (!is.null(layout)) {
    stop("`layout` applies only to a table edit function.", call. = FALSE)
  }
  if (!rubric_interactive()) {
    stop("Opening a rubric editor requires an interactive R session. Supply an `edit` function or use `write_rubric()` and `read_rubric()`.",
         call. = FALSE)
  }

  directory <- tempfile("rubric-edit-")
  if (!dir.create(directory, mode = "0700")) {
    stop("Could not create a temporary rubric editing directory.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE))
  path <- file.path(directory, "rubric.md")
  write_rubric(rubric, path)
  original_text <- rubric_read_text(path)
  result <- utils::file.edit(path)
  if (identical(result, FALSE) || !file.exists(path) ||
      identical(rubric_read_text(path), original_text)) {
    return(rubric)
  }
  read_rubric(path)
}

rubric_interactive <- function() interactive()
