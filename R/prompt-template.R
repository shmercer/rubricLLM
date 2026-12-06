#' Author a custom prompt template
#'
#' @param source One nonblank character string containing the source.
#' @param kind `"generative"` for a rubric prompt, or `"decisions"` for a
#'   Decisions question rendered separately from the shared response.
#' @param mode `"simple"` for substitutions, or `"advanced"` to request
#'   JudgmentLLM's sandboxed Jinja renderer when configuring scoring.
#' @param template An object from `prompt_template()`.
#' @return `prompt_template()` returns a `rubricllm_prompt_template` with
#'   `kind`, `mode`, UTF-8 `source`, and `source_sha256` (SHA-256 of the exact
#'   UTF-8 source bytes). `validate_prompt_template()` checks these fields
#'   and invisibly returns the validated template.
#' @details Authoring and registry operations treat source as inert text.
#'   Confirm syntax, sandbox restrictions, renderer limits and inclusion of
#'   protected blocks with [validate_scoring()] and [preview_scoring()] against
#'   the installed JudgmentLLM and the intended configuration.
#'
#'   Generative simple templates use `{{ rubric }}` (or `trait` or
#'   `criterion`), `{{ response }}`, `{{ output_instructions }}`, and
#'   `{{ exemplars }}` when exemplars are supplied. Keep each protected block
#'   intact and include the exemplars in their configured order. Decisions
#'   question templates use rubric, output instructions and selected exemplars.
#'   The backend sends the response as shared input. Set any Decisions output
#'   instruction override as plain text with [prompt_spec()].
#'
#'   Export edited source explicitly with [write_prompt_template()]. Use its
#'   path in [prompt_spec()] and set `advanced = TRUE` for advanced source.
#' @seealso [read_prompt_template()], [prompt_template_registry()]
#' @examples
#' draft <- prompt_template(
#'   "Read the whole response.\n{{ rubric }}\n{{ exemplars }}\n{{ output_instructions }}\n{{ response }}"
#' )
#' validate_prompt_template(draft)
#' @export
prompt_template <- function(source, kind = c("generative", "decisions"),
                            mode = c("simple", "advanced")) {
  new_prompt_template(source, match.arg(kind), match.arg(mode))
}

new_prompt_template <- function(source, kind, mode) {
  source <- unname(assessment_text(source, "source", 1L))
  if (grepl(paste0("\\A", assessment_whitespace, "*\\z"), source, perl = TRUE)) {
    stop("Template source must be nonblank.", call. = FALSE)
  }
  if (!isTRUE(kind %in% c("generative", "decisions")) || !is.character(kind)) {
    stop("Template kind must be generative or decisions.", call. = FALSE)
  }
  if (!isTRUE(mode %in% c("simple", "advanced")) || !is.character(mode)) {
    stop("Template mode must be simple or advanced.", call. = FALSE)
  }
  structure(list(kind = unname(kind), mode = unname(mode), source = source,
                 source_sha256 = digest::digest(charToRaw(source), algo = "sha256", serialize = FALSE)),
            class = "rubricllm_prompt_template")
}

#' @rdname prompt_template
#' @export
validate_prompt_template <- function(template) {
  if (!inherits(template, "rubricllm_prompt_template")) {
    stop("Supply a template from prompt_template().", call. = FALSE)
  }
  rubric_fields(template, c("kind", "mode", "source", "source_sha256"),
                character(), "Prompt template")
  checked <- new_prompt_template(template$source, template$kind, template$mode)
  if (!identical(checked$source_sha256, template$source_sha256)) {
    stop("Template source does not match its SHA-256 commitment. Use edit_prompt_template() or construct a new template.", call. = FALSE)
  }
  invisible(checked)
}

#' Edit a copy of a custom prompt template
#'
#' @param template A [prompt_template()] object.
#' @param edit An optional function that receives the source string. Return
#'   the revised string or `NULL` to cancel. When omitted, open a temporary
#'   text file with R's configured editor in an interactive session.
#' @return The edited draft with a recomputed source commitment. Canceling
#'   returns the original draft.
#' @details Use an editor that waits until its file is closed. Save the
#'   temporary file to accept the edit. Registry changes and writes require
#'   separate calls. The draft retains its kind and mode.
#' @export
edit_prompt_template <- function(template, edit = NULL) {
  template <- validate_prompt_template(template)
  revised <- if (is.function(edit)) {
    edit(template$source)
  } else {
    if (!is.null(edit)) stop("`edit` must be a function or NULL.", call. = FALSE)
    if (!rubric_interactive()) {
      stop("Opening a template editor requires an interactive R session. Supply an `edit` function or edit an exported file.", call. = FALSE)
    }
    directory <- prompt_temp_directory(tempdir())
    on.exit(unlink(directory, recursive = TRUE))
    path <- file.path(directory, "prompt.txt")
    write_prompt_template(template, path)
    result <- utils::file.edit(path)
    if (!identical(result, FALSE) && file.exists(path)) prompt_read_source(path)
  }
  if (is.null(revised)) return(template)
  new_prompt_template(revised, template$kind, template$mode)
}
