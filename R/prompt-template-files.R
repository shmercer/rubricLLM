#' Import or export prompt source as UTF-8 text
#'
#' @param path A local file path. The parent directory must exist on write.
#' @param kind,mode Template kind and mode for [prompt_template()].
#' @param template A [prompt_template()] object.
#' @param overwrite Whether to replace an existing file. The default preserves
#'   existing files.
#' @return `read_prompt_template()` returns a validated custom draft.
#'   `write_prompt_template()` invisibly returns the path.
#' @details Text files contain only template source. Import with the original
#'   kind and mode, or use [save_prompt_templates()] to store both metadata and
#'   source commitments. Source files preserve the exact UTF-8 bytes, including
#'   line endings and any byte order mark. Writes stage a file beside the
#'   destination. Publication requires both the write and close to finish
#'   without warnings or errors. Explicit overwrites use an atomic rename to
#'   the requested path, refuse directory destinations, and preserve the
#'   previous file if publication fails. A non-overwriting write uses a hard
#'   link to publish it exclusively and requires a filesystem that supports
#'   hard links.
#' @export
read_prompt_template <- function(path, kind = c("generative", "decisions"),
                                 mode = c("simple", "advanced")) {
  prompt_template(prompt_read_source(path), match.arg(kind), match.arg(mode))
}

#' @rdname read_prompt_template
#' @export
write_prompt_template <- function(template, path, overwrite = FALSE) {
  template <- validate_prompt_template(template)
  prompt_write_source(template$source, path, overwrite)
}

prompt_read_source <- function(path) {
  path <- unname(assessment_text(path, "path", 1L, "id"))
  if (!isTRUE(fs::file_info(path, fail = FALSE, follow = TRUE)$type == "file")) {
    stop("Prompt path must refer to an existing local file.", call. = FALSE)
  }
  rubric_read_text(path, subject = "Prompt", strip_bom = FALSE)
}

prompt_temp_directory <- function(parent) {
  directory <- tempfile(".rubricllm-prompt-", tmpdir = parent)
  if (!dir.create(directory, mode = "0700", showWarnings = FALSE)) {
    stop("Could not create a temporary prompt directory.", call. = FALSE)
  }
  directory
}

prompt_overwrite <- function(overwrite) {
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }
}

prompt_write_source <- function(source, path, overwrite) {
  path <- unname(assessment_text(path, "path", 1L, "id"))
  prompt_overwrite(overwrite)
  destination <- as.character(fs::path_expand(path))
  type <- fs::file_info(destination, fail = FALSE, follow = FALSE)$type
  if (!is.na(type) && !(overwrite && type == "file")) {
    stop("Prompt output path already exists. Use a new path or explicitly replace a regular file.", call. = FALSE)
  }
  parent <- fs::path_dir(destination)
  if (.Platform$OS.type == "windows" && grepl("^[A-Za-z]:[^/]+$", destination)) {
    # A drive-relative filename uses that drive's current directory.
    parent <- paste0(substr(destination, 1L, 2L), ".")
  }
  directory <- prompt_temp_directory(parent)
  on.exit(unlink(directory, recursive = TRUE))
  staged <- file.path(directory, "source")
  staged_ok <- tryCatch({
    writeBin(charToRaw(source), staged)
    TRUE
  }, warning = function(w) FALSE, error = function(e) FALSE)
  if (!staged_ok) {
    stop("Could not write the staged prompt file. Check available disk space and write permissions.",
         call. = FALSE)
  }
  published <- tryCatch({
    if (overwrite) {
      suppressWarnings(file.rename(staged, destination))
    } else {
      fs::link_create(staged, destination, symbolic = FALSE)
      TRUE
    }
  }, error = function(e) FALSE)
  if (!published) {
    stop("Could not publish the prompt file. Check the destination and filesystem hard-link support for non-overwriting writes.",
         call. = FALSE)
  }
  invisible(path)
}
