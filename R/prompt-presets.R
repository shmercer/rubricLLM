#' Inspect presets from the installed JudgmentLLM
#'
#' @param backend `NULL` for normal [rubricllm_backend()] discovery, an
#'   executable path, or a descriptor returned by [rubricllm_backend()].
#' @param preset An exact preset name from the backend listing.
#' @return `list_prompt_presets()` returns the console listing as one string.
#'   `get_prompt_preset()` returns an editable [prompt_template()] draft
#'   containing the preset's source.
#' @details The reviewed console supplies both the catalog and the preset
#'   source. The listing includes the backend's comparative-judgment entry,
#'   which is inapplicable to rubric scoring. Use `cat()` to display the listing.
#'   JudgmentLLM copies a preset to a private temporary file, and R reads it
#'   before removing the temporary file. Edit, register or export the
#'   returned draft to keep a custom version. These operations leave installed
#'   presets untouched and run offline with a credential-free child environment.
#' @export
list_prompt_presets <- function(backend = NULL) {
  result <- run_prompt_presets("list", backend)
  result$stdout
}

#' @rdname list_prompt_presets
#' @export
get_prompt_preset <- function(preset, backend = NULL) {
  preset <- assessment_text(preset, "preset", 1L, "id")
  directory <- prompt_temp_directory(tempdir())
  on.exit(unlink(directory, recursive = TRUE))
  path <- file.path(directory, "prompt.txt")
  run_prompt_presets("init", backend, c(paste0("--preset=", preset), "--output", path))
  read_prompt_template(path)
}

run_prompt_presets <- function(action, backend, args = character()) {
  if (is.list(backend) && result_string(backend[["executable"]])) {
    backend <- backend[["executable"]]
  }
  backend <- rubricllm_backend(backend)
  process <- run_backend_process(
    backend$executable, c("templates", action, args),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  )
  if (!isTRUE(process$status == 0L)) {
    diagnostic <- if (action == "init") " Check the name in list_prompt_presets()." else ""
    stop(errorCondition(
      paste0("JudgmentLLM templates ", action, " failed.", diagnostic),
      class = "rubricllm_backend_command_error", command = paste("templates", action),
      exit_status = process$status
    ))
  }
  if (action == "list" && !nzchar(trimws(process$stdout))) {
    stop(errorCondition(
      "JudgmentLLM returned an empty preset listing. Check the reviewed backend installation.",
      class = "rubricllm_backend_protocol_error", command = "templates list", exit_status = process$status
    ))
  }
  process
}
