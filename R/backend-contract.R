read_backend_pin <- function(role = "backend") {
  pin_file <- system.file("compatibility.json", package = "rubricLLM",
                          mustWork = TRUE)
  jsonlite::read_json(pin_file)[[role]]
}

# The caller checks the process exit status before passing stdout here.
# A matching version is only a format/compatibility check. Installation
# provenance must establish that the executable came from the reviewed wheel.
check_backend_version <- function(stdout, expected = read_backend_pin()$version) {
  pattern <- "\\Ajudgmentllm ([0-9][0-9A-Za-z.+!-]*)(?:\\r?\\n)?\\z"
  if (!is.character(stdout) || length(stdout) != 1L || is.na(stdout) ||
      !grepl(pattern, stdout, perl = TRUE, useBytes = TRUE)) {
    stop(errorCondition(
      paste0("Expected one JudgmentLLM version line from `judgmentllm --version`. ",
             "Check that the executable is from the reviewed JudgmentLLM wheel."),
      class = "rubricllm_invalid_backend_version"
    ))
  }

  version <- sub(pattern, "\\1", stdout, perl = TRUE, useBytes = TRUE)
  if (!identical(version, expected)) {
    # Report ordinary release numbers, never arbitrary text or local build IDs.
    public_version <- grepl(
      "\\A[0-9]{1,3}(?:\\.[0-9]{1,3}){1,3}(?:(?:a|b|rc)[0-9]{1,3})?\\z",
      version, perl = TRUE, useBytes = TRUE
    )
    stop(errorCondition(
      sprintf(
        paste0("Unsupported JudgmentLLM version %s. ",
               "Use the reviewed JudgmentLLM %s wheel."),
        if (public_version) version else "[redacted]", expected
      ),
      class = "rubricllm_unsupported_backend_version",
      version = if (public_version) version,
      expected_version = expected
    ))
  }

  invisible(version)
}
