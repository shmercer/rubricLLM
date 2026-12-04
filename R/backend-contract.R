# The caller checks the process exit status before passing stdout here.
# A matching version is only a format/compatibility check. Installation
# provenance must establish that the executable came from the reviewed wheel.
check_backend_version <- function(stdout) {
  pattern <- "\\Ajudgmentllm ([0-9][0-9A-Za-z.+!-]*)(?:\\r?\\n)?\\z"
  if (!is.character(stdout) || length(stdout) != 1L || is.na(stdout) ||
      !grepl(pattern, stdout, perl = TRUE, useBytes = TRUE)) {
    stop(errorCondition(
      "Expected one JudgmentLLM version line from `judgmentllm --version`.",
      class = "rubricllm_invalid_backend_version"
    ))
  }

  version <- sub(pattern, "\\1", stdout, perl = TRUE, useBytes = TRUE)
  pin_file <- system.file("compatibility.json", package = "rubricLLM",
                          mustWork = TRUE)
  expected <- jsonlite::read_json(pin_file)$backend$version
  if (!identical(version, expected)) {
    stop(errorCondition(
      sprintf(
        paste0("Unsupported JudgmentLLM version %s. ",
               "Use the reviewed JudgmentLLM %s wheel."),
        version, expected
      ),
      class = "rubricllm_unsupported_backend_version",
      version = version,
      expected_version = expected
    ))
  }

  invisible(version)
}
