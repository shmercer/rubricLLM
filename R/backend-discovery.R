#' Find and verify the installed JudgmentLLM backend
#'
#' Checks the version of a locally installed JudgmentLLM console. Uses
#' `executable` first, followed by the R option `rubricllm.backend`, the
#' environment variable `RUBRICLLM_BACKEND`, and the first executable
#' `judgmentllm` on `PATH` (`judgmentllm.exe` on Windows).
#' An unset or empty environment variable is ignored. An invalid selection
#' fails immediately, even if another installation is available.
#'
#' @param executable `NULL` to discover the backend, or a single file path.
#'   Use an absolute path or an explicit relative path such as
#'   `./.venv/bin/judgmentllm`. On Windows select the console `.exe`.
#' @param managed Require the exact shared managed wheel and native runtime.
#' @return A list with `executable` (an absolute path) and `version` (the
#'   checked version string).
#' @details Install the reviewed JudgmentLLM wheel in a separate environment
#'   before calling this function. The bundled `compatibility.json` records the
#'   supported version and exact wheel fingerprint. The version check runs
#'   only `judgmentllm --version`, with a five-second timeout and a 4 KiB limit
#'   per output stream. The check is local and credential-free. Verify the
#'   installation's provenance separately. Discovery and version errors give
#'   setup guidance and omit subprocess output.
#'   Use trusted, stable installations of rubricLLM and JudgmentLLM. On Unix,
#'   rubricLLM's installed launch helper executes the selected path directly.
#'   A missing or incompatible helper requires reinstalling rubricLLM.
#' @export
rubricllm_backend <- function(executable = NULL, managed = FALSE) {
  if (!live_flag(managed)) stop("Supply TRUE or FALSE for managed.", call. = FALSE)
  executable <- find_backend_executable(executable)
  pin <- read_backend_pin()
  result <- run_backend_process(
    executable, unlist(pin$version_args, use.names = FALSE),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 5, max_output_bytes = 4096L
  )
  if (!isTRUE(result$status == 0L)) {
    stop(errorCondition(
      paste0("`judgmentllm --version` failed. Check that the selected path ",
             "points to the console from the reviewed JudgmentLLM wheel."),
      class = "rubricllm_backend_version_failed", status = result$status
    ))
  }
  version <- check_backend_version(result$stdout, pin$version)
  backend <- list(executable = executable, version = version)
  if (managed) backend$managed <- verify_managed_backend(backend)
  backend
}

find_backend_executable <- function(executable) {
  source <- "the `executable` argument"
  if (is.null(executable)) {
    executable <- getOption("rubricllm.backend")
    source <- "the `rubricllm.backend` option"
  }
  if (is.null(executable)) {
    executable <- Sys.getenv("RUBRICLLM_BACKEND")
    source <- "`RUBRICLLM_BACKEND`"
    if (!nzchar(executable)) executable <- NULL
  }

  if (is.null(executable)) {
    source <- "`PATH`"
    directories <- strsplit(Sys.getenv("PATH"), .Platform$path.sep,
                            fixed = TRUE)[[1L]]
    directories <- directories[nzchar(directories)]
    command <- if (.Platform$OS.type == "windows") "judgmentllm.exe" else "judgmentllm"
    for (candidate in file.path(directories, command)) {
      resolved <- resolve_backend_file(candidate)
      if (!is.null(resolved)) return(resolved)
    }
  } else {
    resolved <- resolve_backend_file(executable)
    if (!is.null(resolved)) return(resolved)
  }

  stop(errorCondition(
    sprintf(paste0("No usable JudgmentLLM executable found via %s. ",
                   "Point `rubricllm_backend(executable = ...)` at the console ",
                   "from the reviewed JudgmentLLM wheel."), source),
    class = "rubricllm_backend_not_found", source = source
  ))
}

resolve_backend_file <- function(path) {
  windows <- .Platform$OS.type == "windows"
  separator <- if (windows) "[/\\\\]" else "/"
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !grepl(separator, path, useBytes = TRUE)) return(NULL)

  # Base path expansion can include the original value in a warning.
  tryCatch({
    path <- path.expand(path)
    if (windows && !grepl("\\.exe$", path, ignore.case = TRUE, useBytes = TRUE)) return(NULL)
    if (!fs::file_info(path, fail = FALSE, follow = FALSE)$type %in% c("file", "symlink")) return(NULL)
    resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (backend_file_is_executable(resolved)) resolved
  }, warning = function(w) NULL, error = function(e) NULL)
}

backend_file_is_executable <- function(path) {
  isTRUE(fs::file_info(path, fail = FALSE, follow = FALSE)$type == "file") &&
    file.access(path, mode = 1L) == 0L
}
