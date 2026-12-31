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
#' @param managed Verify the reviewed managed backend and compatible native runtime.
#'   When discovery uses only `PATH`, prefer the current reviewed managed build.
#'   Use a compatible supported fallback when the current build is unavailable.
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
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  discover_scoring_backend(executable, managed)
}

discover_scoring_backend <- function(executable, managed = FALSE, deadline = NULL) {
  if (!live_flag(managed)) stop("Supply TRUE or FALSE for managed.", call. = FALSE)
  if (managed && implicit_backend_selection(executable)) {
    backend <- find_compatible_backend(function(path) verified_backend_console(path, TRUE, deadline),
      prefer = reviewed_ordinary_backend(read_backend_pin(current_managed_backend_role)), deadline = deadline)
    if (!is.null(backend)) return(backend)
  }
  resolved <- find_backend_executable(executable)
  verified_backend_console(resolved, managed, deadline)
}

ordinary_scoring_backend <- function(executable, deadline = NULL) {
  pin <- if (implicit_backend_selection(executable)) read_backend_pin(current_managed_backend_role)
  if (identical(pin$ordinary_capability_contract_version, 1L)) {
    backend <- tryCatch(find_compatible_backend(function(path) {
      candidate <- verified_backend_console(path, FALSE, deadline)
      candidate$managed <- verify_managed_backend(candidate, pin, deadline)
      candidate
    }, deadline = deadline), error = function(e) NULL)
    scoring_remaining_time(deadline)
    if (!is.null(backend)) return(backend)
  }
  if (is.null(deadline)) rubricllm_backend(executable) else discover_scoring_backend(executable, deadline = deadline)
}

reviewed_ordinary_backend <- function(pin) {
  if (identical(pin$ordinary_capability_contract_version, 1L)) {
    function(backend) backend_identity_matches(backend$managed, pin)
  }
}

implicit_backend_selection <- function(executable) {
  is.null(executable) && is.null(getOption("rubricllm.backend")) && !nzchar(Sys.getenv("RUBRICLLM_BACKEND"))
}

find_compatible_backend <- function(check, prefer = NULL, deadline = NULL) {
  first_issue <- NULL
  fallback <- NULL
  candidates <- backend_path_locations()
  for (candidate in candidates) {
    scoring_remaining_time(deadline)
    resolved <- judgment_automatic_console(candidate, candidates)
    if (is.null(resolved)) next
    result <- tryCatch(check(resolved), error = identity)
    scoring_remaining_time(deadline)
    if (inherits(result, "error")) {
      first_issue <- first_issue %||% result
    } else {
      if (is.null(prefer) || prefer(result)) return(result)
      fallback <- fallback %||% result
    }
  }
  if (!is.null(fallback)) return(fallback)
  if (!is.null(first_issue)) stop(first_issue)
  NULL
}

verified_backend_console <- function(executable, managed, deadline = NULL) {
  pin <- read_backend_pin()
  result <- run_backend_information(
    executable, unlist(pin$version_args, use.names = FALSE),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 5, max_output_bytes = 4096L, deadline = deadline
  )
  if (!isTRUE(result$status == 0L)) {
    stop(errorCondition(
      paste0("`judgmentllm --version` failed. Check that the selected path ",
             "points to the console from the reviewed JudgmentLLM wheel."),
      class = "rubricllm_backend_version_failed", status = result$status
    ))
  }
  version <- check_backend_version(result$stdout)
  backend <- list(executable = executable, version = version)
  if (managed) backend$managed <- verify_managed_backend(backend, deadline = deadline)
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
    candidates <- backend_path_locations()
    for (candidate in candidates) {
      resolved <- judgment_automatic_console(candidate, candidates)
      if (!is.null(resolved)) return(resolved)
    }
  } else {
    resolved <- resolve_backend_file(executable)
    if (!is.null(resolved)) {
      return(tryCatch(
        judgment_check_selected(executable, resolved),
        error = function(e) stop(errorCondition(
          "The selected JudgmentLLM installation failed verification. Run install_backend() and clear the old selection. Keep your saved runs.",
          source = source, installation = TRUE, class = "rubricllm_backend_not_found"
        ))
      ))
    }
  }

  issue <- if (identical(source, "`PATH`")) judgment_install_problem()
  if (!is.null(issue)) stop(errorCondition(issue, source = source, installation = TRUE,
    class = "rubricllm_backend_not_found"))
  stop(errorCondition(
    sprintf(paste0("No usable JudgmentLLM executable found via %s. ",
                   "Point `rubricllm_backend(executable = ...)` at the console ",
                   "from the reviewed JudgmentLLM wheel."), source),
    class = "rubricllm_backend_not_found", source = source
  ))
}

backend_path_locations <- function() {
  directories <- strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1L]]
  windows <- .Platform$OS.type == "windows"
  command <- if (windows) "judgmentllm.exe" else "judgmentllm"
  user_install <- file.path(tools::R_user_dir("judgmentllm", "data"), "local-backend",
                            if (windows) "Scripts" else "bin")
  judgment_backend_candidates(file.path(c(user_install, directories[nzchar(directories)]), command))
}

resolve_backend_file <- function(path) {
  windows <- .Platform$OS.type == "windows"
  separator <- if (windows) "[/\\\\]" else "/"
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !grepl(separator, path, useBytes = TRUE)) return(NULL)

  # Base path expansion can include the original value in a warning.
  tryCatch({
    if (!windows) path <- judgment_posix_path(path)
    path <- path.expand(path)
    if (windows && !grepl("\\.exe$", path, ignore.case = TRUE, useBytes = TRUE)) return(NULL)
    if (!judgment_path_info(path)$type %in% c("file", "symlink")) return(NULL)
    resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (backend_file_is_executable(resolved)) resolved
  }, warning = function(w) NULL, error = function(e) NULL)
}

backend_file_is_executable <- function(path) {
  isTRUE(judgment_path_info(path)$type == "file") &&
    file.access(path, mode = 1L) == 0L
}
