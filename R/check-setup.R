#' Check your local JudgmentLLM setup
#'
#' Find the selected console and check its version and installed build identity
#' offline. Use a trusted installation. Discovery follows [rubricllm_backend()]
#' and prefers a compatible managed installation when available.
#' The check reports problems with an explicitly selected console.
#' An installed JudgmentLLM 0.1.0a3 can still be selected for an earlier run.
#'
#' @param provider Optional exact lowercase JudgmentLLM provider ID for a
#'   local API-key presence check (see [check_llm_api_keys()]). The check uses
#'   only the named variables for that provider. For Vertex this covers the
#'   API-key variable alone. For Ollama there is no API-key variable.
#' @param executable Optional path to the JudgmentLLM console, as in
#'   [rubricllm_backend()].
#' @param quiet Suppress messages. Defaults to `TRUE` in noninteractive R.
#' @param details Include the resolved executable path, reported package
#'   payload fingerprint and matching compatibility record names when available.
#' @return Invisibly, a list of diagnostics. Each has a `status`
#'   and a human-readable `message` (or `NULL` for a skipped check).
#'   \describe{
#'     \item{`backend`}{`available`, `missing`, `unusable` or `incompatible`.
#'     Includes the `version` when available and safe to report.}
#'     \item{`build`}{`verified` if the installed identity matches a reviewed
#'     package payload, `unrecognized` if a reported payload has no match,
#'     `unavailable` if the console could not supply compatible identity,
#'     or `not_checked` if the version check did not pass.}
#'     \item{`credentials`}{`present`, `missing`, `not_applicable` or
#'     `not_checked`. Includes the `provider` and named logical `presence`
#'     flags for its API-key variables. `authentication` and `route_access`
#'     are both `"unknown"`, including when no provider is selected.}
#'   }
#' @details When a console is available, `backend$kit` identifies the launcher.
#'   `current` means the verified installation matches this platform's release.
#'   Other values are `superseded`, `historical`, `external` and `unverified`.
#'   Build verification compares reported package metadata with
#'   the compatibility records. Wheel integrity and workflow-specific
#'   compatibility require their own checks.
#'   A credential presence result says only whether a variable is nonblank.
#'   The check leaves configuration alone and runs without credential handoff,
#'   provider requests or network access.
#' @examples
#' \dontrun{
#' check_setup()
#' report <- check_setup(provider = "openai", quiet = TRUE)
#' report$backend$status
#' report$build$status
#' report$credentials$status
#' }
#' @export
check_setup <- function(provider = NULL, executable = NULL,
                        quiet = !interactive(), details = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (!is.null(provider) && !credential_choice(provider, names(backend_key_variables))) {
    stop("Select one exact JudgmentLLM provider ID.", call. = FALSE)
  }
  if (!identical(quiet, TRUE) && !identical(quiet, FALSE)) {
    stop("`quiet` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!identical(details, TRUE) && !identical(details, FALSE)) {
    stop("`details` must be TRUE or FALSE.", call. = FALSE)
  }

  backend <- tryCatch(
    ordinary_scoring_backend(executable),
    rubricllm_backend_not_found = function(e) e,
    rubricllm_backend_process_error = function(e) e,
    rubricllm_backend_version_failed = function(e) e,
    rubricllm_invalid_backend_version = function(e) e,
    rubricllm_unsupported_backend_version = function(e) e
  )
  platform <- judgment_platform()
  report <- list(
    package = list(status = "available", version = as.character(utils::packageVersion("rubricLLM")),
                   message = paste("rubricLLM", utils::packageVersion("rubricLLM"))),
    platform = list(status = if (!platform$recognized) "unsupported" else if (platform$asset_available) "supported" else "asset_unavailable",
                    target = platform$target, r_architecture = platform$r,
                    native_architecture = platform$native, asset_available = platform$asset_available,
                    message = if (!platform$recognized) "Use a supported native R installation."
                      else if (!platform$asset_available) "This R build has no pinned backend asset for your platform."),
    backend = setup_backend_status(backend),
    build = list(status = "not_checked", message = NULL),
    credentials = setup_credential_status(provider)
  )
  if (report$backend$status == "missing" && dir.exists(judgment_install_root()) &&
      length(list.dirs(judgment_install_root(), recursive = FALSE))) {
    report$backend$status <- "unusable"
    report$backend$message <- paste("The per-user JudgmentLLM installation is incomplete or unusable.",
                                    "Run rubricLLM::install_backend() to repair it.")
  }
  if (report$backend$status == "available") {
    report$backend$kit <- judgment_selected_kit(backend$executable)
    if (identical(report$backend$kit, "superseded")) {
      report$backend$message <- judgment_launcher_update()
    }
    report$build <- setup_build_status(backend, details)
    if (details) report$backend$executable <- backend$executable
  }
  if (!quiet) {
    for (diagnostic in report[c("backend", "build", "credentials", "package", "platform")]) {
      if (!is.null(diagnostic$message)) message(diagnostic$message)
    }
  }
  invisible(report)
}

setup_backend_status <- function(backend) {
  if (inherits(backend, "rubricllm_backend_not_found")) {
    if (isTRUE(backend$installation)) {
      return(list(status = "unusable", message = conditionMessage(backend), version = NULL))
    }
    missing <- identical(backend$source, "`PATH`")
    description <- if (missing) {
      "No JudgmentLLM installation was found."
    } else {
      paste("The JudgmentLLM selection from", backend$source, "is not usable.")
    }
    return(list(
      status = if (missing) "missing" else "unusable",
      message = paste(description,
        "Run rubricLLM::install_backend() once, then check_setup() again. See Backend Setup for offline installation."),
      version = NULL
    ))
  }
  if (inherits(backend, "error")) {
    incompatible <- inherits(backend, "rubricllm_unsupported_backend_version")
    return(list(
      status = if (incompatible) "incompatible" else "unusable",
      message = conditionMessage(backend),
      version = backend$version
    ))
  }
  list(status = "available", message = paste("Found JudgmentLLM", backend$version),
       version = backend$version)
}

setup_build_status <- function(backend, details) {
  identity <- tryCatch(installed_backend_identity(backend),
                       rubricllm_backend_process_error = function(e) NULL)
  if (is.null(identity)) {
    return(list(
      status = "unavailable",
      message = paste("This console could not supply a usable installed build identity.",
                      "See the Backend Setup guide for reviewed builds.")
    ))
  }
  pins <- read_backend_compatibility()
  pins <- Filter(function(pin) is.list(pin) && identical(pin$name, "judgmentllm"), pins)
  roles <- names(pins)[vapply(pins, function(pin) backend_identity_matches(identity, pin),
                              logical(1))]
  result <- if (length(roles)) {
    list(status = "verified",
         message = paste("The installed package fingerprint matches a reviewed JudgmentLLM build.",
                         "See your workflow guide for supported actions."))
  } else {
    list(status = "unrecognized",
         message = paste("The installed package fingerprint matches no reviewed JudgmentLLM build.",
                         "See the Backend Setup guide for reviewed builds."))
  }
  if (any(managed_study_backend_roles %in% roles)) {
    managed <- tryCatch(verify_managed_backend(backend),
                        rubricllm_managed_backend_unavailable = function(e) NULL,
                        rubricllm_backend_process_error = function(e) NULL)
    if (is.null(managed)) {
      result$status <- "unavailable"
      result$message <- "The managed JudgmentLLM runtime could not be verified."
    }
    if (details) result$managed <- managed
  }
  if (details) {
    result$package_payload_sha256 <- identity$package_payload_sha256
    result$roles <- roles
  }
  result
}

setup_credential_status <- function(provider) {
  result <- list(status = "not_checked", message = NULL, provider = provider,
                 presence = stats::setNames(logical(), character()),
                 authentication = "unknown", route_access = "unknown")
  if (is.null(provider)) return(result)
  unknown <- "Provider authentication and route access are unknown."
  if (identical(provider, "ollama")) {
    result$status <- "not_applicable"
    result$message <- paste("Ollama has no API-key variable.", unknown)
    return(result)
  }
  variables <- backend_key_variables[[provider]]
  result$presence <- stats::setNames(backend_key_presence(variables), variables)
  result$status <- if (any(result$presence)) "present" else "missing"
  flags <- paste(variables, ifelse(result$presence, "is nonblank", "is unset or blank"))
  result$message <- paste0(paste(flags, collapse = ", "), ". ", unknown)
  result
}
