#' Check which LLM API key variables are set
#'
#' Reports nonblank environment variables in the current R session. Works
#' without JudgmentLLM or Python and makes no network requests. A present
#' value can still be malformed or lack permission. Use
#' [rubricllm_auth_status()] for JudgmentLLM's offline source and status.
#'
#' @param verbose Print a short explanation of the presence check.
#' @return A tibble with character columns `backend` (provider ID),
#'   `service` and `env_var`, and logical column `has_key`. Gemini aliases
#'   appear on separate rows. Vertex's key row checks the variable alone.
#' @examples
#' check_llm_api_keys(verbose = FALSE)
#' @export
check_llm_api_keys <- function(verbose = TRUE) {
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    stop("`verbose` must be TRUE or FALSE.", call. = FALSE)
  }
  services <- c("OpenAI", "Anthropic", "Gemini Developer", "Vertex AI (API key)",
                "Together AI", "Ollama", "TypeSafe Jev")
  vars <- unlist(backend_key_variables, use.names = FALSE)
  keys <- tibble::tibble(
    backend = rep(names(backend_key_variables), lengths(backend_key_variables)),
    service = rep(services, lengths(backend_key_variables)),
    env_var = vars,
    has_key = backend_key_presence(vars)
  )
  if (verbose) {
    message(sum(keys$has_key), " of ", nrow(keys), " API key variables are nonblank. ",
            "This checks presence only. For backend status, use rubricllm_auth_status().")
  }
  keys
}

# Report presence only. Keep values inside this local check.
backend_key_presence <- function(variables) {
  nzchar(suppressWarnings(trimws(Sys.getenv(variables), whitespace = "[\\h\\v]")))
}

#' Inspect or explicitly verify JudgmentLLM authentication
#'
#' `rubricllm_auth_status()` runs `judgmentllm auth status --json` offline.
#' It reports the backend's credential sources and requirements without
#' contacting providers, checking permissions, discovering ADC or opening
#' credential files. An ADC status of `unknown` is expected in offline mode.
#'
#' `rubricllm_auth_verify()` asks the backend to make one authenticated,
#' non-generative read for OpenAI, Anthropic or Gemini Developer. It requires
#' `allow_network = TRUE` for each call and the appropriate backend SDK.
#' Verification does not establish model, scoring endpoint or Batch access.
#'
#' @param require Character vector of exact lowercase provider IDs required for
#'   offline status. `NULL` requires none. See the returned
#'   `data$required_providers` for the backend's deduplicated selection.
#' @param executable Path to the reviewed JudgmentLLM console or `NULL` for
#'   normal [rubricllm_backend()] discovery.
#' @param provider Exact lowercase provider ID. For status, supply this only
#'   with `api_key` to identify the override. For verification it is required.
#' @param api_key Optional ephemeral key for the selected provider. It is
#'   passed only in the child process's environment. Avoid entering actual
#'   keys as literals in R scripts or console history.
#' @param allow_network Set to `TRUE` only when authorizing the verification
#'   request to the selected provider. Defaults to `FALSE`.
#' @return The version-1 JudgmentLLM control envelope as a list, with
#'   `backend_version` and `exit_status` attributes. Status returns
#'   `data$providers`, `data$required_providers` and `data$requirements_met`.
#'   An unmet requirement retains the full report and exit status 2.
#'   Verification returns the backend's source, operation, check time,
#'   verification status and diagnostic code with its exit status.
#'   Diagnostics without a compatible report raise a package error.
#' @details Configure keys in your R environment, for example through a private
#'   user `.Renviron` file or `Sys.setenv()` in your session or `.Rprofile`.
#'   Edit `.Renviron` yourself and restart R to load it. The file is plaintext.
#'   Keep it private and outside repositories and shared or synchronized
#'   directories. Use the environment for session setup and `api_key` for a
#'   single supported call.
#'
#'   Inherited keys retain JudgmentLLM's precedence. An explicit Gemini
#'   Developer key uses `GOOGLE_API_KEY` in the child. Vertex key mode requires
#'   `JUDGMENTLLM_VERTEX_AUTH_MODE=api_key` and uses a separate source.
#'   Environment variables may be inspectable by other same-user processes.
#' @seealso [check_llm_api_keys()], [rubricllm_backend()]
#' @export
rubricllm_auth_status <- function(require = NULL, executable = NULL,
                                  provider = NULL, api_key = NULL) {
  if (!is.null(require) &&
      (!is.character(require) || anyNA(require) ||
       !all(require %in% names(backend_key_variables)))) {
    stop("`require` must contain exact JudgmentLLM provider IDs.", call. = FALSE)
  }
  if (xor(is.null(provider), is.null(api_key))) {
    stop("Supply `provider` and `api_key` together for an offline override.", call. = FALSE)
  }
  args <- c("auth", "status", as.vector(rbind(rep("--require", length(require)), require)), "--json")
  run_auth_command(args, executable, provider, api_key, offline_status = TRUE)
}

#' @rdname rubricllm_auth_status
#' @export
rubricllm_auth_verify <- function(provider, executable = NULL, api_key = NULL,
                                  allow_network = FALSE) {
  if (!identical(allow_network, TRUE)) {
    stop("Authentication verification requires explicit `allow_network = TRUE`.",
         call. = FALSE)
  }
  if (missing(provider) || !credential_choice(provider, c("openai", "anthropic", "gemini"))) {
    stop("The reviewed JudgmentLLM can verify OpenAI, Anthropic or Gemini Developer only.",
         call. = FALSE)
  }
  args <- c("auth", "verify", "--provider", provider, "--json")
  run_auth_command(args, executable, provider, api_key, offline_status = FALSE)
}

run_auth_command <- function(args, executable, provider, api_key, offline_status) {
  env <- backend_credential_env(provider, api_key, offline_status)
  backend <- rubricllm_backend(executable)
  process <- run_backend_credential_process(
    backend$executable, args, provider, api_key, offline_status, env = env
  )
  # Validate every status field before returning it. Safe labels can coincide
  # with a supplied key, and free-form diagnostics are discarded below.
  parse_auth_response(process, args[[2L]], backend$version, provider)
}

parse_auth_response <- function(process, action, backend_version, provider = NULL) {
  command <- paste("auth", action)
  fail <- function() {
    stop(errorCondition(
      sprintf("JudgmentLLM %s returned no compatible authentication report.", command),
      class = "rubricllm_backend_protocol_error", command = command, exit_status = process$status
    ))
  }
  envelope <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status",
              "artifacts", "data", "error")
  if (!result_has_fields(envelope, fields) || !identical(envelope$schema_version, 1L) ||
      !identical(envelope$command, command) || !is.null(envelope$run_id) ||
      !is.null(envelope$run_status) || !result_has_fields(envelope$artifacts, character())) {
    fail()
  }

  exit <- process$status
  if (!is.integer(exit) || length(exit) != 1L || is.na(exit)) fail()
  expected <- switch(as.character(exit), `0` = "ok", `1` = "error", `2` = "error",
                     `3` = "partial")
  if (is.null(expected) || !identical(envelope$status, expected)) fail()
  if (exit == 0L) {
    if (!is.null(envelope$error)) fail()
  } else {
    error <- envelope$error
    categories <- c("validation", "usage", "execution", "unsupported_capability",
                    "partial_completion")
    if (!result_has_fields(error, c("category", "message", "retryable")) ||
        !credential_choice(error$category, categories) || !result_string(error$message) ||
        !is.logical(error$retryable) || length(error$retryable) != 1L ||
        is.na(error$retryable)) fail()
    # Free-form backend messages and stderr are never returned for auth.
    envelope$error$message <- if (action == "status" && exit == 2L) {
      "One or more required providers lack an offline credential configuration."
    } else {
      "JudgmentLLM did not confirm authentication. Inspect the diagnostic code."
    }
  }

  data <- envelope$data
  if (action == "status") {
    if (!exit %in% c(0L, 2L) || !valid_auth_status(data, exit == 0L) ||
        (exit == 2L && !identical(envelope$error$category, "validation"))) fail()
  } else if (!valid_auth_verify(data, provider, exit)) {
    fail()
  }
  attr(envelope, "backend_version") <- backend_version
  attr(envelope, "exit_status") <- exit
  envelope
}

valid_auth_status <- function(data, success) {
  providers <- names(backend_key_variables)
  if (!result_has_fields(data, c("providers", "required_providers", "requirements_met")) ||
      !identical(data$requirements_met, success) ||
      !is.list(data$providers) || !is.null(names(data$providers)) ||
      length(data$providers) != length(providers) ||
      !is.list(data$required_providers) || !is.null(names(data$required_providers))) {
    return(FALSE)
  }
  required <- data$required_providers
  if (!all(vapply(required, credential_choice, logical(1), choices = providers)) ||
      !identical(required, as.list(providers[providers %in% unlist(required)]))) return(FALSE)

  for (i in seq_along(providers)) {
    if (!valid_auth_status_row(data$providers[[i]], providers[[i]])) return(FALSE)
  }
  TRUE
}

valid_auth_status_row <- function(row, provider) {
  if (!is.list(row)) return(FALSE)
  fields <- c("provider", "auth_type", "source", "status", "diagnostic_code")
  v2 <- !is.null(row[["status_version"]])
  if (!result_has_fields(row, c(fields, if (v2) "status_version")) ||
      !identical(row$provider, provider) ||
      (v2 && !(provider == "vertex" && identical(row$status_version, 2L)))) return(FALSE)
  if (provider == "ollama") {
    return(identical(row$auth_type, "none") && identical(row$source, "local_service") &&
             identical(row$status, "not_required") && is.null(row$diagnostic_code))
  }
  if (provider == "vertex" && !v2) {
    return(identical(row$auth_type, "application_default_credentials") &&
             identical(row$source, "google_adc") && identical(row$status, "unknown") &&
             identical(row$diagnostic_code, "offline_identity_unknown"))
  }
  if (!credential_choice(row$auth_type, c("api_key", if (v2) "application_default_credentials")) ||
      !credential_choice(row$status, c("configured", "missing", "unsupported"))) return(FALSE)
  switch(row$status,
    configured = identical(row$auth_type, "api_key") &&
      credential_choice(row$source, backend_key_variables[[provider]]) && is.null(row$diagnostic_code),
    missing = identical(row$auth_type, "api_key") && is.null(row$source) &&
      credential_choice(row$diagnostic_code, c("missing_api_key", "malformed_api_key",
                                               "credential_source_unavailable")),
    unsupported = is.null(row$source) &&
      identical(row$diagnostic_code, "unsupported_authentication_context")
  )
}

valid_auth_verify <- function(data, provider, exit) {
  fields <- c("schema_version", "provider", "source", "operation", "checked_at",
              "verification_status", "diagnostic_code")
  statuses <- switch(as.character(exit),
    `0` = c("authentication_accepted", "not_required"),
    `1` = c("credentials_rejected", "permission_denied", "network_unavailable", "rate_limited"),
    `2` = "unsupported",
    `3` = "inconclusive"
  )
  diagnostics <- c("missing_api_key", "credentials_rejected", "permission_denied", "network_unavailable",
                   "rate_limited", "inconclusive_response", "sdk_scope_mismatch",
                   paste0("missing_", provider, "_extra"))
  result_has_fields(data, fields) && identical(data$schema_version, 1L) &&
    identical(data$provider, provider) &&
    (is.null(data$source) || credential_choice(data$source, backend_key_variables[[provider]])) &&
    identical(data$operation, paste0(provider, ".models.list")) &&
    result_string(data$checked_at) &&
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]{1,6})?(Z|\\+00:00)$",
          data$checked_at) &&
    credential_choice(data$verification_status, statuses) &&
    (is.null(data$diagnostic_code) || credential_choice(data$diagnostic_code, diagnostics))
}
