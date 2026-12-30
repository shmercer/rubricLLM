batch_retry_file_role <- "batch_retry_uid_file_backend"

read_backend_pin <- function(role = "backend") {
  read_backend_compatibility()[[role]]
}

read_backend_compatibility <- function() {
  pin_file <- system.file("compatibility.json", package = "rubricLLM",
                          mustWork = TRUE)
  jsonlite::read_json(pin_file)
}

probe_backend_identity <- function(backend, deadline = NULL) {
  run_backend_information(
    backend$executable, c("installed-identity", "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 5, max_output_bytes = 4096L, deadline = deadline
  )
}

installed_backend_identity <- function(backend, deadline = NULL) {
  reply <- if (is.null(deadline)) probe_backend_identity(backend) else probe_backend_identity(backend, deadline)
  parse_backend_identity(backend, reply)
}

parse_backend_identity <- function(backend, reply) {
  if (!identical(reply$status, 0L)) return(NULL)
  response <- tryCatch(jsonlite::parse_json(reply$stdout),
                       error = function(e) NULL, warning = function(w) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status",
              "artifacts", "data", "error")
  if (!result_has_fields(response, fields) ||
      !identical(response$schema_version, 1L) ||
      !identical(response$command, "installed-identity") ||
      !identical(response$status, "ok") || !is.null(response$run_id) ||
      !is.null(response$run_status) || !is.null(response$error) ||
      !live_object(response$artifacts) || length(response$artifacts) ||
      !live_object(response$data) ||
      !identical(response$data$installed_identity_version, 1L) ||
      !identical(response$data$package_version, backend$version) ||
      !result_sha256(response$data$package_payload_sha256)) return(NULL)

  response$data
}

backend_identity_matches <- function(identity, pin) {
  is.list(identity) && is.list(pin) &&
    identical(identity$package_version, pin$version) &&
    identical(identity$package_payload_sha256, pin$package_payload_sha256)
}

# An old producer reports no ordinary capability contract. Accept feature
# names only in the versioned, credential-free command envelope.
backend_ordinary_capabilities <- function(backend, deadline = NULL) {
  report <- tryCatch({
    reply <- run_backend_information(backend$executable, c("capabilities", "--json"),
                                 env = backend_process_env(), timeout = 5,
                                 max_output_bytes = 4096L, deadline = deadline)
    if (identical(reply$status, 0L)) jsonlite::parse_json(reply$stdout)
  }, error = function(e) NULL, warning = function(w) NULL)
  scoring_remaining_time(deadline)
  if (!identical(report$schema_version, 1L) || !identical(report$status, "ok") ||
      !identical(report$command, "capabilities") ||
      !is.null(report$run_status) || !is.null(report$run_id) || !is.null(report$error) ||
      !live_object(report$artifacts) || length(report$artifacts) ||
      !identical(report$data$capability_contract_version, 1L)) return(character())
  features <- report$data$features
  if (!is.list(features) || !is.null(names(features)) ||
      !all(vapply(features, result_string, logical(1))) ||
      anyDuplicated(unlist(features, use.names = FALSE))) return(character())
  as.character(unlist(features, use.names = FALSE))
}

backend_ordinary_cache_feature <- function(provider, mode) {
  paste(provider, "explicit", "cache", mode, sep = "-")
}

# The caller checks the process exit status before passing stdout here.
# A matching version is only a format/compatibility check. Installation
# provenance must establish that the executable came from the reviewed wheel.
check_backend_version <- function(stdout, expected = supported_backend_versions()) {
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
  if (!version %in% expected) {
    # Report ordinary release numbers, never arbitrary text or local build IDs.
    public_version <- grepl(
      "\\A[0-9]{1,3}(?:\\.[0-9]{1,3}){1,3}(?:(?:a|b|rc)[0-9]{1,3})?\\z",
      version, perl = TRUE, useBytes = TRUE
    )
    stop(errorCondition(
      sprintf(
        paste0("Unsupported JudgmentLLM version %s. ",
               "Use a reviewed JudgmentLLM wheel for %s."),
        if (public_version) version else "[redacted]", paste(expected, collapse = " or ")
      ),
      class = "rubricllm_unsupported_backend_version",
      version = if (public_version) version,
      expected_version = expected
    ))
  }

  invisible(version)
}

supported_backend_versions <- function(pin = read_backend_compatibility()) {
  unique(c(pin[[current_managed_backend_role]]$version, pin$backend$version))
}
