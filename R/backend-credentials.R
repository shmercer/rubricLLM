# Public credential variable names from the pinned CLI. This table describes
# transport only. The backend decides source precedence and route admission.
backend_key_variables <- list(
  openai = "OPENAI_API_KEY",
  anthropic = "ANTHROPIC_API_KEY",
  gemini = c("GOOGLE_API_KEY", "GEMINI_API_KEY"),
  vertex = "JUDGMENTLLM_VERTEX_API_KEY",
  together = "TOGETHER_API_KEY",
  ollama = character(),
  typesafe = "TYPESAFE_API_KEY"
)

vertex_mode_variable <- "JUDGMENTLLM_VERTEX_AUTH_MODE"

backend_env_values <- function(variables) {
  if (!length(variables)) return(character())
  values <- Sys.getenv(variables, unset = NA_character_, names = TRUE)
  values[!is.na(values)]
}

credential_choice <- function(value, choices) {
  result_string(value) && value %in% choices
}

explicit_backend_key <- function(api_key) {
  fail <- function() {
    stop("`api_key` must be one nonempty string without whitespace or control characters.",
         call. = FALSE)
  }
  if (!result_string(api_key) || !nzchar(api_key)) fail()
  key <- tryCatch(enc2utf8(api_key), warning = function(w) fail(), error = function(e) fail())
  if (!validUTF8(key) ||
      !identical(tryCatch(grepl("[\\p{Z}\\p{Cc}\\p{Cf}\\p{Cs}]", key, perl = TRUE),
                          warning = function(w) TRUE, error = function(e) TRUE), FALSE)) fail()
  key
}

validate_explicit_backend_key <- function(provider, api_key) {
  if (is.null(provider) || !length(backend_key_variables[[provider]])) {
    stop("This operation has no supported explicit API-key source.", call. = FALSE)
  }
  if (provider == "vertex" && Sys.getenv(vertex_mode_variable) != "api_key") {
    stop("Select Vertex API-key mode explicitly with JUDGMENTLLM_VERTEX_AUTH_MODE=api_key.",
         call. = FALSE)
  }
  explicit_backend_key(api_key)
}

backend_credential_env <- function(provider, api_key, offline_status = FALSE) {
  if (!is.null(provider) && !credential_choice(provider, names(backend_key_variables))) {
    stop("Select an exact JudgmentLLM provider for credential handoff.", call. = FALSE)
  }
  selected <- if (!is.null(provider)) backend_key_variables[[provider]]
  if (!is.null(api_key)) api_key <- validate_explicit_backend_key(provider, api_key)

  keys <- if (offline_status) unlist(backend_key_variables, use.names = FALSE) else selected
  env <- c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1",
           backend_env_values(keys))
  if (is.null(provider) && !offline_status) return(env)
  if (offline_status || identical(provider, "vertex")) {
    env <- c(env, backend_env_values(vertex_mode_variable))
  }
  if (!offline_status) {
    # Use an allowlist. Retain platform and supported cloud/keyring context,
    # without importing unrelated provider keys or arbitrary SDK overrides.
    env <- c(env, backend_env_values(c(
      "HOME", "USERPROFILE", "APPDATA", "LOCALAPPDATA", "XDG_CONFIG_HOME",
      "XDG_RUNTIME_DIR", "DBUS_SESSION_BUS_ADDRESS"
    )))
    if (identical(provider, "vertex")) {
      env <- c(env, backend_env_values(c(
        "GOOGLE_CLOUD_PROJECT", "GOOGLE_CLOUD_LOCATION", "GOOGLE_APPLICATION_CREDENTIALS",
        "CLOUDSDK_CONFIG"
      )))
    }
  }
  if (!is.null(api_key)) {
    # For Gemini, write the preferred documented source and omit its alias.
    env <- env[!names(env) %in% selected]
    env[selected[[1L]]] <- api_key
  }
  env[!duplicated(names(env))]
}

# Only call for an operation that may use credentials. Callers pin the
# provider to the operation's route (to the original run on recovery).
# Local status, preflight and version checks use run_backend_process().
run_backend_credential_process <- function(executable, args, provider, api_key = NULL,
                                           offline_status = FALSE, ...,
                                           check_configured = FALSE,
                                           env = backend_credential_env(provider, api_key, offline_status)) {
  result <- run_backend_process(executable, args, env = env, ...)
  keys <- if (!is.null(api_key)) enc2utf8(api_key) else if (check_configured) {
    env[intersect(names(env), backend_key_variables[[provider]])]
  }
  if (!offline_status && any(vapply(keys[nzchar(keys)], function(key) {
    backend_output_has_key(result$stdout, result$stderr, key)
  }, logical(1)))) {
    backend_process_error("JudgmentLLM returned unsafe process output.",
                          "rubricllm_backend_output_invalid")
  }
  result
}

backend_output_has_key <- function(stdout, stderr, key) {
  contains <- function(text) {
    any(grepl(key, text, fixed = TRUE, useBytes = TRUE))
  }
  streams <- c(stdout, stderr)
  json_key <- as.character(jsonlite::toJSON(key, auto_unbox = TRUE))
  json_key <- substring(json_key, 2L, nchar(json_key) - 1L)
  if (contains(streams) || any(grepl(json_key, streams, fixed = TRUE, useBytes = TRUE))) {
    return(TRUE)
  }

  # A different JSON encoder may escape Unicode or slashes that jsonlite writes literally.
  has_alternate_escape <- function(text) {
    grepl("\\u", text, fixed = TRUE) | grepl("\\/", text, fixed = TRUE)
  }
  parse <- function(text) {
    # jsonlite truncates strings at NUL. Use another control character in the
    # scan so the rest stays visible. Leave literal backslash sequences alone.
    tryCatch(suppressWarnings({
      text <- gsub(r"((?<!\\)(?:\\\\)*+\K\\u0000)", r"(\\u0001)", text, perl = TRUE)
      jsonlite::parse_json(text)
    }), error = function(e) NULL)
  }
  decoded_contains <- function(value) {
    if (is.character(value)) return(contains(value))
    is.list(value) && (contains(names(value)) || any(vapply(value, decoded_contains, logical(1))))
  }
  decoded_stdout <- if (has_alternate_escape(stdout)) parse(stdout)
  if (decoded_contains(decoded_stdout)) return(TRUE)

  # Stdout is one document. Stderr is JSONL. Keep scanning standalone JSON
  # lines in stdout when it contains mixed text or lacks a complete document.
  records <- c(stderr, if (is.null(decoded_stdout)) stdout)
  lines <- unlist(strsplit(records[has_alternate_escape(records)], "\n", fixed = TRUE), use.names = FALSE)
  any(vapply(lines[has_alternate_escape(lines)], function(line) {
    decoded_contains(parse(line))
  }, logical(1)))
}
