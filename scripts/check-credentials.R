# Sourced only by the installed-backend lane. These are public CLI operations,
# not R lifecycle wrappers. The launcher runs preparation and recovery in
# separate clean R processes, each under the inherited socket filter.
check_missing_auth_verify <- function(backend) {
  result <- rubricllm_auth_verify("openai", executable = backend$executable, allow_network = TRUE)
  stopifnot(identical(result$schema_version, 1L), identical(result$command, "auth verify"),
            identical(result$status, "partial"), identical(attr(result, "exit_status"), 3L),
            identical(result$error$category, "partial_completion"),
            identical(result$data$schema_version, 1L),
            identical(result$data$operation, "openai.models.list"),
            identical(result$data$verification_status, "inconclusive"),
            identical(result$data$diagnostic_code, "missing_api_key"),
            is.null(result$data$source))
  cat("Installed OpenAI auth verify returned the missing-key diagnostic without provider access.\n")
}

check_credentials <- function(backend, phase) {
  root <- file.path(Sys.getenv("HOME"), "credential-fixture")
  key_vars <- c(unlist(rubricLLM:::backend_key_variables, use.names = FALSE),
                "JUDGMENTLLM_VERTEX_AUTH_MODE")
  stopifnot(all(is.na(Sys.getenv(key_vars, unset = NA_character_))))
  sentinels <- c(openai = "synthetic-openai-handoff-r1-12",
                 preferred = "synthetic-preferred-gemini-r1-12",
                 alias = "synthetic-gemini-alias-r1-12",
                 override = "synthetic-explicit-handoff-r1-12")

  no_credentials <- function(result) {
    text <- c(capture.output(str(result)), capture.output(dput(result)))
    stopifnot(!any(vapply(sentinels, function(key) any(grepl(key, text, fixed = TRUE)),
                          logical(1))))
  }
  args_for <- function(action, run) {
    c("batch", action, "--run", run, "--store", file.path(root, run))
  }
  run_cli <- function(args, provider = NULL, key = NULL, exits = 0L) {
    args <- c(args, "--json")
    process <- if (is.null(provider)) {
      rubricLLM:::run_backend_process(backend$executable, args)
    } else {
      rubricLLM:::run_backend_credential_process(backend$executable, args, provider, key)
    }
    stopifnot(process$status %in% exits)
    no_credentials(process)
    result <- jsonlite::parse_json(process$stdout)
    stopifnot(identical(result$schema_version, 1L),
              identical(result$command, paste(head(args, 2L), collapse = " ")))
    result
  }

  if (phase == "prepare") {
    stopifnot(dir.create(root, mode = "0700"))
    input <- file.path(root, "responses.jsonl")
    writeLines('{"schema_version":1,"item_id":"007","text":"Synthetic response."}', input)
    rubric <- rubric_spec("001", "Writing", list(rubric_trait("01", "Clarity", "", c(Low = 0, High = 3))))
    native <- scoring_spec(
      "openai", "responses", "gpt-6-luna", input, rubric, account_scope = "synthetic-account",
      execution = execution_spec(mode = "batch_native"),
      prompt = prompt_spec(structured_output = "text")
    )
    config <- file.path(root, "native.json")
    writeLines(scoring_json(native), config)
    native_prepared <- run_cli(c(args_for("prepare", "native"), "--config", config))
    stopifnot(native_prepared$data$batch$jobs == 1L, native_prepared$data$batch$accepted_jobs == 0L)

    mock <- jsonlite::parse_json(scoring_json(native))
    mock$schema_version <- 2L
    mock$provider <- "mock"
    mock$endpoint <- "synthetic"
    mock$model <- "synthetic-credential-fixture"
    mock$account_scope <- NULL
    config <- file.path(root, "mock.json")
    writeLines(jsonlite::toJSON(mock, auto_unbox = TRUE, null = "null"), config)
    for (run in c("mock-collect", "mock-cancel")) {
      prepared <- run_cli(c(args_for("prepare", run), "--config", config))
      submitted <- run_cli(args_for("submit", run))
      stopifnot(prepared$data$batch$accepted_jobs == 0L,
                submitted$data$batch$accepted_jobs == 1L)
    }
    cat("Offline OpenAI Responses Batch preparation and two mock Batch submissions passed.\n")
    return(invisible(NULL))
  }

  stopifnot(identical(phase, "recover"))
  native <- run_cli(args_for("status", "native"))
  mock <- run_cli(args_for("status", "mock-collect"))
  stopifnot(identical(native$run_id, "native"), native$data$batch$accepted_jobs == 0L,
            identical(mock$run_id, "mock-collect"), mock$data$batch$accepted_jobs == 1L)
  cat("Fresh key-free R process read the original native and submitted mock stores.\n")

  manifest <- native$artifacts$manifest
  stopifnot(file.exists(manifest))
  sealed <- digest::digest(file = manifest, algo = "sha256")
  refreshed <- run_cli(c(args_for("status", "native"), "--refresh"),
                       provider = "openai", key = sentinels[["openai"]])
  stopifnot(identical(refreshed$run_id, native$run_id),
            identical(refreshed$artifacts$manifest, manifest),
            identical(digest::digest(file = manifest, algo = "sha256"), sealed),
            refreshed$data$batch$accepted_jobs == 0L,
            is.na(Sys.getenv("OPENAI_API_KEY", unset = NA_character_)))
  cat("OpenAI Responses refresh dispatched on the original prepared run with no accepted remote jobs.\n")

  run_cli(c(args_for("status", "mock-collect"), "--refresh"))
  collected <- run_cli(args_for("collect", "mock-collect"))
  reopened <- run_cli(args_for("resume", "mock-collect"))
  cancelled <- run_cli(args_for("cancel", "mock-cancel"), exits = c(0L, 3L))
  stopifnot(collected$data$batch$missing_members == 0L,
            reopened$data$batch$accepted_jobs == 1L, reopened$data$batch$missing_members == 0L,
            cancelled$data$batch$accepted_jobs == 1L, cancelled$data$batch$cancel_all)
  cat("Mock refresh, collection, fresh-process resume and cancel used the original runs.\n")

  before <- list.files(Sys.getenv("HOME"), all.files = TRUE, no.. = TRUE)
  offline <- function(...) rubricllm_auth_status(..., executable = backend$executable)
  status <- function(result, provider) {
    Filter(function(row) identical(row$provider, provider), result$data$providers)[[1L]]
  }
  initial <- offline()
  missing <- offline(require = c("vertex", "ollama", "openai", "openai"))
  stopifnot(!any(check_llm_api_keys(FALSE)$has_key), initial$data$requirements_met,
            identical(status(initial, "vertex")$source, "google_adc"),
            identical(status(initial, "vertex")$status, "unknown"),
            identical(status(initial, "ollama")$status, "not_required"),
            identical(status(initial, "openai")$diagnostic_code, "missing_api_key"),
            identical(missing$data$required_providers, list("openai", "vertex", "ollama")),
            identical(missing$data$requirements_met, FALSE), attr(missing, "exit_status") == 2L)
  # The clean R session has no provider keys here, and sockets are blocked.
  check_missing_auth_verify(backend)
  on.exit(Sys.unsetenv(key_vars))
  Sys.setenv(OPENAI_API_KEY = sentinels[["openai"]], GEMINI_API_KEY = sentinels[["alias"]])
  inherited <- offline(require = c("openai", "gemini"))
  stopifnot(inherited$data$requirements_met,
            identical(status(inherited, "openai")$source, "OPENAI_API_KEY"),
            identical(status(inherited, "gemini")$source, "GEMINI_API_KEY"))
  Sys.setenv(GOOGLE_API_KEY = paste0(sentinels[["preferred"]], " "))
  malformed <- offline(require = "gemini")
  stopifnot(!malformed$data$requirements_met, is.null(status(malformed, "gemini")$source),
            identical(status(malformed, "gemini")$diagnostic_code, "malformed_api_key"))
  override <- offline(require = "gemini", provider = "gemini", api_key = sentinels[["override"]])
  stopifnot(override$data$requirements_met,
            identical(status(override, "gemini")$source, "GOOGLE_API_KEY"),
            identical(Sys.getenv("GOOGLE_API_KEY"), paste0(sentinels[["preferred"]], " ")),
            identical(Sys.getenv("GEMINI_API_KEY"), sentinels[["alias"]]))
  Sys.setenv(JUDGMENTLLM_VERTEX_AUTH_MODE = "api_key")
  vertex <- offline(require = "vertex", provider = "vertex", api_key = sentinels[["override"]])
  stopifnot(vertex$data$requirements_met,
            identical(status(vertex, "vertex")$source, "JUDGMENTLLM_VERTEX_API_KEY"),
            identical(status(vertex, "vertex")$status_version, 2L),
            is.na(Sys.getenv("JUDGMENTLLM_VERTEX_API_KEY", unset = NA_character_)))
  for (result in list(initial, missing, inherited, malformed, override, vertex)) no_credentials(result)
  help <- run_cli(c("auth", "verify", "--help"))
  stopifnot(grepl("--provider", help$data$help, fixed = TRUE),
            identical(list.files(Sys.getenv("HOME"), all.files = TRUE, no.. = TRUE), before))
  cat("Installed auth status passed presence, require, alias, override and Vertex checks. Verification help checked offline.\n")

  # Scan the synthetic stores as bytes for the sentinels. No store schema or
  # credential files are read by the test.
  for (file in list.files(root, recursive = TRUE, all.files = TRUE, full.names = TRUE)) {
    bytes <- readBin(file, "raw", n = file.info(file)$size)
    stopifnot(!any(vapply(sentinels, function(key) length(grepRaw(key, bytes)) > 0L, logical(1))))
  }
  cat("No credential sentinel in process output, status objects or synthetic run artifacts.\n")
}
