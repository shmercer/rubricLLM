local_credential_fixture <- function(..., .local_envir = parent.frame()) {
  names <- c(unlist(backend_key_variables, use.names = FALSE), vertex_mode_variable)
  withr::local_envvar(stats::setNames(rep(NA_character_, length(names)), names),
                      .local_envir = .local_envir)
  withr::local_envvar(c(...), .local_envir = .local_envir)
}

auth_fixture_result <- function(command, data, exit = 0L, error = NULL, stderr = "") {
  envelope <- list(schema_version = 1L, command = command,
                   status = switch(as.character(exit), `0` = "ok", `3` = "partial", "error"),
                   run_id = NULL, run_status = NULL, artifacts = stats::setNames(list(), character()),
                   data = data, error = error)
  list(status = exit, stdout = rubric_encode_json(envelope), stderr = stderr)
}

test_that("presence-only checks show aliases and never print key values", {
  local_credential_fixture(OPENAI_API_KEY = "synthetic-openai-for-presence",
                           GOOGLE_API_KEY = "  ",
                           GEMINI_API_KEY = "synthetic-gemini-for-presence")
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend lookup."))
  expect_message(keys <- check_llm_api_keys(), "2 of 7 API key variables")
  expect_s3_class(keys, "tbl_df")
  expect_identical(names(keys), c("backend", "service", "env_var", "has_key"))
  expect_identical(keys$env_var[keys$has_key], c("OPENAI_API_KEY", "GEMINI_API_KEY"))
  expect_false(any(grepl("synthetic-.*-for-presence", capture.output(print(keys)))))
  expect_identical(check_llm_api_keys(FALSE), keys)
  expect_error(check_llm_api_keys(NA), "TRUE or FALSE")
})

test_that("credential checks leave user startup files under user control", {
  local_credential_fixture()
  startup <- withr::local_tempdir()
  envfile <- file.path(startup, ".Renviron")
  profile <- file.path(startup, ".Rprofile")
  env_line <- "OPENAI_API_KEY=synthetic-startup-file-only"
  profile_line <- 'stop("Unexpected startup profile evaluation.")'
  writeLines(env_line, envfile)
  writeLines(profile_line, profile)
  withr::local_envvar(c(R_ENVIRON_USER = envfile, R_PROFILE_USER = profile))

  expect_false(any(check_llm_api_keys(FALSE)$has_key))
  env <- backend_credential_env("openai", "synthetic-child-only")
  expect_false(any(c("R_ENVIRON_USER", "R_PROFILE_USER") %in% names(env)))
  expect_identical(readLines(envfile), env_line)
  expect_identical(readLines(profile), profile_line)
  expect_true(is.na(Sys.getenv("OPENAI_API_KEY", unset = NA_character_)))
})

test_that("the credential child gets unchanged selected keys and scope only", {
  local_credential_fixture(
    OPENAI_API_KEY = "synthetic-unrelated-provider",
    GOOGLE_API_KEY = "synthetic-higher-priority",
    GEMINI_API_KEY = "synthetic-alias",
    JUDGMENTLLM_VERTEX_API_KEY = "synthetic-vertex",
    DBUS_SESSION_BUS_ADDRESS = "synthetic-keyring-context"
  )
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  args <- c("--vanilla", "-e", paste(
    'stopifnot(identical(Sys.getenv("PYTHONNOUSERSITE"), "1"))',
    'stopifnot(identical(commandArgs(TRUE), "intended command argument"))',
    'stopifnot(identical(as.integer(charToRaw(Sys.getenv("GOOGLE_API_KEY"))), c(115L, 121L, 110L, 45L, 34L, 92L)))',
    'stopifnot(all(is.na(Sys.getenv(c("GEMINI_API_KEY", "OPENAI_API_KEY", "JUDGMENTLLM_VERTEX_API_KEY"), unset = NA))))',
    'quit(status = 3L)', sep = "; "
  ), "intended command argument")
  result <- run_backend_credential_process(rscript, args, "gemini", 'syn-"\\')
  expect_identical(result, list(status = 3L, stdout = "", stderr = ""))
  expect_identical(Sys.getenv(c("GOOGLE_API_KEY", "GEMINI_API_KEY"), names = FALSE),
                   c("synthetic-higher-priority", "synthetic-alias"))

  env <- backend_credential_env("gemini", NULL)
  expect_identical(env[c("GOOGLE_API_KEY", "GEMINI_API_KEY")],
                   c(GOOGLE_API_KEY = "synthetic-higher-priority", GEMINI_API_KEY = "synthetic-alias"))
  expect_false("OPENAI_API_KEY" %in% names(env))
  expect_identical(env[["DBUS_SESSION_BUS_ADDRESS"]], "synthetic-keyring-context")
  expect_false(any(unlist(backend_key_variables) %in% names(backend_process_env())))
  expect_false("DBUS_SESSION_BUS_ADDRESS" %in% names(backend_credential_env(NULL, NULL)))
  withr::local_envvar(c(GOOGLE_API_KEY = NA, GEMINI_API_KEY = "synthetic-session-update"))
  expect_identical(backend_credential_env("gemini", NULL)[["GEMINI_API_KEY"]],
                   "synthetic-session-update")
})

test_that("unsupported and malformed overrides fail without printing their values", {
  local_credential_fixture(GOOGLE_API_KEY = "synthetic-dev")
  malformed <- list("", " ", "synthetic\ninvalid", "synthetic\u200binvalid",
                    "synthetic\u00a0invalid", NA_character_, 1L, c("one", "two"))
  for (key in malformed) {
    failure <- expect_error(backend_credential_env("openai", key), "one nonempty string")
    expect_false(grepl("synthetic", conditionMessage(failure)))
    expect_null(conditionCall(failure))
  }
  expect_error(backend_credential_env("ollama", "synthetic-exact"), "no supported explicit")
  expect_error(backend_credential_env("vertex", "synthetic-exact"), "Select Vertex API-key mode")
  withr::local_envvar(c(JUDGMENTLLM_VERTEX_AUTH_MODE = "api_key",
                       GOOGLE_CLOUD_PROJECT = "synthetic-project",
                       GOOGLE_APPLICATION_CREDENTIALS = "nonexistent-synthetic-path"))
  env <- backend_credential_env("vertex", "synthetic-exact")
  expect_identical(env[["JUDGMENTLLM_VERTEX_API_KEY"]], "synthetic-exact")
  expect_identical(env[["JUDGMENTLLM_VERTEX_AUTH_MODE"]], "api_key")
  expect_identical(env[["GOOGLE_CLOUD_PROJECT"]], "synthetic-project")
  expect_false("GOOGLE_API_KEY" %in% names(env))
  env <- backend_credential_env(NULL, NULL, offline_status = TRUE)
  expect_false("GOOGLE_APPLICATION_CREDENTIALS" %in% names(env))
  expect_false("GOOGLE_CLOUD_PROJECT" %in% names(env))
  expect_false("JUDGMENTLLM_VERTEX_API_KEY" %in% names(env))
})

test_that("credential transport withholds echoed process output and survives interruption", {
  local_credential_fixture(OPENAI_API_KEY = "synthetic-parent-key")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  key <- "synthetic-child-key"
  for (stream in c("stdout", "stderr")) {
    args <- c("--vanilla", "-e",
              sprintf('cat(Sys.getenv("OPENAI_API_KEY"), file = %s()); quit(status = 1)', stream))
    error <- tryCatch(run_backend_credential_process(rscript, args, "openai", key), error = identity)
    expect_s3_class(error, "rubricllm_backend_output_invalid")
    expect_false(any(grepl(key, capture.output(str(error)), fixed = TRUE)))
    expect_identical(Sys.getenv("OPENAI_API_KEY"), "synthetic-parent-key")
  }

  child <- NULL
  local_mocked_bindings(collect_backend_output = function(process, ...) {
    child <<- process
    signalCondition(structure(list(), class = c("interrupt", "condition")))
  })
  interrupted <- tryCatch({
    run_backend_credential_process(rscript, c("--vanilla", "-e", "Sys.sleep(10)"),
                                   "openai", "synthetic-interrupted-key")
    FALSE
  }, interrupt = function(e) TRUE)
  expect_true(interrupted)
  expect_false(child$is_alive())
  expect_identical(Sys.getenv("OPENAI_API_KEY"), "synthetic-parent-key")
})

test_that("credential transport catches JSON encodings of scoped key echoes", {
  stderr <- paste0('{"event":"diagnostic"}\n',
                   '{"message":"scoped-credential-\\u00e9\\/key"}\n')
  local_mocked_bindings(run_backend_process = function(...) {
    list(status = 1L, stdout = "", stderr = stderr)
  })
  key <- "scoped-credential-\u00e9/key"
  local_credential_fixture(OPENAI_API_KEY = key)
  for (output in c(stderr, '{"message":"prefix\\u0000scoped-credential-\\u00e9\\/key"}')) {
    stderr <- output
    for (override in list(key, NULL)) {
      failure <- tryCatch(run_backend_credential_process(
        "synthetic-console", "resume", "openai", override, check_configured = is.null(override)
      ), error = identity)
      expect_s3_class(failure, "rubricllm_backend_output_invalid")
      expect_false(any(grepl("scoped-credential", capture.output(str(failure)), fixed = TRUE)))
    }
  }
})

test_that("verification requires separate consent and limits the public CLI route", {
  local_credential_fixture(OPENAI_API_KEY = "synthetic-unrelated-key")
  calls <- 0L
  stderr <- "synthetic-private-stderr"
  local_mocked_bindings(
    rubricllm_backend = function(executable) {
      calls <<- calls + 1L
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(executable, "synthetic-console")
      expect_identical(args, c("auth", "verify", "--provider", "gemini", "--json"))
      expect_identical(env[["GOOGLE_API_KEY"]], "synthetic-verification-key")
      expect_false("OPENAI_API_KEY" %in% names(env))
      auth_fixture_result("auth verify", exit = 3L,
        data = list(schema_version = 1L, provider = "gemini", source = "GOOGLE_API_KEY",
                    operation = "gemini.models.list", checked_at = "2026-12-05T20:00:00.000001Z",
                    verification_status = "inconclusive", diagnostic_code = "inconclusive_response"),
        error = list(category = "partial_completion", message = "synthetic-private-sdk-text",
                     retryable = FALSE),
        stderr = stderr)
    }
  )
  expect_error(rubricllm_auth_verify("gemini"), "explicit")
  expect_error(rubricllm_auth_verify("vertex", allow_network = TRUE), "only")
  expect_identical(calls, 0L)
  answer <- rubricllm_auth_verify("gemini", "synthetic-console",
                                 "synthetic-verification-key", allow_network = TRUE)
  expect_identical(calls, 1L)
  expect_identical(answer$data$schema_version, 1L)
  expect_identical(answer$data$verification_status, "inconclusive")
  expect_identical(attr(answer, "exit_status"), 3L)
  expect_false(any(grepl("synthetic-private", capture.output(str(answer)))))

  stderr <- paste0('{"event":"progress"}\r\n',
                   '{"message":"synthetic-\\u0076erification-key"}\r\n',
                   'synthetic-private-stderr\r\n')
  failure <- tryCatch(
    rubricllm_auth_verify("gemini", "synthetic-console", "synthetic-verification-key",
                          allow_network = TRUE),
    error = identity
  )
  expect_s3_class(failure, "rubricllm_backend_output_invalid")
  expect_false(any(grepl("synthetic-(verification|private)", capture.output(str(failure)))))
})

test_that("status rejects invalid inputs and incompatible output without echoing it", {
  local_credential_fixture()
  calls <- 0L
  local_mocked_bindings(rubricllm_backend = function(executable) {
    calls <<- calls + 1L
    list(executable = executable, version = "0.1.0a3")
  }, run_backend_process = function(...) {
    list(status = 0L, stdout = '["synthetic-sensitive-response"]', stderr = "synthetic-sensitive-stderr")
  })
  expect_error(rubricllm_auth_status(require = "--secret"), "exact JudgmentLLM")
  expect_error(rubricllm_auth_status(api_key = "synthetic"), "together")
  expect_error(rubricllm_auth_status(provider = "gemini", api_key = "synthetic\n"), "one nonempty string")
  expect_identical(calls, 0L)
  error <- expect_error(rubricllm_auth_status(), class = "rubricllm_backend_protocol_error")
  expect_false(any(grepl("synthetic-sensitive", capture.output(str(error)))))
})
