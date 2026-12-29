test_that("setup distinguishes missing, unusable and unsupported selections", {
  root <- withr::local_tempdir()
  withr::local_options(rubricllm.backend = NULL)
  withr::local_envvar(c(RUBRICLLM_BACKEND = NA, PATH = root, R_USER_DATA_DIR = root))
  expect_message(report <- check_setup(quiet = FALSE), "No JudgmentLLM installation was found")
  expect_identical(report$backend$status, "missing")
  expect_identical(report$build$status, "not_checked")
  expect_identical(report$credentials, list(
    status = "not_checked", message = NULL, provider = NULL,
    presence = stats::setNames(logical(), character()),
    authentication = "unknown", route_access = "unknown"
  ))

  withr::local_options(rubricllm.backend = file.path(root, "private-fixture-path"))
  expect_no_message(report <- check_setup(quiet = TRUE))
  expect_identical(report$backend$status, "unusable")
  expect_match(report$backend$message, "rubricllm.backend", fixed = TRUE)
  expect_false(grepl("private-fixture-path", report$backend$message, fixed = TRUE))

  local_mocked_bindings(
    find_backend_executable = function(...) "synthetic-console",
    run_backend_process = function(executable, args, ...) {
      expect_identical(args, "--version")
      list(status = 0L, stdout = "judgmentllm 9.9.9\n")
    }
  )
  report <- check_setup(quiet = TRUE)
  expect_identical(report$backend$status, "incompatible")
  expect_identical(report$backend$version, "9.9.9")
  expect_match(report$backend$message, "Unsupported JudgmentLLM version")
  expect_identical(report$build$status, "not_checked")
})

test_that("setup probes once per command and verifies a recorded payload", {
  executable <- "synthetic-console"
  known <- read_backend_pin("named_batch_audit_backend")$package_payload_sha256
  payload <- known
  identity_exit <- 0L
  calls <- list()
  local_mocked_bindings(
    find_backend_executable = function(...) executable,
    run_backend_process = function(executable, args, env, ...) {
      calls[[length(calls) + 1L]] <<- args
      expect_false(any(unlist(backend_key_variables) %in% names(env)))
      if (identical(args, "--version")) {
        return(list(status = 0L, stdout = "judgmentllm 0.1.0a3\n"))
      }
      list(status = identity_exit, stdout = paste0(
        '{"schema_version":1,"command":"installed-identity","status":"ok","run_id":null,',
        '"run_status":null,"artifacts":{},"error":null,"data":{"installed_identity_version":1,',
        '"package_version":"0.1.0a3","package_payload_sha256":"', payload, '"}}'
      ))
    }
  )

  report <- check_setup(quiet = TRUE)
  expect_identical(calls, list("--version", c("installed-identity", "--json")))
  expect_identical(report$backend$status, "available")
  expect_identical(report$build$status, "verified")
  expect_identical(report$credentials$status, "not_checked")
  expect_null(report$backend$executable)
  expect_null(report$build$package_payload_sha256)

  report <- check_setup(quiet = TRUE, details = TRUE)
  expect_identical(report$backend$executable, executable)
  expect_identical(report$build$package_payload_sha256, known)
  expect_identical(report$build$roles, "named_batch_audit_backend")

  payload <- strrep("a", 64L)
  expect_identical(check_setup(quiet = TRUE)$build$status, "unrecognized")
  payload <- "malformed"
  expect_identical(check_setup(quiet = TRUE)$build$status, "unavailable")
  identity_exit <- 2L
  payload <- known
  expect_identical(check_setup(quiet = TRUE)$build$status, "unavailable")
})

test_that("setup reports selected local presence without credential handoff", {
  withr::local_envvar(c(GOOGLE_API_KEY = " ", GEMINI_API_KEY = "synthetic-presence",
                       OPENAI_API_KEY = "synthetic-unrelated"))
  local_mocked_bindings(run_backend_credential_process = function(...) {
    stop("Unexpected credential handoff.")
  })
  missing <- file.path(withr::local_tempdir(), "missing-console")
  output <- capture.output(report <- check_setup("gemini", missing, quiet = FALSE),
                           type = "message")
  unknown <- "Provider authentication and route access are unknown."
  expected <- paste("GOOGLE_API_KEY is unset or blank, GEMINI_API_KEY is nonblank.", unknown)
  expect_identical(output[[2L]], expected)
  expect_identical(report$credentials, list(
    status = "present", message = expected, provider = "gemini",
    presence = c(GOOGLE_API_KEY = FALSE, GEMINI_API_KEY = TRUE),
    authentication = "unknown", route_access = "unknown"
  ))
  expect_false(any(grepl("synthetic-", c(output, capture.output(str(report))), fixed = TRUE)))
  expect_identical(Sys.getenv("GEMINI_API_KEY"), "synthetic-presence")

  withr::local_envvar(c(GEMINI_API_KEY = NA))
  expect_no_message(report <- check_setup("gemini", missing, quiet = TRUE))
  expect_identical(report$credentials, list(
    status = "missing",
    message = paste("GOOGLE_API_KEY is unset or blank, GEMINI_API_KEY is unset or blank.", unknown),
    provider = "gemini", presence = c(GOOGLE_API_KEY = FALSE, GEMINI_API_KEY = FALSE),
    authentication = "unknown", route_access = "unknown"
  ))
  expect_identical(check_setup("ollama", missing, quiet = TRUE)$credentials, list(
    status = "not_applicable", message = paste("Ollama has no API-key variable.", unknown),
    provider = "ollama", presence = stats::setNames(logical(), character()),
    authentication = "unknown", route_access = "unknown"
  ))
  expect_error(check_setup("Gemini"), "exact JudgmentLLM provider")
})

test_that("managed store initialization preserves the backend's local storage diagnostic", {
  store <- withr::local_tempdir()
  reply <- list(schema_version = 1L, command = "runs", status = "error",
    run_id = NULL, run_status = NULL, artifacts = stats::setNames(list(), character()),
    data = stats::setNames(list(), character()),
    error = list(category = "unsupported_capability", message = "", retryable = FALSE))
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    expect_identical(args, c("runs", "init", "--store", store, "--json"))
    list(status = 2L, stdout = rubric_encode_json(reply), stderr = "Private subprocess output")
  })
  initialize <- function() initialize_managed_scoring_store(list(executable = "fixture"), store)
  for (volume in c("ext4 with barriers", "APFS", "fixed NTFS")) {
    reply$error$message <- paste(
      "Choose a private writable directory owned by your account on local", volume,
      "for active run storage. Use the original run directory when recovering existing execution.")
    error <- expect_error(initialize(), class = "rubricllm_managed_storage_unsupported")
    expect_identical(conditionMessage(error), reply$error$message)
    expect_s3_class(error, "rubricllm_managed_backend_unavailable")
    expect_identical(error$store, store)
    expect_identical(error$category, "unsupported_capability")
    expect_false(error$retryable)
  }
  reply$error$category <- "validation"
  error <- expect_error(initialize(), class = "rubricllm_managed_backend_unavailable")
  expect_false(inherits(error, "rubricllm_managed_storage_unsupported"))
  expect_identical(conditionMessage(error), "JudgmentLLM could not initialize the new managed scoring directory.")
})

test_that("setup reports an unverified explicit managed console without launching it", {
  root <- withr::local_tempdir()
  console <- file.path(root, "unverified-console.exe")
  writeLines("incomplete installation", console)
  Sys.chmod(console, "0700")
  local_mocked_bindings(
    judgment_install_root = function() root,
    run_backend_process = function(...) stop("unexpected launch")
  )
  report <- check_setup(executable = console, quiet = TRUE)
  expect_identical(report$backend$status, "unusable")
  expect_match(report$backend$message, "failed verification", fixed = TRUE)
  expect_match(report$backend$message, "install_backend()", fixed = TRUE)
  expect_false(grepl("unverified-console", report$backend$message, fixed = TRUE))
  expect_identical(report$build$status, "not_checked")
})

test_that("a managed path cannot redirect explicit selection to an external console", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  external <- withr::local_tempfile()
  writeLines("synthetic console", external)
  Sys.chmod(external, "0700")
  redirected <- file.path(root, "judgmentllm")
  expect_true(file.symlink(external, redirected))
  local_mocked_bindings(judgment_install_root = function() root)
  expect_identical(find_backend_executable(external), normalizePath(external))
  expect_error(find_backend_executable(redirected), "failed verification")
})
