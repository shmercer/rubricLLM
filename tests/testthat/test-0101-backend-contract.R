test_that("the installed CLI version line matches the bundled pin", {
  expect_identical(check_backend_version("judgmentllm 0.1.0a3\n"), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a3\r\n"), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a3"), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a4\n"), "0.1.0a4")
})

test_that("other versions receive an actionable compatibility error", {
  error <- expect_error(
    check_backend_version("judgmentllm 0.1.0a5\n"),
    "Unsupported JudgmentLLM version 0\\.1\\.0a5.*reviewed JudgmentLLM wheel for 0\\.1\\.0a4 or 0\\.1\\.0a3",
    class = "rubricllm_unsupported_backend_version"
  )
  expect_identical(error$version, "0.1.0a5")
  expect_identical(error$expected_version, c("0.1.0a4", "0.1.0a3"))
  expect_error(
    check_backend_version("judgmentllm 0.1.0a3+local\n"),
    class = "rubricllm_unsupported_backend_version"
  )
})

test_that("invalid version output is rejected without echoing it", {
  for (stdout in list(NA_character_, character(), "", "0.1.0a3",
                      '{"version":"0.1.0a3"}',
                      "judgmentllm 0.1.0a3\nextra output\n")) {
    expect_error(
      check_backend_version(stdout),
      "^Expected one JudgmentLLM version line",
      class = "rubricllm_invalid_backend_version"
    )
  }
})

test_that("saved Batch controls payload still has an exact managed reader", {
  historical <- read_backend_pin("managed_project_storage_batch_controls")
  current <- read_backend_pin(current_managed_backend_role)
  payload <- "6d331f973b358e9b4f7f947382e88cef4cf6d241dc9ca33bfefe06d02f448315"
  identity <- list(package_version = historical$version, package_payload_sha256 = payload)
  expect_identical(historical$package_payload_sha256, payload)
  expect_false(backend_identity_matches(identity, current))
  expect_identical(managed_backend_pin(identity), historical)
  expect_true(managed_saved_cut_payload(payload))
})

test_that("ordinary capability discovery is versioned, offline and model-independent", {
  envelope <- list(schema_version = 1L, status = "ok", command = "capabilities",
                   artifacts = structure(list(), names = character()), data = list(capability_contract_version = 1L,
                               features = list("ordinary-native-batch", "openai-explicit-cache-batch",
                                               "gemini-explicit-cache-live", "gemini-explicit-cache-batch")))
  local_mocked_bindings(
    run_backend_process = function(executable, args, env, timeout, ...) {
      expect_identical(args, c("capabilities", "--json"))
      expect_false("OPENAI_API_KEY" %in% names(env))
      list(status = 0L, stdout = rubric_encode_json(envelope))
    }
  )
  advertised <- backend_ordinary_capabilities(list(executable = "test-console"))
  expect_identical(advertised, unlist(envelope$data$features))
  expect_true(backend_ordinary_cache_feature("gemini", "live") %in% advertised)
  expect_true(backend_ordinary_cache_feature("gemini", "batch") %in% advertised)
  input <- list(provider = "openai", endpoint = "responses", mode = "batch_native",
                model = "gpt-6-luna-fixture-new")
  expect_true(batch_study_route(input, ordinary = TRUE))
  expect_false(batch_study_route(input, ordinary = FALSE))
  expect_false(batch_study_route(modifyList(input, list(endpoint = "decisions")), ordinary = TRUE))
  envelope$data$capability_contract_version <- 2L
  expect_identical(backend_ordinary_capabilities(list(executable = "test-console")), character())
})

test_that("managed compatibility still checks the reviewed backend and platform", {
  platform <- switch(unname(Sys.info()[["sysname"]]), Linux = "linux", Darwin = "darwin",
                     Windows = "win32")
  skip_if(is.null(platform))
  pin <- list(version = "0.1.0a3", package_payload_sha256 = strrep("a", 64),
              managed_runtime_contract_version = 1L)
  data <- list(managed_installation_version = 2L, managed_runtime_contract_version = 1L,
               package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256,
               managed_runtime_profile_id = strrep("b", 64), runtime_archive_sha256 = NULL,
               runtime_platform = platform, runtime_architecture = "arm64",
               runtime_python_version = "3.13.1", runtime_sqlite_version = "3.55.1",
               runtime_filesystem = "native")
  local_mocked_bindings(run_backend_process = function(...) {
    report <- list(schema_version = 1L, command = "installed-identity", status = "ok",
                   artifacts = structure(list(), names = character()), data = data)
    list(status = 0L, stdout = rubric_encode_json(report))
  })
  backend <- list(executable = "test-console")
  expect_identical(verify_managed_backend(backend, pin)$runtime_python_version, "3.13.1")
  expect_error(verify_managed_backend(backend, pin[names(pin) != "managed_runtime_contract_version"]),
               class = "rubricllm_managed_backend_unavailable")
  data$package_payload_sha256 <- strrep("c", 64)
  expect_error(verify_managed_backend(backend, pin), class = "rubricllm_managed_backend_unavailable")
})

test_that("only an explicit historical unknown command permits ordinary identity fallback", {
  legacy <- list(version = "0.1.0a3")
  reply <- list(status = 2L, stdout = paste0(
    '{"schema_version":1,"command":"unknown","status":"error","run_id":null,',
    '"run_status":null,"artifacts":{},"data":{},"error":{"category":"usage",',
    '"message":"Invalid command arguments. Use the command\'s --help for usage.","retryable":false}}'
  ))
  local_mocked_bindings(probe_backend_identity = function(...) reply)
  expect_true(scoring_ordinary_backend_identity(legacy))
  expect_false(scoring_ordinary_backend_identity(list(version = "0.1.0a4")))
  original <- reply$stdout
  for (bad in c("{}", "{", sub("usage", "execution", original), sub("unknown", "installed-identity", original),
                sub("false", "true", original), sub('"data":{}', '"data":[]', original, fixed = TRUE))) {
    reply$stdout <- bad
    expect_false(scoring_ordinary_backend_identity(legacy))
  }
  reply <- list(status = 1L, stdout = original)
  expect_false(scoring_ordinary_backend_identity(legacy))
})
