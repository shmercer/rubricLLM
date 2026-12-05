live_test_spec <- function(provider = "mock", endpoint = "synthetic", mode = "live") {
  scoring_spec(provider, endpoint, "offline", list(path = "inputs/items.jsonl",
    format = "jsonl", allow_empty_text = FALSE), "inputs/rubric.json", 4L,
    execution = execution_spec(mode = mode), output_path = "other output")
}

live_test_response <- function(store, exit = 0L, run_id = "007", run_status = "completed",
                               category = NULL, route = list(provider = "mock", endpoint = "synthetic")) {
  counts <- list(planned_tasks = 2L, completed_tasks = 2L, failed_tasks = 0L,
                 cancelled_tasks = 0L, blocked_tasks = 0L, pending_tasks = 0L, attempts = 2L,
                 successful_results = 2L, unsuccessful_results = 0L, unresolved_submissions = 0L)
  if (exit == 3L) {
    counts[c("completed_tasks", "failed_tasks", "successful_results", "unsuccessful_results")] <-
      rep(list(1L), 4)
  }
  empty <- stats::setNames(list(), character())
  envelope <- list(schema_version = 1L, command = "run",
    status = switch(as.character(exit), `0` = "ok", `3` = "partial", "error"),
    run_id = run_id, run_status = run_status,
    artifacts = if (is.null(run_status)) empty else list(store = store),
    data = if (is.null(run_status)) empty else c(list(task_kind = "rubric", model = "offline"), route, counts),
    error = if (!is.null(category)) list(category = category, retryable = FALSE,
                                         message = "private synthetic diagnostic"))
  list(status = exit, stdout = rubric_encode_json(envelope), stderr = "private synthetic stderr")
}

test_that("live scoring stages the original typed config and dispatches exactly one run", {
  root <- withr::local_tempdir(pattern = "live caf\u00e9 & ")
  withr::local_dir(root)
  dir.create("inputs")
  writeLines("{}", "inputs/mock fixture.json")
  fixture_path <- normalizePath("inputs/mock fixture.json", winslash = "/", mustWork = TRUE)
  spec <- live_test_spec()
  original <- scoring_json(spec)
  # Windows can return an 8.3 alias for the working directory and a long path
  # for the normalized store. Source paths are relative to the working directory.
  source_dir <- getwd()
  expected <- jsonlite::parse_json(original)
  expected$input$path <- file.path(source_dir, "inputs", "items.jsonl")
  expected$rubric <- file.path(source_dir, "inputs", "rubric.json")
  expected$output_path <- file.path(source_dir, "other output")
  checked <- 0L
  runs <- 0L
  withr::local_envvar(OPENAI_API_KEY = "synthetic-unrelated-live-key")
  local_mocked_bindings(
    rubricllm_backend = function(executable) {
      expect_identical(executable, "fixture")
      checked <<- checked + 1L
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env, timeout) {
      runs <<- runs + 1L
      store <- args[[5L]]
      expect_identical(executable, "fixture")
      expect_identical(args, c("run", "--config", file.path(store, "scoring.json"), "--store", store,
                              "--mock-fixture", fixture_path, "--json"))
      expect_identical(timeout, 42)
      expect_false("OPENAI_API_KEY" %in% names(env))
      expect_identical(read_scoring_run(store)$outcome, "unknown")
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire, expected)
      live_test_response(store)
    }
  )
  run <- score_responses(spec, "new store", backend = list(executable = "fixture"),
                         timeout = 42, mock_fixture = "inputs/mock fixture.json")
  expect_identical(checked, 1L)
  expect_identical(runs, 1L)
  expect_s3_class(run, "rubricllm_run")
  expect_identical(run$run_id, "007")
  expect_identical(run$outcome, "completed")
  expect_identical(run$counts$successful_results, 2L)
  expect_identical(run, read_scoring_run("new store"))
  expect_identical(scoring_json(spec), original)
  expect_error(score_responses(spec, "new store", backend = "fixture"), "new run directory")
  expect_identical(runs, 1L)
  expect_identical(run, read_scoring_run("new store"))
})

test_that("modes, malformed keys, and mock controls are rejected before dispatch", {
  root <- withr::local_tempdir()
  store <- file.path(root, "store")
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend lookup"))
  for (mode in list(NULL, "batch_native")) {
    spec <- if (identical(mode, "batch_native")) {
      scoring_spec("mock", "synthetic", "offline", "items.jsonl", "rubric.json",
                   prompt = prompt_spec(structured_output = "text"), execution = execution_spec(mode = mode))
    } else {
      scoring_spec("mock", "synthetic", "offline", "items.jsonl", "rubric.json", 4L)
    }
    expect_error(score_responses(spec, store), "explicitly set to 'live' or 'bulk_live'")
  }
  expect_error(score_responses(live_test_spec(), store, api_key = "sentinel-mock"), "no supported explicit")
  gemini <- live_test_spec("gemini", "decisions")
  expect_error(score_responses(gemini, store, api_key = "synthetic malformed"), "nonempty string")
  expect_error(score_responses(gemini, store, mock_fixture = "fixture.json"), "mock/synthetic")
  expect_error(score_responses(gemini, store, timeout = 0), "positive finite")
  expect_false(dir.exists(store))
})

test_that("managed bulk-live stages grouping and limits and preserves a rejected mode", {
  root <- withr::local_tempdir()
  spec <- live_test_spec("openai", "decisions", "bulk_live")
  spec$execution <- execution_spec(
    mode = "bulk_live", concurrency = 2L,
    bulk_limits = list(tokens_per_minute = 1000L),
    request_grouping = list(mode = "auto", max_questions_per_request = 2L)
  )
  requested <- jsonlite::parse_json(scoring_json(spec))$execution
  calls <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      calls <<- calls + 1L
      store <- args[[5L]]
      expect_identical(args, c("run", "--config", file.path(store, "scoring.json"),
                              "--store", store, "--json"))
      expect_identical(jsonlite::read_json(args[[3L]])$execution, requested)
      expect_identical(read_scoring_run(store)$mode, "bulk_live")
      live_test_response(store, 2L, NULL, NULL, "unsupported_capability")
    }
  )
  store <- file.path(root, "bulk")
  error <- expect_error(score_responses(spec, store), class = "rubricllm_backend_command_error")
  expect_identical(error$category, "unsupported_capability")
  expect_identical(error$run$mode, "bulk_live")
  expect_identical(error$run, read_scoring_run(store))
  expect_identical(calls, 1L)
})

test_that("partial, rejected, interrupted, and ambiguous runs retain distinct handles", {
  root <- withr::local_tempdir()
  handler <- NULL
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) handler(args[[5L]])
  )
  score <- function(name) score_responses(live_test_spec(), file.path(root, name))
  handler <- function(store) live_test_response(store, 3L, run_status = "partial",
                                                category = "partial_completion")
  partial <- score("partial")
  expect_s3_class(partial, "rubricllm_partial_run")
  expect_identical(partial$counts$unsuccessful_results, 1L)
  expect_identical(partial, read_scoring_run(partial$store))

  handler <- function(store) live_test_response(store, 2L, NULL, NULL, "validation")
  rejected <- expect_error(score("rejected"), class = "rubricllm_backend_command_error")
  expect_identical(rejected$category, "validation")
  expect_null(rejected$run$run_id)
  expect_null(rejected$run$counts)
  expect_identical(rejected$run, read_scoring_run(rejected$run$store))
  expect_false(grepl("private synthetic", conditionMessage(rejected)))

  handler <- function(store) live_test_response(store, 1L, run_status = "failed", category = "execution")
  failure <- expect_error(score("failed"), class = "rubricllm_backend_command_error")
  expect_identical(failure$run$run_id, "007")
  expect_identical(failure$run$outcome, "failed")
  expect_identical(failure$run, read_scoring_run(failure$run$store))

  handler <- function(store) live_test_response(store, 130L, run_status = "running", category = "interrupted")
  stopped <- expect_error(score("stopped"), class = "rubricllm_scoring_interrupted")
  expect_identical(stopped$run$run_status, "running")
  expect_identical(stopped$run, read_scoring_run(stopped$run$store))

  handler <- function(store) {
    backend_process_error("The JudgmentLLM process timed out.", "rubricllm_backend_timeout")
  }
  timeout <- expect_error(score("timeout"), class = "rubricllm_backend_timeout")
  expect_identical(timeout$run$outcome, "unknown")
  expect_identical(timeout$run, read_scoring_run(timeout$run$store))

  handler <- function(store) live_test_response(paste0(store, "-wrong"))
  protocol <- expect_error(score("protocol"), class = "rubricllm_backend_protocol_error")
  expect_identical(protocol$run$outcome, "unknown")
  expect_identical(protocol$run, read_scoring_run(protocol$run$store))
  writeLines('{"schema_version":1}', file.path(protocol$run$store, "run-handle.json"))
  expect_error(read_scoring_run(protocol$run$store), class = "rubricllm_run_storage_error")
})

test_that("live scoring scopes the explicit key and shields its output on failure and interruption", {
  root <- withr::local_tempdir()
  withr::local_envvar(GOOGLE_API_KEY = "synthetic-parent-higher",
                      GEMINI_API_KEY = "synthetic-parent-alias",
                      OPENAI_API_KEY = "synthetic-unrelated")
  checked <- 0L
  key <- "synthetic-explicit-live-key"
  interrupt <- FALSE
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      checked <<- checked + 1L
      expect_true(identical(env[["GOOGLE_API_KEY"]], key))
      expect_false(any(c("GEMINI_API_KEY", "OPENAI_API_KEY") %in% names(env)))
      expect_false(any(grepl(key, args, fixed = TRUE)))
      expect_false(any(grepl(key, readLines(args[[3L]]), fixed = TRUE)))
      if (interrupt) signalCondition(structure(list(), class = c("interrupt", "condition")))
      list(status = 1L, stdout = "", stderr = key)
    }
  )
  spec <- live_test_spec("gemini", "decisions")
  error <- expect_error(score_responses(spec, file.path(root, "error"), api_key = key),
                        class = "rubricllm_backend_output_invalid")
  interrupt <- TRUE
  stopped <- tryCatch(score_responses(spec, file.path(root, "interrupted"), api_key = key),
                      interrupt = identity)
  expect_s3_class(stopped, "rubricllm_scoring_interrupted")
  expect_identical(checked, 2L)
  for (condition in list(error, stopped)) {
    run <- read_scoring_run(condition$run$store)
    expect_identical(run$outcome, "unknown")
    expect_false(any(grepl(key, capture.output(str(condition)), fixed = TRUE)))
    expect_false(any(grepl(key, readLines(file.path(run$store, "run-handle.json")), fixed = TRUE)))
  }
  expect_identical(Sys.getenv("GOOGLE_API_KEY"), "synthetic-parent-higher")
  expect_identical(Sys.getenv("GEMINI_API_KEY"), "synthetic-parent-alias")
})
