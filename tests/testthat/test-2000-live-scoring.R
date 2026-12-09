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

grouped_test_process <- function(response, exit = 0L) {
  list(stdout = jsonlite::toJSON(response, auto_unbox = TRUE, null = "null"),
       stderr = "", status = exit)
}

grouped_test_launch <- function(spec, store) {
  score_responses(spec, store, timeout = 30, recovery_safe = TRUE)
}

grouped_test_rejection <- function(run, command, category) {
  grouped_test_process(list(schema_version = 1L, command = command, status = "error",
    run_id = run$run_id, run_status = NULL, artifacts = structure(list(), names = character()),
    data = structure(list(), names = character()),
    error = list(category = category, message = "synthetic rejection", retryable = FALSE)), 2L)
}

grouped_test_binding <- function(run, command, identity = "opaque-original", seal = strrep("a", 64L)) {
  data <- if (command == "runs prepare-identity") {
    list(preparation_identity_version = 1L, preparation_identity = identity)
  } else {
    list(preparation_proof_version = 1L, preparation_identity = identity, source_manifest_sha256 = seal)
  }
  grouped_test_process(list(schema_version = 1L, command = command, status = "ok",
    run_id = run$run_id, run_status = NULL, artifacts = list(store = run$store), data = data, error = NULL))
}

grouped_test_status <- function(run, command, seal, partial = FALSE) {
  exit <- if (partial) 3L else 0L
  response <- live_test_response(run$store, exit = exit, run_id = run$run_id,
    run_status = if (partial) "partial" else "completed",
    category = if (partial) "partial_completion")
  response <- jsonlite::parse_json(response$stdout)
  response$command <- command
  response$data$planned_requests <- 2L
  response$data$results <- 2L
  response$data$executor_active <- FALSE
  response$data$recovery_required <- partial
  response$data$submission_certainty <- list(not_started = 0L, not_submitted = 0L, unknown = 0L, accepted = 1L)
  response$data$preparation <- list(preparation_version = 1L, source_manifest_sha256 = seal)
  if (partial) {
    response$data$results <- 1L
    response$data$failed_tasks <- 0L
    response$data$pending_tasks <- 1L
    response$data$unsuccessful_results <- 0L
    response$data$submission_certainty$unknown <- 1L
    response$data$unresolved_submissions <- 1L
  }
  if (command == "runs prepare") {
    response$run_status <- "submitted"
    response$data$results <- 0L
    response$data$submission_certainty$accepted <- 0L
    response$data$decisions <- list(known_invocations = 0L)
  }
  grouped_test_process(response, exit)
}

test_that("managed bulk-live stages grouping and limits and preserves a rejected mode", {
  root <- withr::local_tempdir()
  spec <- live_test_spec("openai", "decisions", "bulk_live")
  spec$execution <- execution_spec(
    mode = "bulk_live", concurrency = 2L,
    bulk_limits = list(tokens_per_minute = 1000L),
    request_grouping = list(mode = "auto", max_questions_per_request = 2L)
  )
  requested <- jsonlite::parse_json(scoring_json(spec))$execution
  calls <- character()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) stop("Unexpected bound lifecycle lookup"),
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, args[[1L]])
      store <- args[[5L]]
      saved <- read_scoring_run(store)
      expect_null(saved$run_id)
      expect_identical(args, c("run", "--config", file.path(store, "scoring.json"), "--store", store, "--json"))
      expect_identical(jsonlite::read_json(args[[3L]])$execution, requested)
      expect_identical(saved$mode, "bulk_live")
      live_test_response(store, exit = 2L, run_id = NULL, run_status = NULL,
                         category = "unsupported_capability")
    }
  )
  store <- file.path(root, "bulk")
  error <- expect_error(score_responses(spec, store), class = "rubricllm_backend_command_error")
  expect_identical(error$category, "unsupported_capability")
  expect_identical(error$run$mode, "bulk_live")
  expect_identical(error$run, read_scoring_run(store))
  expect_identical(calls, "run")
})

test_that("grouped preparation proof governs recovery after a lost reply", {
  store <- file.path(withr::local_tempdir(), "original")
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 9L))
  seal <- strrep("a", 64L)
  proof <- "missing"
  publication <- "fail"
  sync_proof <- TRUE
  commands <- character()
  winner <- raw()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(run, files) {
      if ("preparation-proof.json" %in% files && !sync_proof) {
        grouped_receipt_storage_error("Synthetic receipt sync failure.", run)
      }
    },
    link_grouped_decisions_proof = function(from, to) {
      if (publication == "fail") return(FALSE)
      competing <- jsonlite::read_json(from)
      if (publication == "conflict") competing$source_manifest_sha256 <- strrep("b", 64L)
      # Publish between staging and the original session's atomic link.
      rival <- tempfile(tmpdir = dirname(to))
      on.exit(unlink(rival))
      writeLines(jsonlite::toJSON(competing, auto_unbox = TRUE), rival)
      expect_true(file.link(rival, to))
      winner <<- readBin(to, "raw", n = file.size(to))
      suppressWarnings(file.link(from, to))
    },
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      command <- paste(args[1:2], collapse = " ")
      commands <<- c(commands, command)
      saved <- read_scoring_run(store)
      expect_identical(saved$run_id, args[[4L]])
      switch(command,
        "runs prepare-identity" = {
          expect_null(saved$preparation_identity)
          grouped_test_binding(saved, command)
        },
        "runs prepare" = {
          expect_identical(saved$preparation_identity, "opaque-original")
          expect_null(saved$source_manifest_sha256)
          backend_process_error("Lost prepare reply.", "rubricllm_backend_timeout")
        },
        "runs preparation-proof" = {
          expect_identical(args[7:8], c("--preparation-identity", "opaque-original"))
          switch(proof,
            missing = grouped_test_rejection(saved, command, "not_found"),
            ambiguous = grouped_test_binding(saved, command, identity = "other"),
            conflict = grouped_test_binding(saved, command, seal = strrep("b", 64L)),
            grouped_test_binding(saved, command))
        },
        "runs status" = grouped_test_status(saved, command, seal),
        "runs start" = {
          expect_identical(saved$source_manifest_sha256, seal)
          expect_identical(args[7:8], c("--preparation-seal", seal))
          grouped_test_status(saved, command, seal, partial = TRUE)
        },
        stop("Unexpected command")
      )
    }
  )
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_backend_timeout")
  expect_identical(read_scoring_run(store)$outcome, "unknown")
  expect_error(resume_scoring(store), class = "rubricllm_run_identity_error")
  proof <- "ambiguous"
  expect_error(scoring_status(store), class = "rubricllm_run_identity_error")
  expect_identical(commands, c("runs prepare-identity", "runs prepare", rep("runs preparation-proof", 2L)))
  proof <- "match"
  path <- file.path(store, "preparation-proof.json")
  sync_proof <- FALSE
  verified <- scoring_status(store)
  expect_identical(verified$data$preparation$source_manifest_sha256, seal)
  expect_false(file.exists(path))
  expect_identical(tail(commands, 2L), c("runs preparation-proof", "runs status"))
  expect_error(resume_scoring(store), class = "rubricllm_run_storage_error")
  expect_false(file.exists(path))
  publication <- "conflict"
  expect_error(resume_scoring(store), class = "rubricllm_run_identity_error")
  expect_error(scoring_status(store), class = "rubricllm_run_identity_error")
  expect_identical(readBin(path, "raw", n = file.size(path)), winner)
  expect_false("runs start" %in% commands)
  unlink(path)
  publication <- "match"
  expect_error(resume_scoring(store), class = "rubricllm_run_storage_error")
  expect_identical(scoring_status(store)$data$preparation$source_manifest_sha256, seal)
  expect_false("runs start" %in% commands)
  expect_identical(readBin(path, "raw", n = file.size(path)), winner)
  previous <- commands
  expect_error(score_responses(spec, store), "new run directory")
  expect_identical(commands, previous)
  sync_proof <- TRUE
  recovered <- resume_scoring(store, allow_completed = FALSE, use_frozen_snapshot = FALSE)
  expect_identical(recovered$status, "partial")
  expect_identical(recovered$data$submission_certainty$unknown, 1L)
  expect_identical(read_scoring_run(store)$source_manifest_sha256, seal)
  expect_identical(tail(commands, 3L), c("runs preparation-proof", "runs status", "runs start"))
  proof <- "conflict"
  expect_error(resume_scoring(store), class = "rubricllm_run_identity_error")
  expect_identical(tail(commands, 2L), c("runs start", "runs preparation-proof"))
})

test_that("the recovery-safe first call requires publication and retains a partial outcome", {
  root <- withr::local_tempdir()
  spec <- live_test_spec()
  spec$execution <- execution_spec("bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  seal <- strrep("a", 64L)
  commands <- character()
  publish <- FALSE
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(...) NULL,
    link_grouped_decisions_proof = function(from, to) publish && file.link(from, to),
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      command <- paste(args[1:2], collapse = " ")
      commands <<- c(commands, command)
      saved <- read_scoring_run(args[[6L]])
      switch(command,
        "runs prepare-identity" = grouped_test_binding(saved, command),
        "runs prepare" = grouped_test_status(saved, command, seal),
        "runs preparation-proof" = grouped_test_binding(saved, command),
        "runs start" = {
          expect_identical(saved$source_manifest_sha256, seal)
          expect_identical(args[7:8], c("--preparation-seal", seal))
          grouped_test_status(saved, command, seal, partial = TRUE)
        },
        stop("Unexpected command")
      )
    }
  )
  store <- file.path(root, "original")
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_run_storage_error")
  expect_identical(commands, c("runs prepare-identity", "runs prepare", "runs preparation-proof"))
  expect_identical(read_scoring_run(store)$outcome, "unknown")
  publish <- TRUE
  partial <- grouped_test_launch(spec, file.path(root, "another"))
  expect_s3_class(partial, "rubricllm_partial_run")
  expect_identical(partial, read_scoring_run(partial$store))
  expect_identical(partial$counts$unresolved_submissions, 1L)
  expect_identical(commands[4:7], c("runs prepare-identity", "runs prepare", "runs preparation-proof", "runs start"))
})

test_that("the recovery-safe opt-in rejects unsupported requests before backend lookup", {
  store <- file.path(withr::local_tempdir(), "store")
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend lookup"))
  spec <- live_test_spec()
  for (value in list(NA, NULL, 1, "TRUE")) {
    expect_error(score_responses(spec, store, recovery_safe = value), "`recovery_safe` must be TRUE or FALSE")
  }
  for (grouping in list(NULL, list(mode = "single"))) {
    spec$execution <- if (is.null(grouping)) execution_spec("live") else {
      execution_spec("live", request_grouping = grouping)
    }
    error <- expect_error(grouped_test_launch(spec, store), "requires explicit V4 auto grouping")
    expect_identical(error$category, "unsupported_capability")
  }
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  expect_error(score_responses(spec, store, mock_fixture = "fixture.json", recovery_safe = TRUE),
               "Omit api_key and mock_fixture")
  expect_error(score_responses(spec, store, api_key = "synthetic-key", recovery_safe = TRUE),
               "Omit api_key and mock_fixture")
  spec$provider <- "gemini"
  spec$endpoint <- "models.generate_content"
  expect_error(grouped_test_launch(spec, store), "requires explicit V4 auto grouping")
  expect_false(dir.exists(store))
})

test_that("an explicit single-question baseline uses the original wire mode", {
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "single", max_questions_per_request = 1L))
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[[1L]], "run")
      grouping <- jsonlite::read_json(args[[3L]])$execution$request_grouping
      expect_identical(grouping, list(mode = "single", max_questions_per_request = 1L))
      live_test_response(args[[5L]])
    }
  )
  run <- score_responses(spec, file.path(withr::local_tempdir(), "single"))
  expect_identical(run$schema_version, 1L)
  expect_identical(run$outcome, "completed")
})

test_that("public auto grouping forwards custom mock fixtures in both live modes", {
  root <- withr::local_tempdir()
  fixture <- file.path(root, "fixture.json")
  writeLines("{}", fixture)
  fixture <- normalizePath(fixture, winslash = "/", mustWork = TRUE)
  local_mocked_bindings(
    grouped_receipt_helper = function(...) stop("Unexpected bound lifecycle lookup"),
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[[1L]], "run")
      expect_identical(args[6:7], c("--mock-fixture", fixture))
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire$execution$mode, mode)
      expect_identical(wire$execution$request_grouping, grouping)
      live_test_response(args[[5L]])
    }
  )
  grouping <- list(mode = "auto", max_questions_per_request = 2L)
  for (mode in c("live", "bulk_live")) {
    spec <- live_test_spec()
    spec$execution <- execution_spec(mode, request_grouping = grouping)
    run <- score_responses(spec, file.path(root, mode), mock_fixture = fixture)
    expect_identical(run$schema_version, 1L)
  }
})

test_that("bound auto grouping with a cap of one requires the original preparation identity", {
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 1L))
  launches <- character()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      launches <<- c(launches, paste(args[1:2], collapse = " "))
      backend_process_error("Lost identity reply.", "rubricllm_backend_timeout")
    }
  )
  store <- file.path(withr::local_tempdir(), "auto")
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_backend_timeout")
  expect_null(read_scoring_run(store)$preparation_identity)
  expect_error(resume_scoring(store), class = "rubricllm_run_identity_error")
  expect_identical(launches, "runs prepare-identity")
})

test_that("grouped preparation never launches if the identity cannot be synchronized", {
  spec <- live_test_spec()
  spec$execution <- execution_spec("bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  store <- file.path(withr::local_tempdir(), "grouped")
  launches <- character()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(run, files) {
      expect_identical(files, c("scoring.json", "run-handle.json"))
      expect_identical(read_scoring_run(store)$preparation_identity, "opaque-original")
      grouped_receipt_storage_error("Synthetic receipt sync failure.", run)
    },
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      command <- paste(args[1:2], collapse = " ")
      launches <<- c(launches, command)
      grouped_test_binding(read_scoring_run(store), command)
    }
  )
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_run_storage_error")
  expect_identical(launches, "runs prepare-identity")
})

test_that("grouped scoring fails closed without a receipt sync helper", {
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  store <- file.path(withr::local_tempdir(), "grouped")
  local_mocked_bindings(
    backend_exec_helper = function() NULL,
    rubricllm_backend = function(...) stop("Unexpected backend lookup")
  )
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_run_storage_error")
  expect_false(dir.exists(store))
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
