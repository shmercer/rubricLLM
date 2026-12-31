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

scoring_test_id <- "0123456789ab4def8123456789abcdef"

grouped_test_process <- function(response, exit = 0L) {
  list(stdout = jsonlite::toJSON(response, auto_unbox = TRUE, null = "null"),
       stderr = "", status = exit)
}

scoring_test_receipt <- function(exit = 0L, id = scoring_test_id, mode = "live",
                                 status = "completed", category = NULL) {
  previous <- live_test_response("unused", exit, id, status, category)
  receipt <- jsonlite::parse_json(previous$stdout)
  receipt$artifacts <- setNames(list(), character())
  receipt$data <- list(schema_version = 1L, mode = mode,
                       task_kind = if (!is.null(status)) "rubric",
                       counts = if (!is.null(status)) receipt$data[live_count_fields])
  if (!is.null(category)) receipt$error$message <- scoring_receipt_error_message
  grouped_test_process(receipt, exit)
}

test_that("live scoring stages the original typed config and dispatches exactly one run", {
  local_direct_scoring_fixture()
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
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(executable, managed = FALSE, deadline = NULL) {
      expect_identical(executable, "fixture")
      checked <<- checked + 1L
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env, timeout, deadline) {
      runs <<- runs + 1L
      store <- args[[5L]]
      expect_identical(executable, "fixture")
      expect_identical(args, c("run", "--config", file.path(store, "scoring.json"), "--store", store,
                              "--mock-fixture", fixture_path, "--json", "--scoring-receipt"))
      expect_gt(timeout, 0)
      expect_lte(timeout, 42)
      expect_lte(scoring_remaining_time(deadline), timeout)
      expect_false("OPENAI_API_KEY" %in% names(env))
      expect_identical(read_scoring_run(store)$outcome, "unknown")
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire, expected)
      scoring_test_receipt()
    }
  )
  run <- score_responses(spec, "new store", backend = list(executable = "fixture"),
                         timeout = 42, mock_fixture = "inputs/mock fixture.json")
  expect_identical(checked, 1L)
  expect_identical(runs, 1L)
  expect_s3_class(run, "rubricllm_run")
  expect_identical(run$run_id, scoring_test_id)
  expect_identical(run$outcome, "completed")
  expect_identical(run$counts$successful_results, 2L)
  expect_identical(run, read_scoring_run("new store"))
  expect_identical(scoring_json(spec), original)
  expect_message(reopened <- score_responses(spec, "new store", backend = "fixture",
    timeout = 42, mock_fixture = "inputs/mock fixture.json"), "original scoring run already exists")
  expect_identical(reopened, run)
  edited <- spec
  edited$input$path <- "inputs/replacement.jsonl"
  expect_error(score_responses(edited, "new store", backend = "fixture"), "run directory is occupied")
  expect_identical(checked, 1L)
  expect_identical(runs, 1L)
  expect_identical(run, read_scoring_run("new store"))

  # Earlier handles used the lifecycle ID grammar and the same saved layout.
  historical <- run
  historical$run_id <- "007"
  jsonlite::write_json(unclass(historical), file.path(run$store, "run-handle.json"),
                       auto_unbox = TRUE, null = "null")
  expect_identical(read_scoring_run(run$store), historical)
})

test_that("modes, malformed keys, and mock controls are rejected before dispatch", {
  root <- withr::local_tempdir()
  store <- file.path(root, "store")
  local_mocked_bindings(discover_scoring_backend = function(...) stop("Unexpected backend lookup"))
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
  local_direct_scoring_fixture()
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
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, args[[1L]])
      store <- args[[5L]]
      saved <- read_scoring_run(store)
      expect_null(saved$run_id)
      expect_identical(args, c("run", "--config", file.path(store, "scoring.json"), "--store", store,
                              "--json", "--scoring-receipt"))
      expect_identical(jsonlite::read_json(args[[3L]])$execution, requested)
      expect_identical(saved$mode, "bulk_live")
      scoring_test_receipt(exit = 2L, id = NULL, status = NULL, mode = "bulk_live",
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
  local_direct_scoring_fixture()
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
    installed_backend_identity = function(...) NULL,
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(run, files, deadline = NULL) {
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
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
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
  expect_identical(commands, c("runs prepare-identity", "runs prepare"))
  proof <- "match"
  path <- file.path(store, "preparation-proof.json")
  sync_proof <- FALSE
  expect_error(scoring_status(store), class = "rubricllm_run_identity_error")
  expect_false(file.exists(path))
  # Exercise atomic publication as the original prepare caller would, with
  # that call's already verified seal. Recovery cannot publish it for us.
  saved <- read_scoring_run(store)
  expect_error(publish_grouped_decisions_proof(saved, seal), class = "rubricllm_run_storage_error")
  expect_false(file.exists(path))
  publication <- "conflict"
  expect_error(publish_grouped_decisions_proof(saved, seal), class = "rubricllm_run_identity_error")
  expect_error(scoring_status(store), class = "rubricllm_run_identity_error")
  expect_identical(readBin(path, "raw", n = file.size(path)), winner)
  expect_false("runs start" %in% commands)
  unlink(path)
  publication <- "match"
  expect_error(publish_grouped_decisions_proof(saved, seal), class = "rubricllm_run_storage_error")
  expect_identical(scoring_status(store)$data$preparation$source_manifest_sha256, seal)
  expect_false("runs start" %in% commands)
  expect_identical(readBin(path, "raw", n = file.size(path)), winner)
  previous <- commands
  expect_message(reopened <- score_responses(spec, store), "original scoring run already exists")
  expect_identical(reopened, read_scoring_run(store))
  expect_identical(reopened$outcome, "unknown")
  expect_identical(reopened$source_manifest_sha256, seal)
  expect_identical(readBin(path, "raw", n = file.size(path)), winner)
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
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  spec <- live_test_spec()
  spec$execution <- execution_spec("bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  seal <- strrep("a", 64L)
  commands <- character()
  publish <- FALSE
  local_mocked_bindings(
    installed_backend_identity = function(...) NULL,
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(...) NULL,
    link_grouped_decisions_proof = function(from, to) publish && file.link(from, to),
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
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
  local_mocked_bindings(discover_scoring_backend = function(...) stop("Unexpected backend lookup"))
  spec <- live_test_spec()
  for (value in list(NA, 1, "TRUE")) {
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

test_that("verified generative scoring defaults to one saved preparation and original start", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.jsonl", "rubric.json",
    execution = execution_spec("bulk_live", grouping = "grouped", cache_policy = "off"),
    prompt = prompt_spec(file = "prompt.txt", structured_output = "text"))
  backend <- list(executable = "fixture", version = "0.1.0a3")
  calls <- character()
  refuse <- FALSE
  now <- 40
  local_mocked_bindings(
    scoring_elapsed_time = function() now,
    discover_scoring_backend = function(executable, managed, deadline) {
      expect_identical(deadline, 50)
      now <<- 42
      backend
    },
    scoring_progress_capability = function(selected, capability, ...) {
      expect_identical(selected, backend)
      expect_identical(capability, "generative-original-live-v1")
      TRUE
    },
    stage_original_scoring = function(wire, run_dir, selected, deadline, progress, automatic_retry,
                                      project = NULL) {
      calls <<- c(calls, "prepare")
      expect_identical(automatic_retry, FALSE)
      expect_identical(selected, backend)
      expect_identical(wire$execution$mode, "bulk_live")
      expect_identical(wire$model, "gpt-6-luna")
      expect_identical(deadline, 50)
      if (refuse) stop("Unsupported saved preparation")
      now <<- 47
      list(store = run_dir)
    },
    resume_original_scoring = function(run, selected, deadline, progress) {
      calls <<- c(calls, "original start")
      expect_identical(run$store, file.path(root, "saved"))
      expect_identical(selected, backend)
      expect_identical(scoring_remaining_time(deadline), 3)
    },
    read_scoring_run = function(location, backend = NULL) {
      expect_identical(backend$executable, "fixture")
      location
    },
    run_backend_process = function(...) stop("Unexpected legacy dispatch")
  )
  expect_identical(score_responses(spec, file.path(root, "saved"), timeout = 10), file.path(root, "saved"))
  expect_identical(calls, c("prepare", "original start"))
  refuse <- TRUE
  now <- 40
  expect_error(score_responses(spec, file.path(root, "rejected"), timeout = 10), "Unsupported saved preparation")
  expect_identical(calls, c("prepare", "original start", "prepare"))
})

test_that("saved Gemini preparation stops before dispatch when staging exhausts the deadline", {
  local_direct_scoring_fixture()
  now <- 100
  stage <- stage_scoring_run
  run_dir <- file.path(withr::local_tempdir(), "run")
  spec <- scoring_spec("gemini", "models.generate_content", "fixture", "items.jsonl", "rubric.json",
    execution = execution_spec("live", cache_policy = "explicit"),
    prompt = prompt_spec(structured_output = "native",
      native_mechanism = "gemini.generate_content.response_json_schema",
      cache_breakpoints = list(list(after = "assessment"))))
  local_mocked_bindings(
    scoring_elapsed_time = function() now,
    discover_scoring_backend = function(executable, managed, deadline) {
      expect_identical(deadline, 108)
      now <<- 102
      list(executable = "fixture", version = "0.1.0a3",
           managed = list(package_payload_sha256 = strrep("a", 64L)))
    },
    backend_ordinary_capabilities = function(backend, deadline) {
      expect_identical(deadline, 108)
      now <<- 103
      c("ordinary-native-live", "gemini-explicit-cache-live")
    },
    scoring_progress_capability = function(backend, capability, deadline) {
      expect_identical(deadline, 108)
      now <<- 104
      TRUE
    },
    stage_scoring_run = function(..., deadline) {
      expect_identical(deadline, 108)
      run <- stage(..., deadline = deadline)
      now <<- 108
      run
    },
    scoring_lifecycle_call = function(...) stop("Unexpected prepare subprocess")
  )
  error <- expect_error(prepare_scoring_live(spec, run_dir, timeout = 8, progress = FALSE),
                        class = "rubricllm_backend_timeout")
  expect_identical(error$run$store, normalizePath(run_dir, winslash = "/"))
  expect_null(read_scoring_run(run_dir)$original_live$source_manifest_sha256)
})

test_that("an earlier backend or explicit opt-out preserves the generative wire and path", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.jsonl", "rubric.json",
    execution = execution_spec("live", grouping = "grouped"),
    prompt = prompt_spec(file = "prompt.txt", structured_output = "text"))
  probes <- launches <- 0L
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    scoring_progress_capability = function(...) {
      probes <<- probes + 1L
      FALSE
    },
    stage_original_scoring = function(...) stop("Unexpected saved preparation"),
    run_backend_process = function(executable, args, ...) {
      launches <<- launches + 1L
      expect_identical(args[[1L]], "run")
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire$model, "gpt-6-luna")
      expect_identical(wire$execution$mode, "live")
      expect_null(wire$execution$original_only)
      scoring_test_receipt()
    }
  )
  expect_message(score_responses(spec, file.path(root, "historical"), progress = FALSE),
                 "selected backend uses the earlier generative workflow")
  expect_identical(probes, 1L)
  expect_identical(score_responses(spec, file.path(root, "opt-out"), recovery_safe = FALSE,
                                   progress = FALSE)$outcome, "completed")
  expect_identical(probes, 1L)
  expect_identical(launches, 2L)
})

test_that("an explicit single-question baseline uses the original wire mode", {
  local_direct_scoring_fixture()
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "single", max_questions_per_request = 1L))
  local_mocked_bindings(
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[[1L]], "run")
      grouping <- jsonlite::read_json(args[[3L]])$execution$request_grouping
      expect_identical(grouping, list(mode = "single", max_questions_per_request = 1L))
      scoring_test_receipt()
    }
  )
  run <- score_responses(spec, file.path(withr::local_tempdir(), "single"))
  expect_identical(run$schema_version, 1L)
  expect_identical(run$outcome, "completed")
})

test_that("an unchecked account profile prevents an ordinary scoring claim", {
  run_dir <- file.path(withr::local_tempdir(), "unclaimed")
  local_mocked_bindings(
    scoring_project_writer = function(...) NULL,
    scoring_may_have_project_profile = function(...) TRUE
  )
  expect_error(
    scoring_claim_ordinary_stage(run_dir, backend = NULL, deadline = NULL),
    class = "rubricllm_project_storage_error"
  )
  expect_false(file.exists(run_dir))
})

test_that("independent Decisions reject a grouped-only historical build before staging", {
  store <- file.path(withr::local_tempdir(), "store")
  spec <- live_test_spec("openai", "decisions", "live")
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args, c("installed-identity", "--json"))
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, command = "installed-identity", status = "ok",
        run_id = NULL, run_status = NULL, artifacts = scoring_map(list()), error = NULL,
        data = list(installed_identity_version = 1L, package_version = "0.1.0a3",
                    package_payload_sha256 =
                      read_backend_pin("grouped_decisions_results_backend")$package_payload_sha256)
      )))
    }
  )
  spec$execution <- execution_spec("live")
  expect_error(grouped_test_launch(spec, store), "requires explicit V4 auto grouping",
               class = "rubricllm_backend_command_error")
  spec$execution <- execution_spec("live", request_grouping = list(mode = "single"))
  expect_error(grouped_test_launch(spec, store), "does not match the reviewed Decisions payload",
               class = "rubricllm_backend_command_error")
  expect_false(dir.exists(store))
})

test_that("current bound OpenAI consoles need a result-compatible build before any start", {
  local_direct_scoring_fixture()
  spec <- live_test_spec("openai", "decisions", "live")
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  store <- file.path(withr::local_tempdir(), "store")
  run <- list(schema_version = 2L, provider = "openai", endpoint = "decisions")
  backend <- list(executable = "fixture", version = "0.1.0a3")
  calls <- list()
  local_mocked_bindings(
    prepare_grouped_decisions_run = function(...) list(run = run, backend = backend),
    scoring_saved_handle = function(run, backend = NULL) run,
    scoring_lifecycle_target = function(...) list(run = run, backend = backend),
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, list(args))
      if (identical(args, c("runs", "start", "--help"))) {
        return(list(status = 0L, stdout = "Start or recover an eligible Decisions preparation"))
      }
      expect_identical(args, c("installed-identity", "--json"))
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, command = "installed-identity", status = "ok",
        run_id = NULL, run_status = NULL, artifacts = scoring_map(list()), error = NULL,
        data = list(installed_identity_version = 1L, package_version = "0.1.0a3",
                    package_payload_sha256 = strrep("a", 64L))
      )))
    }
  )
  for (progress in c(FALSE, TRUE)) {
    expect_error(score_responses(spec, store, recovery_safe = TRUE, progress = progress),
                 "does not match the reviewed", class = "rubricllm_backend_command_error")
    expect_error(resume_scoring(run, progress = progress), "does not match the reviewed",
                 class = "rubricllm_backend_command_error")
  }
  expect_identical(calls, rep(list(c("runs", "start", "--help"), c("installed-identity", "--json")), 4L))
})

test_that("both bound Jev groupings reject a historical Gemini build before staging", {
  store <- file.path(withr::local_tempdir(), "store")
  spec <- live_test_spec("typesafe", "systemone", "live")
  spec$model <- "jev-1.14.0"
  calls <- character()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "synthetic-helper",
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(args, c("installed-identity", "--json"))
      expect_false("TYPESAFE_API_KEY" %in% names(env))
      calls <<- c(calls, args[[1L]])
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, command = "installed-identity", status = "ok",
        run_id = NULL, run_status = NULL, artifacts = scoring_map(list()), error = NULL,
        data = list(installed_identity_version = 1L, package_version = "0.1.0a3",
                    package_payload_sha256 = read_backend_pin("gemini_decisions_results_backend")$package_payload_sha256)
      )))
    }
  )
  for (grouping in list(list(mode = "auto", max_questions_per_request = 2L), list(mode = "single"))) {
    spec$execution <- execution_spec("live", request_grouping = grouping)
    expect_error(grouped_test_launch(spec, store), "does not match the reviewed Decisions payload",
                 class = "rubricllm_backend_command_error")
    expect_false(dir.exists(store))
  }
  expect_true(all(calls == "installed-identity"))
})

test_that("public auto grouping forwards custom mock fixtures in both live modes", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  fixture <- file.path(root, "fixture.json")
  writeLines("{}", fixture)
  fixture <- normalizePath(fixture, winslash = "/", mustWork = TRUE)
  local_mocked_bindings(
    grouped_receipt_helper = function(...) stop("Unexpected bound lifecycle lookup"),
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[[1L]], "run")
      expect_identical(args[6:7], c("--mock-fixture", fixture))
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire$execution$mode, mode)
      expect_identical(wire$execution$request_grouping, grouping)
      scoring_test_receipt(mode = mode)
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
  local_direct_scoring_fixture()
  spec <- live_test_spec()
  spec$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 1L))
  launches <- character()
  local_mocked_bindings(
    installed_backend_identity = function(...) NULL,
    grouped_receipt_helper = function(...) "synthetic-helper",
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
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
  local_direct_scoring_fixture()
  spec <- live_test_spec()
  spec$execution <- execution_spec("bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  store <- file.path(withr::local_tempdir(), "grouped")
  launches <- character()
  local_mocked_bindings(
    installed_backend_identity = function(...) NULL,
    grouped_receipt_helper = function(...) "synthetic-helper",
    sync_grouped_receipts = function(run, files, deadline = NULL) {
      expect_identical(files, c("scoring.json", "run-handle.json"))
      expect_identical(read_scoring_run(store)$preparation_identity, "opaque-original")
      grouped_receipt_storage_error("Synthetic receipt sync failure.", run)
    },
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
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
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    installed_backend_identity = function(...) NULL,
    run_backend_process = function(...) stop("Unexpected scoring operation")
  )
  expect_error(grouped_test_launch(spec, store), class = "rubricllm_run_storage_error")
  expect_false(dir.exists(store))
})

test_that("partial, rejected, interrupted, and ambiguous runs retain distinct handles", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  handler <- NULL
  local_mocked_bindings(
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) handler(args[[5L]])
  )
  score <- function(name) score_responses(live_test_spec(), file.path(root, name))
  handler <- function(store) scoring_test_receipt(3L, status = "partial", category = "partial_completion")
  partial <- score("partial")
  expect_s3_class(partial, "rubricllm_partial_run")
  expect_identical(partial$counts$unsuccessful_results, 1L)
  expect_identical(partial, read_scoring_run(partial$store))

  handler <- function(store) scoring_test_receipt(2L, id = NULL, mode = NULL, status = NULL,
                                                 category = "validation")
  rejected <- expect_error(score("rejected"), class = "rubricllm_backend_command_error")
  expect_identical(rejected$category, "validation")
  expect_null(rejected$run$run_id)
  expect_null(rejected$run$counts)
  expect_identical(rejected$run, read_scoring_run(rejected$run$store))
  expect_false(grepl("private synthetic", conditionMessage(rejected)))

  handler <- function(store) scoring_test_receipt(1L, status = NULL, category = "execution")
  failure <- expect_error(score("failed"), class = "rubricllm_backend_command_error")
  expect_identical(failure$run$run_id, scoring_test_id)
  expect_identical(failure$run$outcome, "failed")
  expect_identical(failure$run, read_scoring_run(failure$run$store))

  handler <- function(store) scoring_test_receipt(130L, status = NULL, category = "interrupted")
  stopped <- expect_error(score("stopped"), class = "rubricllm_scoring_interrupted")
  expect_null(stopped$run$run_status)
  expect_identical(stopped$run$run_id, scoring_test_id)
  expect_identical(stopped$run, read_scoring_run(stopped$run$store))

  handler <- function(store) {
    backend_process_error("The JudgmentLLM process timed out.", "rubricllm_backend_timeout")
  }
  timeout <- expect_error(score("timeout"), class = "rubricllm_backend_timeout")
  expect_identical(timeout$run$outcome, "unknown")
  expect_identical(timeout$run, read_scoring_run(timeout$run$store))

  handler <- function(store) live_test_response(store)
  protocol <- expect_error(score("protocol"), class = "rubricllm_backend_protocol_error")
  expect_identical(protocol$run$outcome, "unknown")
  expect_identical(protocol$run, read_scoring_run(protocol$run$store))
  writeLines('{"schema_version":1}', file.path(protocol$run$store, "run-handle.json"))
  expect_error(read_scoring_run(protocol$run$store), class = "rubricllm_run_storage_error")
})

test_that("live scoring scopes the explicit key and shields its output on failure and interruption", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  withr::local_envvar(GOOGLE_API_KEY = "synthetic-parent-higher",
                      GEMINI_API_KEY = "synthetic-parent-alias",
                      OPENAI_API_KEY = "synthetic-unrelated")
  checked <- 0L
  key <- "synthetic-explicit-live-key"
  interrupt <- FALSE
  local_mocked_bindings(
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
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

test_that("scoring receipt v1 rejects open, malformed and inconsistent control data", {
  good <- scoring_test_receipt()
  receipt <- jsonlite::parse_json(good$stdout)
  modify <- function(path, value) {
    # `[<-` preserves explicit JSON nulls in negative cases.
    replacement <- receipt
    replacement[path] <- list(value)
    grouped_test_process(replacement)
  }
  set_data <- function(field, value) modify("data", c(receipt$data[setdiff(names(receipt$data), field)],
                                                      setNames(list(value), field)))
  set_count <- function(field, value) set_data("counts", c(
    receipt$data$counts[setdiff(names(receipt$data$counts), field)], setNames(list(value), field)))
  raw <- function(text) list(status = 0L, stdout = text, stderr = "")
  invalid <- list(
    raw("{}"), raw(paste0(good$stdout, good$stdout)),
    raw(sub('"command":', '"command":"run","command":', good$stdout, fixed = TRUE)),
    raw(sub('"planned_tasks":2', '"planned_tasks":2.00000000000000001', good$stdout, fixed = TRUE)),
    modify("schema_version", 2L), modify("run_id", "007"), modify("run_status", "running"),
    modify("artifacts", list()), modify("artifacts", list(store = "/tmp/other")),
    modify("error", list(category = "internal")), modify("surprise", "value"),
    set_data("schema_version", 2L), set_data("mode", "bulk_live"), set_data("task_kind", "pairwise"),
    set_data("model", "untrusted"), set_count("pending_tasks", NULL), set_count("attempts", TRUE),
    set_count("attempts", -1L), set_count("attempts", 2^53), set_count("unresolved_submissions", 3L),
    set_count("successful_results", 5L), set_count("planned_tasks", 3L), set_count("attempts", 0L),
    scoring_test_receipt(2L, status = NULL, category = "execution"))
  for (process in invalid) expect_null(read_scoring_receipt(process, "live"))
  expect_identical(read_scoring_receipt(good, "live"), receipt)

  counts <- receipt$data$counts
  counts[c("planned_tasks", "pending_tasks")] <- list(NULL, NULL)
  expect_true(scoring_receipt_counts(counts))
  counts$planned_tasks <- 2^53 - 1
  counts$pending_tasks <- 2^53 - 3
  counts$attempts <- 1L
  counts$successful_results <- 2^53 - 1
  expect_true(scoring_receipt_counts(counts))
  counts$unsuccessful_results <- 1L
  expect_false(scoring_receipt_counts(counts))
})

test_that("only validated receipt tokens can match a selected credential", {
  local_direct_scoring_fixture()
  root <- withr::local_tempdir()
  spec <- live_test_spec("gemini", "decisions")
  reply <- scoring_test_receipt(3L, status = "partial", category = "partial_completion")
  withr::local_envvar(GOOGLE_API_KEY = "partial", GEMINI_API_KEY = "synthetic-receipt-alias",
                      OPENAI_API_KEY = "synthetic-unrelated-key")
  local_mocked_bindings(
    common_study_backend = function(...) FALSE,
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(env[["GOOGLE_API_KEY"]], "partial")
      expect_identical(env[["GEMINI_API_KEY"]], "synthetic-receipt-alias")
      expect_false("OPENAI_API_KEY" %in% names(env))
      reply
    }
  )
  good <- score_responses(spec, file.path(root, "one"), recovery_safe = FALSE)
  expect_identical(good$outcome, "partial")
  expect_identical(good$run_id, scoring_test_id)
  expect_identical(good, read_scoring_run(good$store))

  reply$stderr <- '{"event":"diagnostic","message":"synthetic-receipt-alias"}'
  error <- expect_error(score_responses(spec, file.path(root, "two"), recovery_safe = FALSE),
                        class = "rubricllm_backend_output_invalid")
  expect_identical(error$run$outcome, "unknown")
  expect_false(grepl("synthetic-receipt-alias", paste(capture.output(str(error)), collapse = "")))
  reply$stderr <- ""
  reply$stdout <- sub('"command":"run"', '"command":"run","extra":"partial"', reply$stdout, fixed = TRUE)
  expect_error(score_responses(spec, file.path(root, "three"), recovery_safe = FALSE),
               class = "rubricllm_backend_output_invalid")

  reply <- scoring_test_receipt()
  error <- expect_error(live_run_outcome(reply, good, keys = scoring_test_id),
                        class = "rubricllm_backend_output_invalid")
  expect_false(grepl(scoring_test_id, conditionMessage(error), fixed = TRUE))
})

test_that("discovered managed scoring can recover its exact detached publication", {
  executable <- Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE")
  skip_if(!nzchar(executable), "Use the exact installed managed console.")
  withr::local_options(list(rubricllm.backend = NULL))
  withr::local_envvar(c(RUBRICLLM_BACKEND = NA))
  withr::local_path(dirname(executable))
  producer <- rubricllm_backend(managed = TRUE)$managed
  # The mock uses a standalone managed store under a private test parent.
  project <- tempfile(tmpdir = path.expand("~"))
  stopifnot(dir.create(project, mode = "0700"))
  withr::defer(unlink(project, recursive = TRUE))
  input <- file.path(project, "items.csv")
  write.csv(data.frame(item_id = "001", text = "The path stayed dry."), input, row.names = FALSE)
  rubric <- rubric_spec("water", "Water observations", list(
    rubric_trait("claim", "Claim", "State an explanation.", c(Absent = 0, Present = 4))
  ))
  spec <- scoring_spec("mock", "synthetic", "offline-live",
    input = list(path = input, format = "csv"), rubric = rubric, schema_version = 4L,
    execution = execution_spec("live",
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  run <- score_responses(spec, file.path(project, "run"), recovery_safe = TRUE)
  expect_identical(run$outcome, "completed")
  expect_identical(run$managed_backend_payload_sha256, producer$package_payload_sha256)
  destination <- file.path(project, "detached")
  process <- run_backend_process
  lose_reply <- TRUE
  original_digest <- NULL
  recoveries <- logical()
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    result <- process(executable, args, ...)
    if (identical(head(args, 2L), c("results", "publish-decisions"))) {
      recoveries <<- c(recoveries, "--recover" %in% args)
      if (lose_reply) {
        original_digest <<- jsonlite::parse_json(result$stdout)$data$handoff_sha256
        backend_process_error("Lost publication reply.", "rubricllm_backend_timeout")
      }
    }
    result
  })
  expect_error(publish_scoring_results(run, destination = destination),
               class = "rubricllm_backend_timeout")
  lose_reply <- FALSE
  digest <- publish_scoring_results(run, destination = destination, recover = TRUE, save_reference = TRUE)
  expect_identical(scoring_results(run)$handoff_sha256, digest)
  expect_identical(digest, original_digest)
  expect_identical(recoveries, c(FALSE, TRUE))
  missing <- file.path(project, "missing")
  unbound <- expect_error(publish_scoring_results(run, destination = missing, recover = TRUE),
                          class = "rubricllm_backend_command_error")
  expect_identical(unbound$category, "not_found")
  expect_identical(unbound$exit_status, 2L)
  expect_identical(recoveries, c(FALSE, TRUE, TRUE))
  expect_false(file.exists(missing))
  if (.Platform$OS.type == "unix") {
    shared <- file.path(project, "shared-export")
    expect_true(dir.create(shared))
    expect_true(Sys.chmod(shared, "0775", use_umask = FALSE))
    refused <- expect_error(publish_scoring_results(run, destination = shared),
                            class = "rubricllm_backend_command_error")
    expect_identical(refused$category, "validation")
    expect_match(conditionMessage(refused), "Keep the original run and receipt", fixed = TRUE)
    expect_equal(as.integer(file.info(shared)$mode), as.integer(as.octmode("0775")))
    expect_length(list.files(shared, all.files = TRUE, no.. = TRUE), 0L)
  }
  blocked <- file.path(project, "blocked")
  dir.create(blocked, mode = "0700")
  writeLines("earlier receipt", file.path(blocked, "handoff.json"))
  failure <- expect_error(publish_scoring_results(run, destination = blocked),
                          class = "rubricllm_backend_command_error")
  expect_match(failure$cut_id, "^[a-f0-9]{64}$")
  expect_identical(failure$destination, blocked)
  recovered_dir <- file.path(project, "recovered")
  regenerated <- publish_scoring_results(run, destination = recovered_dir, cut_id = failure$cut_id)
  expect_identical(scoring_results(run, regenerated, destination = recovered_dir)$results,
                   scoring_results(run)$results)
  expect_identical(scoring_results(run, regenerated, destination = recovered_dir)$usage,
                   scoring_results(run)$usage)
  expect_identical(readLines(file.path(blocked, "handoff.json")), "earlier receipt")

  fault_console <- Sys.getenv("PACKAGE_G_PUBLICATION_FAILURE_CONSOLE")
  if (nzchar(fault_console)) {
    shortage <- file.path(project, "storage-shortage")
    error <- expect_error(publish_scoring_results(run, backend = fault_console, destination = shortage),
                          class = "rubricllm_backend_command_error")
    expect_identical(error$run$run_id, run$run_id)
    expect_identical(error$run$store, run$store)
    expect_identical(error$destination, shortage)
    expect_match(error$cut_id, "^[a-f0-9]{64}$")
    expect_identical(error$exit_status, 1L)
    expect_identical(error$storage_failure$cut_id, error$cut_id)
    expect_identical(error$storage_failure$phase, "publishing a managed Decisions cut")
    expect_identical(error$storage_failure$location, shortage)
    expect_match(conditionMessage(error), error$cut_id, fixed = TRUE)
    expect_false(file.exists(file.path(shortage, "handoff.json")))
    restored <- publish_scoring_results(run, destination = error$destination, cut_id = error$cut_id)
    expect_identical(restored, publish_scoring_results(run, destination = error$destination,
                                                      cut_id = error$cut_id))
    restored_receipt <- file.path(error$destination, "handoff.json")
    bytes <- readBin(restored_receipt, "raw", n = file.info(restored_receipt)$size)
    expect_identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), restored)
    reopened <- scoring_results(run, restored, destination = error$destination)
    earlier <- scoring_results(run)
    expect_identical(reopened$results, earlier$results)
    expect_identical(reopened$usage, earlier$usage)
  }
})
