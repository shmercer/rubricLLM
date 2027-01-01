batch_test_spec <- function(provider = "mock", endpoint = "synthetic", model = "offline") {
  execution <- execution_spec(mode = "batch_native", grouping = "grouped")
  if (provider == "mock") {
    return(scoring_spec(provider, endpoint, "offline", "inputs/items.jsonl", "inputs/rubric.json",
                        2L, execution = execution))
  }
  scoring_spec(provider, endpoint, model, "inputs/items.jsonl", "inputs/rubric.json",
               execution = execution, prompt = prompt_spec(structured_output = "text"))
}

test_that("conflicting Batch capacity controls leave storage untouched", {
  spec <- batch_test_spec("openai", "responses", "gpt-6-luna")
  spec$prompt <- prompt_spec(structured_output = "native")
  store <- file.path(withr::local_tempdir(), "unused")
  local_mocked_bindings(
    scoring_project_location = function(...) stop("unexpected storage discovery"),
    ordinary_scoring_backend = function(...) stop("unexpected backend discovery")
  )
  for (queue in list(list(queue_input_tokens = 1000L), list(queue_utilization_percent = 60L))) {
    expect_error(do.call(prepare_scoring_batch, c(list(
      spec = spec, run_dir = store, batch_capacity = list(basis = "total", amount = 2000)
    ), queue)), "omit the separate queue options", class = "rubricllm_scoring_batch_unsupported")
    expect_false(file.exists(store))
  }
})

batch_test_response <- function(args, accepted = 0L, unresolved = 0L,
                                run_id = args[[match("--run", args) + 1L]],
                                exit = 0L) {
  store <- args[[match("--store", args) + 1L]]
  directory <- file.path(store, "runs", paste(rep("a", 64), collapse = ""))
  manifest <- file.path(directory, "manifest.json")
  if (identical(args[1:2], c("batch", "prepare"))) {
    dir.create(directory, recursive = TRUE)
    writeLines("synthetic frozen manifest", manifest)
  }
  summary <- list(schema_version = 1L, jobs = 1L, accepted_jobs = accepted,
                  unresolved_operations = unresolved, missing_members = 2L, conflicts = 0L,
                  local_stop = FALSE, cancel_all = FALSE, recovery_required = TRUE)
  envelope <- list(schema_version = 1L, command = paste(args[1:2], collapse = " "),
                   status = if (exit == 3L) "partial" else "ok", run_id = run_id,
                   run_status = "submitted",
                   artifacts = list(store = store, run_directory = directory, manifest = manifest),
                   data = list(batch = summary),
                   error = if (exit == 3L) list(category = "partial_completion",
                                                retryable = FALSE, message = "synthetic diagnostic"))
  list(status = exit, stdout = rubric_encode_json(envelope), stderr = "")
}

test_that("native Batch reopens a matching preparation and rejects edited input", {
  store <- file.path(withr::local_tempdir(), "store")
  spec <- batch_test_spec()
  spec$input <- rubric_responses(data.frame(ID = c("002", "001"),
    text = c("  Caf\u00e9\r\nsecond line  ", "second response"), local = 2:1))
  calls <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[1:2], c("batch", "prepare"))
      calls <<- calls + 1L
      batch_test_response(args)
    }
  )
  prepared <- prepare_scoring_batch(spec, store)
  input <- jsonlite::read_json(file.path(prepared$store, "scoring.json"))$input
  expect_identical(input, list(path = file.path(prepared$store, "responses.jsonl"), format = "jsonl"))
  expect_identical(read_scoring_run(store)$run_id, prepared$run_id)
  lines <- readLines(input$path, encoding = "UTF-8")
  expect_identical(lapply(lines, jsonlite::parse_json),
                   list(list(item_id = "002", text = spec$input$text[[1L]]),
                        list(item_id = "001", text = spec$input$text[[2L]])))
  edited <- spec
  edited$input$text[[1L]] <- "replacement"
  expect_identical(prepare_scoring_batch(spec, store), prepared)
  expect_error(prepare_scoring_batch(edited, store), "run directory is occupied")
  expect_identical(readLines(input$path, encoding = "UTF-8"), lines)
  expect_identical(read_scoring_run(store), prepared)
  expect_identical(calls, 1L)
})

test_that("native Batch validates optional accepted-result collection status", {
  summary <- list(schema_version = 1L, jobs = 3L, accepted_jobs = 2L,
                  unresolved_operations = 0L, missing_members = 2L, conflicts = 0L,
                  local_stop = FALSE, cancel_all = FALSE, recovery_required = TRUE)
  expect_true(batch_summary(summary))
  expect_true(batch_summary(c(summary, list(accepted_collection_pending = TRUE))))
  expect_true(batch_summary(c(summary, list(accepted_collection_pending = FALSE))))
  expect_false(batch_summary(c(summary, list(accepted_collection_pending = NULL))))
  expect_false(batch_summary(c(summary, list(accepted_collection_pending = 1L))))
  expect_false(batch_summary(c(summary, list(undocumented_field = TRUE))))
})

test_that("Gemini Batch status retains cache creation holds", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(store = store, run_id = "001", provider = "gemini", endpoint = "models.generate_content",
              model = "fixture")
  reply <- batch_test_response(c("batch", "status", "--run", run$run_id, "--store", store))
  envelope <- jsonlite::parse_json(reply$stdout)
  envelope$data$gemini_cache_usage <- list(
    schema_version = 1L, usage_version = 1L, create_intents = 1L, confirmed_resources = 0L, unresolved_creates = 1L,
    rejected_creates = 0L, resources_with_usage = 0L, confirmed_prefix_tokens = NULL,
    estimated_storage_token_seconds = NULL, actual_charge_usd = NULL
  )
  reply$stdout <- rubric_encode_json(envelope)
  observed <- batch_response(reply, "batch status", run)
  expect_identical(observed$data$gemini_cache_usage, envelope$data$gemini_cache_usage)
  expect_message(report_gemini_cache_recovery(observed$data), "may have incurred a charge")
  expect_false(valid_gemini_cache_usage(modifyList(envelope$data$gemini_cache_usage,
                                                   list(schema_version = 2L)), "gemini"))
  envelope$data$batch$recovery_required <- FALSE
  reply$stdout <- rubric_encode_json(envelope)
  expect_error(batch_response(reply, "batch status", run), class = "rubricllm_backend_protocol_error")
})

test_that("collection forwards wait controls and keeps the original receipt", {
  store <- file.path(withr::local_tempdir(), "store")
  controls <- NULL
  limit <- NULL
  collections <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ..., timeout) {
      if ("--help" %in% args) {
        expect_identical(args, c("batch", "collect", "--help"))
        return(list(status = 0L, stdout = "--wait --wait-seconds --poll-interval-seconds"))
      }
      if (args[[2L]] == "collect") {
        controls <<- args[7:length(args)]
        limit <<- timeout
        collections <<- collections + 1L
        expect_identical(args[1:6], c("batch", "collect", "--run", prepared$run_id,
                                       "--store", prepared$store))
        return(batch_test_response(args, accepted = 1L, exit = 3L))
      }
      batch_test_response(args)
    }
  )
  prepared <- prepare_scoring_batch(batch_test_spec(), store)
  receipt <- file.path(store, "run-handle.json")
  original <- readLines(receipt)
  pending <- collect_scoring_batch(prepared, "fixture", wait_seconds = 86400,
                                   poll_interval_seconds = 42.75)
  expect_identical(controls, c("--wait", "--wait-seconds", "86400",
                                "--poll-interval-seconds", "42.75", "--json"))
  expect_identical(limit, 86430)
  expect_identical(pending$status, "partial")
  expect_identical(attr(pending, "exit_status"), 3L)
  expect_identical(attr(pending, "run"), prepared)
  expect_identical(pending$run_id, prepared$run_id)
  expect_identical(pending$data$batch$accepted_jobs, 1L)
  expect_identical(readLines(receipt), original)
  collect_scoring_batch(store, "fixture")
  expect_identical(controls, c("--wait", "--json"))
  expect_identical(limit, 60)
  collect_scoring_batch(store, "fixture", poll_interval_seconds = 0.25)
  expect_identical(controls, c("--wait", "--poll-interval-seconds", "0.25", "--json"))
  expect_identical(limit, 60)
  for (value in list(0, -1, Inf, NaN, NA_real_, 1i, c(1, 2), "20", TRUE, matrix(2), Sys.Date())) {
    expect_error(collect_scoring_batch(store, "fixture", wait_seconds = value), "wait_seconds")
    expect_error(collect_scoring_batch(store, "fixture", poll_interval_seconds = value),
                 "poll_interval_seconds")
  }
  expect_error(collect_scoring_batch(store, "fixture", wait_seconds = 86400.01), "86400")
  expect_identical(collections, 3L)
})

test_that("Batch progress is requested only from a capable POSIX collector", {
  store <- file.path(withr::local_tempdir(), "store")
  help <- "--wait --wait-seconds --poll-interval-seconds"
  interactive_session <- TRUE
  streamed <- logical()
  local_mocked_bindings(
    rubric_interactive = function() interactive_session,
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ..., stderr_callback = NULL) {
      if ("--help" %in% args) return(list(status = 0L, stdout = help))
      if (args[[2L]] == "collect") {
        streamed <<- c(streamed, "--progress-jsonl" %in% args)
        expect_identical(tail(streamed, 1L), is.function(stderr_callback))
      }
      batch_test_response(args)
    }
  )
  run <- prepare_scoring_batch(batch_test_spec(), store)
  expect_error(collect_scoring_batch(run, "fixture", progress = c(TRUE, FALSE)), "progress")
  quiet <- collect_scoring_batch(run, "fixture")
  expect_error(collect_scoring_batch(run, "fixture", progress = TRUE),
               class = "rubricllm_scoring_batch_unsupported")
  help <- paste(help, "--progress-jsonl")
  expect_identical(collect_scoring_batch(run, "fixture"), quiet)
  expect_identical(collect_scoring_batch(run, "fixture", progress = FALSE), quiet)
  interactive_session <- FALSE
  expect_identical(collect_scoring_batch(run, "fixture"), quiet)
  if (.Platform$OS.type == "unix") {
    expect_identical(collect_scoring_batch(run, "fixture", progress = TRUE), quiet)
    expect_identical(streamed, c(FALSE, TRUE, FALSE, FALSE, TRUE))
  } else {
    expect_error(collect_scoring_batch(run, "fixture", progress = TRUE),
                 class = "rubricllm_scoring_batch_unsupported")
    expect_identical(streamed, rep(FALSE, 4L))
  }
})

test_that("collection passes exact invocation bounds with mode-specific deadlines", {
  store <- file.path(withr::local_tempdir(), "store")
  help <- "--wait --wait-seconds --poll-interval-seconds --deadline-seconds --max-polls --max-io-steps"
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ..., timeout) {
      if ("--help" %in% args) return(list(status = 0L, stdout = help))
      if (args[[2L]] == "collect") {
        controls <<- args[7:length(args)]
        limit <<- timeout
      }
      batch_test_response(args)
    }
  )
  controls <- limit <- NULL
  run <- prepare_scoring_batch(batch_test_spec(), store)
  expect_error(collect_scoring_batch(run, "fixture", max_result_rows = 1L),
               class = "rubricllm_scoring_batch_unsupported")
  expect_null(controls)
  help <- paste(help, "--max-result-rows")

  collect_scoring_batch(run, "fixture", deadline_seconds = 45.25, max_polls = 30L,
                        max_io_steps = 2048, max_result_rows = 1L)
  expect_identical(controls, c("--wait", "--deadline-seconds", "45.25", "--max-polls", "30",
                               "--max-io-steps", "2048", "--max-result-rows", "1", "--json"))
  expect_identical(limit, 75.25)
  collect_scoring_batch(run, "fixture", wait_seconds = 120, deadline_seconds = 30)
  expect_identical(controls, c("--wait", "--wait-seconds", "120", "--deadline-seconds", "30", "--json"))
  expect_identical(limit, 150)
})

test_that("collection rejects invalid pass bounds before selecting a backend", {
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend selection"))
  for (field in c("deadline_seconds", "max_polls", "max_io_steps", "max_result_rows")) {
    for (value in list(0, -1, Inf, NaN, NA_integer_, 1i, c(1, 2), "1", TRUE, matrix(2), Sys.Date())) {
      expect_error(do.call(collect_scoring_batch, c(list(run = "unread"),
                   setNames(list(value), field))), field, fixed = TRUE)
    }
  }
  for (field in c("max_polls", "max_io_steps", "max_result_rows")) {
    expect_error(do.call(collect_scoring_batch, c(list(run = "unread"),
                 setNames(list(1.5), field))), field, fixed = TRUE)
  }
  expect_error(collect_scoring_batch("unread", max_polls = 31L), "max_polls.*30")
  expect_error(collect_scoring_batch("unread", wait_seconds = 120, deadline_seconds = 30.5),
               "deadline_seconds.*30")
})

test_that("collection rejects missing controls and validates pending run and store evidence", {
  store <- file.path(withr::local_tempdir(), "store")
  help <- "--wait --poll-interval-seconds"
  change <- identity
  collections <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if ("--help" %in% args) return(list(status = 0L, stdout = help))
      if (args[[2L]] != "collect") return(batch_test_response(args))
      collections <<- collections + 1L
      change(batch_test_response(args, exit = 3L))
    }
  )
  run <- prepare_scoring_batch(batch_test_spec(), store)
  for (backend in list(NULL, "fixture")) {
    expect_error(collect_scoring_batch(run, backend, wait_seconds = 2),
                 class = "rubricllm_scoring_batch_unsupported")
  }
  expect_identical(collections, 0L)
  help <- paste(help, "--wait-seconds")
  for (field in c("command", "run_id", "store", "manifest", "batch")) {
    change <- function(process) {
      response <- jsonlite::parse_json(process$stdout)
      if (field %in% c("command", "run_id")) response[[field]] <- "wrong"
      if (field %in% c("store", "manifest")) response$artifacts[[field]] <- "wrong"
      if (field == "batch") response$data$batch$accepted_jobs <- 10L
      process$stdout <- rubric_encode_json(response)
      process
    }
    expect_error(collect_scoring_batch(run, "fixture"), class = "rubricllm_backend_protocol_error")
  }
  openai <- prepare_scoring_batch(batch_test_spec("openai", "responses"),
                                  file.path(dirname(store), "openai"))
  gemini <- prepare_scoring_batch(batch_test_spec("gemini", "models.generate_content"),
                                  file.path(dirname(store), "gemini"))
  expect_error(collect_scoring_batch(gemini, "fixture"),
               class = "rubricllm_scoring_batch_unsupported")
  expect_error(collect_scoring_batch(openai, "fixture", openai_study_seal = strrep("a", 64)),
               "original Responses preparation")
  expect_identical(collections, 5L)
  writeLines("changed", run$batch$manifest)
  expect_error(collect_scoring_batch(run, "fixture"), class = "rubricllm_backend_protocol_error")
  expect_identical(collections, 5L)
})

test_that("collection distinguishes approval validation, interruption and subprocess timeout", {
  store <- file.path(withr::local_tempdir(), "store")
  config <- file.path(store, "scoring.json")
  help <- "--wait --wait-seconds --poll-interval-seconds --config"
  exit <- 2L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      if ("--help" %in% args) {
        expect_false("OPENAI_API_KEY" %in% names(env))
        return(list(status = 0L, stdout = help))
      }
      if (args[[2L]] != "collect") return(batch_test_response(args))
      expect_identical(env[["OPENAI_API_KEY"]], "synthetic-wait-key")
      expect_false(any(grepl("synthetic-wait-key", args, fixed = TRUE)))
      canonical_config <- normalizePath(config, winslash = "/", mustWork = TRUE)
      expect_identical(tail(args, 5L),
                       c("--config", canonical_config, "--openai-study-seal",
                         run$batch$manifest_sha256, "--json"))
      if (exit == -1L) stop(errorCondition("fixture", class = "interrupt"))
      if (exit == -2L) backend_process_error("fixture timeout", "rubricllm_backend_timeout")
      process <- batch_test_response(args, exit = exit)
      response <- jsonlite::parse_json(process$stdout)
      response$status <- "error"
      response$error <- list(category = if (exit == 130L) "interrupted" else "validation",
                             message = "synthetic diagnostic", retryable = FALSE)
      process$stdout <- rubric_encode_json(response)
      process
    }
  )
  run <- prepare_scoring_batch(batch_test_spec("openai", "responses", "gpt-6-luna"), store)
  collect <- function() collect_scoring_batch(run, "fixture", wait_seconds = 3600,
    api_key = "synthetic-wait-key", openai_study_seal = run$batch$manifest_sha256)
  expect_error(collect(), class = "rubricllm_scoring_batch_unsupported")
  help <- paste(help, "--openai-study-seal")
  expired <- expect_error(collect(), class = "rubricllm_backend_command_error")
  expect_identical(expired$exit_status, 2L)
  expect_identical(expired$category, "validation")
  expect_identical(expired$run, run)
  exit <- 130L
  interrupted <- expect_error(collect(), class = "rubricllm_scoring_interrupted")
  expect_identical(interrupted$exit_status, 130L)
  expect_identical(interrupted$run, run)
  exit <- -1L
  caller <- tryCatch(collect(), rubricllm_scoring_interrupted = identity)
  expect_s3_class(caller, "rubricllm_scoring_interrupted")
  expect_identical(caller$run, run)
  expect_identical(caller$command, "batch collect")
  expect_null(caller$exit_status)
  exit <- -2L
  timeout <- expect_error(collect(), class = "rubricllm_backend_timeout")
  expect_identical(timeout$run, run)
  expect_identical(timeout$command, "batch collect")
  expect_identical(read_scoring_run(store), run)
  unlink(config)
  missing <- expect_error(collect(), class = "rubricllm_run_storage_error")
  expect_identical(missing$run, run)
})

test_that("Batch wait probe failures retain collection context and the original receipt", {
  store <- file.path(withr::local_tempdir(), "store")
  version <- "--version"
  help <- c("batch", "collect", "--help")
  failed_probe <- NULL
  failure <- NULL
  calls <- list()
  local_mocked_bindings(
    find_backend_executable = function(executable) executable,
    run_backend_process = function(executable, args, ...) {
      calls[[length(calls) + 1L]] <<- args
      if (identical(args, failed_probe)) stop(failure)
      if (identical(args, version)) return(list(status = 0L, stdout = "judgmentllm 0.1.0a3\n"))
      if (identical(args, help)) {
        return(list(status = 0L, stdout = "--wait --wait-seconds --poll-interval-seconds"))
      }
      batch_test_response(args)
    }
  )
  run <- prepare_scoring_batch(batch_test_spec(), store, "fixture")
  receipt <- file.path(run$store, ".batch-preparation.json")
  original <- readLines(receipt)
  collect <- function(condition, probe) {
    calls <<- list()
    failed_probe <<- probe
    failure <<- condition
    result <- tryCatch(collect_scoring_batch(run$store, "fixture"),
                       interrupt = identity, error = identity)
    expect_identical(calls, if (identical(probe, version)) list(version) else list(version, help))
    expect_identical(readLines(receipt), original)
    expect_identical(read_scoring_run(store), run)
    result
  }

  unresolved <- collect(errorCondition("fixture interrupt", class = "interrupt"), version)
  expect_s3_class(unresolved, "rubricllm_scoring_interrupted")
  expect_identical(unresolved$stage, "run_resolution")
  expect_identical(unresolved$command, "batch collect")
  expect_null(unresolved$run)
  unresolved_timeout <- collect(errorCondition("fixture timeout",
    class = c("rubricllm_backend_timeout", "rubricllm_backend_process_error")), version)
  expect_identical(unresolved_timeout$stage, "run_resolution")
  expect_null(unresolved_timeout$run)

  # The verified earlier-console path has a direct registry. The subprocess
  # stub below serves its original data without looking inside this fixture.
  expect_true(file.create(file.path(run$store, "registry.sqlite3")))
  for (probe in list(version, help)) {
    interrupted <- collect(errorCondition("fixture interrupt", class = "interrupt"), probe)
    expect_identical(class(interrupted),
                     c("rubricllm_scoring_interrupted", "interrupt", "error", "condition"))
    expect_identical(interrupted$run, run)
    expect_identical(interrupted$command, "batch collect")
    expect_null(interrupted$exit_status)

    timeout <- errorCondition("fixture timeout",
                              class = c("rubricllm_backend_timeout", "rubricllm_backend_process_error"))
    actual <- collect(timeout, probe)
    timeout$command <- "batch collect"
    timeout$run <- run
    expect_identical(actual, timeout)

    unexpected <- errorCondition("fixture unrelated failure", class = "fixture_other_error")
    expect_identical(collect(unexpected, probe), unexpected)
  }
})

test_that("typed Batch prepare and status keep the exact local identity", {
  root <- withr::local_tempdir(pattern = "batch caf\u00e9 & ")
  withr::local_dir(root)
  spec <- batch_test_spec()
  calls <- character()
  run_id <- NULL
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ..., timeout) {
      calls <<- c(calls, args[[2L]])
      store <- normalizePath("new store", winslash = "/", mustWork = TRUE)
      if (args[[2L]] == "prepare") {
        staged <- read_scoring_run(store)
        run_id <<- staged$run_id
        expect_match(run_id, "^[a-f0-9]{64}$")
        expect_identical(args, c("batch", "prepare", "--run", run_id, "--store", store,
                                "--config", file.path(store, "scoring.json"), "--json"))
        wire <- jsonlite::read_json(file.path(store, "scoring.json"))
        expect_identical(wire$schema_version, 2L)
        expect_identical(wire$input, file.path(getwd(), "inputs/items.jsonl"))
        expect_identical(wire$execution$grouping, "grouped")
        expect_identical(staged$outcome, "unknown")
        expect_null(staged$batch)
      } else {
        expect_identical(args, c("batch", "status", "--run", run_id, "--store", store, "--json"))
      }
      batch_test_response(args)
    }
  )
  prepared <- prepare_scoring_batch(spec, "new store")
  expect_identical(prepared, read_scoring_run("new store"))
  expect_identical(prepared$outcome, "prepared")
  expect_identical(prepared$run_status, "submitted")
  expect_identical(prepared$batch$summary$accepted_jobs, 0L)
  expect_identical(prepared$batch$accepted_jobs, list())
  expect_identical(scoring_status(prepared)$run_id, run_id)
  expect_identical(calls, c("prepare", "status"))
  for (fun in list(resume_scoring, stop_scoring)) {
    expect_error(fun(prepared), class = "rubricllm_scoring_batch_unsupported")
  }
  expect_error(cancel_scoring(prepared), "Use a managed native Batch saved run with execution controls",
               class = "rubricllm_scoring_batch_unsupported")
  expect_identical(calls, c("prepare", "status"))
})

test_that("a lost submit envelope leaves an unresolved claim across calls", {
  store <- file.path(withr::local_tempdir(), "store")
  submissions <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    discover_scoring_backend = function(..., deadline) {
      expect_true(is.numeric(deadline))
      list(executable = "fixture", version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, ..., timeout, deadline = NULL) {
      if (args[[2L]] == "submit") {
        submissions <<- submissions + 1L
        expect_identical(args, c("batch", "submit", "--run", prepared$run_id, "--store", store,
                                "--config", file.path(store, "scoring.json"),
                                "--deadline-seconds", "90.25", "--max-io-steps", "2048", "--json"))
        expect_identical(timeout, 125)
        expect_true(scoring_remaining_time(deadline) > 0)
        expect_lte(scoring_remaining_time(deadline), timeout)
        expect_identical(read_scoring_run(store)$outcome, "unknown")
        expect_error(submit_scoring_batch(store), class = "rubricllm_batch_submission_state_error")
        return(list(status = 1L, stdout = "", stderr = "synthetic"))
      }
      batch_test_response(args, unresolved = if (submissions) 1L else 0L)
    }
  )
  prepared <- prepare_scoring_batch(batch_test_spec(), store)
  store <- prepared$store
  for (value in list(0, -1, Inf, NA_real_, 1i, c(1, 2), "90")) {
    expect_error(submit_scoring_batch(prepared, deadline_seconds = value), "deadline_seconds", fixed = TRUE)
  }
  for (value in list(0, -1, 1.5, Inf, NA_integer_, 1i, c(1, 2), "2048")) {
    expect_error(submit_scoring_batch(prepared, max_io_steps = value), "max_io_steps", fixed = TRUE)
  }
  expect_error(submit_scoring_batch(prepared, timeout = 34), "five seconds", fixed = TRUE)
  expect_identical(read_scoring_run(store), prepared)
  expect_false(file.exists(file.path(store, ".batch-submit-attempted")))
  lost <- tryCatch(submit_scoring_batch(prepared, timeout = 125, deadline_seconds = 90.25,
                                       max_io_steps = 2048), error = identity)
  expect_s3_class(lost, "rubricllm_backend_protocol_error")
  expect_identical(lost$run$run_id, prepared$run_id)
  expect_identical(read_scoring_run(store)$outcome, "unknown")
  expect_identical(scoring_status(store)$data$batch$unresolved_operations, 1L)
  expect_error(submit_scoring_batch(prepared), class = "rubricllm_batch_submission_state_error")
  expect_identical(submissions, 1L)
})

test_that("status recovers only the exact sealed Batch after a lost prepare response", {
  root <- withr::local_tempdir()
  store <- file.path(root, "store")
  lookup <- "different-run"
  withr::local_envvar(OPENAI_API_KEY = "synthetic-recovery-key")
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      if (args[[2L]] == "prepare") {
        batch_test_response(args)
        return(list(status = 0L, stdout = "", stderr = ""))
      }
      expect_identical(args, c("batch", "status", "--run", staged$run_id,
                              "--store", staged$store, "--json"))
      expect_false("OPENAI_API_KEY" %in% names(env))
      batch_test_response(args, run_id = lookup)
    }
  )
  lost <- tryCatch(prepare_scoring_batch(batch_test_spec(), store), error = identity)
  expect_s3_class(lost, "rubricllm_backend_protocol_error")
  staged <- read_scoring_run(store)
  expect_identical(lost$run, staged)
  expect_identical(staged$outcome, "unknown")
  expect_null(staged$batch)
  expect_error(submit_scoring_batch(staged), class = "rubricllm_batch_submission_state_error")
  expect_error(scoring_status(store), class = "rubricllm_backend_protocol_error")
  expect_identical(read_scoring_run(store), staged)
  another <- tryCatch(prepare_scoring_batch(batch_test_spec(), file.path(root, "another")),
                      error = identity)
  expect_false(identical(another$run$run_id, staged$run_id))

  lookup <- staged$run_id
  expect_identical(scoring_status(store)$run_id, staged$run_id)
  recovered <- read_scoring_run(store)
  expect_identical(recovered$run_id, staged$run_id)
  expect_identical(recovered$outcome, "prepared")
  expect_identical(recovered$batch$manifest_sha256,
                   digest::digest(recovered$batch$manifest, algo = "sha256", file = TRUE))
  expect_identical(scoring_status(staged)$run_id, staged$run_id)
})

test_that("a late prepare response cannot replace a recovered run's submit receipt", {
  store <- file.path(withr::local_tempdir(), "store")
  partial <- NULL
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (args[[2L]] == "submit") return(batch_test_response(args, unresolved = 1L, exit = 3L))
      response <- batch_test_response(args)
      if (args[[2L]] == "prepare") {
        scoring_status(store)
        partial <<- submit_scoring_batch(store)
      }
      response
    }
  )
  prepared <- prepare_scoring_batch(batch_test_spec(), store)
  expect_identical(prepared$run_id, partial$run_id)
  expect_identical(partial$outcome, "partial")
  expect_identical(read_scoring_run(store), partial)
  expect_error(submit_scoring_batch(prepared), class = "rubricllm_batch_submission_state_error")
})

test_that("partial Batch acknowledgment is saved and provider eligibility fails closed", {
  root <- withr::local_tempdir()
  route <- batch_test_spec("openai", "responses")
  gemini <- batch_test_spec("gemini", "models.generate_content")
  calls <- character()
  withr::local_envvar(ANTHROPIC_API_KEY = "synthetic-unrelated-batch")
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      calls <<- c(calls, args[[2L]])
      if (args[[2L]] == "submit") {
        expect_identical(unname(env[["OPENAI_API_KEY"]]), "synthetic-batch-override")
        expect_false("ANTHROPIC_API_KEY" %in% names(env))
        expect_false(any(grepl("synthetic-batch-override", args, fixed = TRUE)))
        return(batch_test_response(args, unresolved = 1L, exit = 3L))
      }
      expect_false(any(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY") %in% names(env)))
      batch_test_response(args)
    }
  )
  prepared <- prepare_scoring_batch(route, file.path(root, "openai"))
  partial <- submit_scoring_batch(prepared, api_key = "synthetic-batch-override")
  expect_s3_class(partial, "rubricllm_partial_run")
  expect_identical(partial, read_scoring_run(prepared$store))
  expect_identical(partial$batch$summary$unresolved_operations, 1L)
  expect_error(submit_scoring_batch(partial), class = "rubricllm_batch_submission_state_error")
  expect_false(grepl("synthetic-batch-override",
                     paste(readLines(file.path(prepared$store, "run-handle.json")), collapse = ""),
                     fixed = TRUE))
  local <- prepare_scoring_batch(gemini, file.path(root, "gemini"))
  expect_error(submit_scoring_batch(local), class = "rubricllm_scoring_batch_unsupported")
  expect_identical(calls, c("prepare", "status", "submit", "prepare"))
})

test_that("submission rejects a changed seal before dispatch and retains accepted control evidence", {
  root <- withr::local_tempdir()
  calls <- character()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, args[[2L]])
      switch(args[[2L]],
        submit = batch_test_response(args, accepted = 1L),
        provenance = list(status = 1L, stdout = "", stderr = ""),
        batch_test_response(args)
      )
    }
  )
  prepared <- prepare_scoring_batch(batch_test_spec(), file.path(root, "changed"))
  writeLines("different manifest bytes", prepared$batch$manifest)
  expect_error(submit_scoring_batch(prepared), class = "rubricllm_backend_protocol_error")
  expect_identical(calls, c("prepare", "status"))

  original <- prepare_scoring_batch(batch_test_spec(), file.path(root, "admitted"))
  expect_error(submit_scoring_batch(original), class = "rubricllm_backend_protocol_error")
  saved <- read_scoring_run(original$store)
  expect_identical(saved$outcome, "submitted")
  expect_identical(saved$batch$summary$accepted_jobs, 1L)
  expect_null(saved$batch$accepted_jobs)
  expect_error(submit_scoring_batch(original), class = "rubricllm_batch_submission_state_error")
  expect_identical(calls, c("prepare", "status", "prepare", "status", "submit", "provenance"))
})

test_that("OpenAI Batch retains job IDs from its verified public audit cut", {
  store <- file.path(withr::local_tempdir(), "store")
  audit_fixture <- function(args) {
    run <- read_scoring_run(store)
    directory <- dirname(run$batch$manifest)
    jobs <- list(schema_version = 1L, preparation = list(run_id = run$run_id, shard_id = "001"),
                 submission_id = "002", remote_id = "0003")
    path <- file.path(directory, "jobs.jsonl")
    writeLines(jsonlite::toJSON(jobs, auto_unbox = TRUE), path)
    sha <- digest::digest(path, algo = "sha256", file = TRUE)
    job_entry <- list(schema_version = 1L, name = "jobs.jsonl", rows = 1L,
      artifact = list(schema_version = 1L, media_type = "application/x-ndjson",
        byte_length = file.size(path), sha256 = sha,
        relative_path = paste0("objects/", substr(sha, 1L, 2L), "/", sha)))
    object <- file.path(directory, job_entry$artifact$relative_path)
    dir.create(dirname(object), recursive = TRUE)
    file.rename(path, object)
    id <- strrep("b", 64)
    export <- file.path(directory, "batch", "audits", paste0(id, ".json"))
    response <- jsonlite::parse_json(batch_test_response(args)$stdout)
    response$artifacts <- list(store = store, export = export)
    response$data <- list(manifest_path = export,
      manifest = list(schema_version = 2L, kind = "native_batch_audit", run_id = run$run_id,
        bundle_id = id, cut = list(source_manifest_sha256 = run$batch$manifest_sha256),
        files = list(job_entry)))
    list(status = 0L, stdout = rubric_encode_json(response), stderr = "")
  }
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      switch(args[[2L]],
        submit = batch_test_response(args, accepted = 1L),
        provenance = audit_fixture(args),
        batch_test_response(args)
      )
    }
  )
  original <- prepare_scoring_batch(batch_test_spec("openai", "responses"), store)
  store <- original$store
  submitted <- submit_scoring_batch(original)
  expect_identical(submitted$batch$accepted_jobs,
                   list(list(shard_id = "001", submission_id = "002", remote_id = "0003")))
  expect_identical(submitted, read_scoring_run(store))
})

test_that("Sonnet rejects a same-version legacy build before dispatch", {
  store <- file.path(withr::local_tempdir(), "store")
  pin <- read_backend_pin("named_batch_audit_backend")
  calls <- character()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = pin$version),
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, args[[1L]])
      if (identical(args, c("installed-identity", "--json"))) {
        identity <- list(installed_identity_version = 1L, package_version = pin$version,
          package_payload_sha256 = pin$package_payload_sha256,
          named_batch_audit_verification = list(schema_version = 1L, audit_schema_versions = list(3L)))
        return(list(status = 0L, stdout = rubric_encode_json(list(
          schema_version = 1L, command = "installed-identity", status = "ok",
          run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
          data = identity, error = NULL
        ))))
      }
      batch_test_response(args)
    }
  )
  spec <- scoring_spec("anthropic", "messages", "claude-sonnet-5-5",
    "inputs/items.jsonl", "inputs/rubric.json", execution = execution_spec("batch_native"),
    prompt = prompt_spec(structured_output = "text"))
  run <- prepare_scoring_batch(spec, store)
  expect_error(submit_scoring_batch(run), "payload fingerprint",
               class = "rubricllm_scoring_batch_unsupported")
  expect_identical(calls, c("--version", "batch", "installed-identity"))
  expect_identical(read_scoring_run(store), run)
  expect_false(file.exists(batch_submit_claim(run)))
})

test_that("a supplied Haiku proof cannot replace an unbound saved receipt", {
  saved <- structure(list(run_id = "001", provider = "anthropic", endpoint = "messages",
    model = "claude-haiku-5-5", store = withr::local_tempdir(),
    batch = list(manifest_sha256 = strrep("a", 64L))), class = "rubricllm_run")
  local_mocked_bindings(read_scoring_run = function(...) saved)
  changed <- saved
  changed$batch$create_proof_sha256 <- strrep("b", 64L)
  expect_error(collect_scoring_batch(changed, api_key = 1L, progress = FALSE),
               class = "rubricllm_run_storage_error")
})

for (model in c("claude-sonnet-5-5", "claude-haiku-5-5", "gpt-6-luna")) {
  test_that(sprintf("%s collection attaches a receipt only with the matching owned proof", model), {
    store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
    manifest <- file.path(store, "manifest.json")
    writeLines("synthetic sealed Sonnet manifest", manifest)
    seal <- digest::digest(manifest, algo = "sha256", file = TRUE)
    commitment <- strrep("b", 64L)
    openai <- identical(model, "gpt-6-luna")
    saved <- list(run_id = "001", provider = if (openai) "openai" else "anthropic",
      endpoint = if (openai) "responses" else "messages",
      model = model, mode = "batch_native", store = store,
      batch = list(manifest = manifest, manifest_sha256 = seal,
        accepted_jobs = list(list(shard_id = "001", submission_id = "002", remote_id = "0003"))))
    dir.create(batch_submit_claim(saved))
    if (openai) dir.create(batch_openai_claim(saved))
    echo <- NULL
    status <- "partial"
    local_mocked_bindings(
      scoring_saved_handle = function(run, backend = NULL) saved,
      check_anthropic_batch_scope = function(...) FALSE,
      scoring_run_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
      check_named_batch_audit_backend = function(...) NULL,
      batch_create_proof = function(...) list(sha256 = commitment),
      backend_credential_env = function(...) NULL,
      batch_call = function(action, run, backend, extra, ...) {
        expect_identical(action, "collect")
        expect_identical(extra, c("--wait", "--expected-create-proof-sha256", commitment))
        list(status = status, run_id = run$run_id,
          data = list(source_manifest_sha256 = seal, batch = list(accepted_jobs = 1L),
                      create_proof_sha256 = echo))
      }
    )
    expect_null(attr(collect_scoring_batch(store, progress = FALSE), "run"))
    status <- "ok"
    expect_error(collect_scoring_batch(store, progress = FALSE), class = "rubricllm_backend_protocol_error")
    echo <- strrep("c", 64L)
    expect_error(collect_scoring_batch(store, progress = FALSE), class = "rubricllm_backend_protocol_error")
    echo <- commitment
    expect_identical(attr(collect_scoring_batch(store, progress = FALSE), "run"), saved)
  })
}

test_that("explicit Anthropic original collection verifies the returned audit", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  manifest <- file.path(store, "manifest.json")
  writeLines('{"capture":"full"}', manifest)
  seal <- digest::digest(manifest, algo = "sha256", file = TRUE)
  saved <- list(provider = "anthropic", endpoint = "messages", model = "claude-haiku-5-5",
    mode = "batch_native", store = store, run_id = "001",
    batch = list(manifest = manifest, manifest_sha256 = seal, study_jobs = 1L))
  dir.create(batch_submit_claim(saved))
  backend <- list(managed = list(package_payload_sha256 = strrep("a", 64L)))
  receipt <- list(schema_version = 1L, instance_id = strrep("b", 64L),
    intent_sha256 = strrep("c", 64L), outcome = "accepted", remote_id = "msgbatch_original",
    fence = NULL, created_at = "2026-12-01T00:00:00Z", expires_at = "2026-12-30T00:00:00Z")
  job <- list(schema_version = 1L, ordinal = 0L, shard_id = "one", state = "accepted",
    create_proof_sha256 = strrep("d", 64L), acceptance = list(
      schema_version = 1L, run_id = saved$run_id, source_manifest_sha256 = seal,
      shard_id = "one", submission_id = receipt$instance_id, create_receipt = receipt))
  status <- list(data = list(batch = list(jobs = 1L, accepted_jobs = 1L),
    source_manifest_sha256 = seal, anthropic_capacity = list(original_job_count = 1L),
    original_jobs = list(job)))
  bundle <- strrep("e", 64L)
  audit <- list(manifest = list(schema_version = 3L, kind = "native_batch_audit",
    run_id = saved$run_id, bundle_id = bundle), jobs = list(list(
      schema_version = 1L, preparation = list(run_id = saved$run_id, shard_id = job$shard_id),
      submission_id = receipt$instance_id, remote_id = receipt$remote_id)))
  audit_path <- batch_audit_manifest_path(saved, bundle)
  dir.create(dirname(audit_path), recursive = TRUE)
  writeLines(rubric_encode_json(audit$manifest), audit_path)
  audit_digest <- digest::digest(audit_path, algo = "sha256", file = TRUE)
  owned <- NULL
  calls <- 0L
  local_mocked_bindings(
    scoring_saved_handle = function(...) saved,
    scoring_run_backend = function(...) backend,
    scoring_batch_status = function(...) status,
    scoring_progress_capability = function(backend, feature) {
      identical(feature, "managed-native-batch-original-collection-v1")
    },
    batch_call = function(action, run, backend, extra, ...) {
      calls <<- calls + 1L
      expect_identical(action, "collect")
      expect_identical(extra, c("--wait", "--original-only"))
      list(status = "ok", command = "batch collect", run_status = "completed",
           data = c(status$data, list(original_audit = owned)))
    },
    read_batch_wave_audit = function(run, backend, bundle_id) {
      expect_identical(bundle_id, bundle)
      audit
    }
  )
  collect <- function(...) collect_scoring_batch(store, original_only = TRUE, progress = FALSE, ...)
  expect_error(collect(), class = "rubricllm_scoring_batch_unsupported")
  saved$managed_backend_payload_sha256 <- backend$managed$package_payload_sha256
  expect_error(collect(advance_waves = TRUE), "cannot be combined")
  expect_error(collect(save_reference = TRUE), "cannot be combined")
  saved$batch$manifest <- file.path(store, "missing.json")
  expect_error(collect(), class = "rubricllm_run_storage_error")
  expect_identical(calls, 0L)
  saved$batch$manifest <- manifest

  # Accepted jobs require a matching original audit, even on a successful exit.
  expect_error(collect(), class = "rubricllm_backend_protocol_error")
  owned <- list(schema_version = 1L, bundle_id = bundle, audit_manifest_sha256 = strrep("0", 64L))
  expect_error(collect(), class = "rubricllm_backend_protocol_error")
  owned$audit_manifest_sha256 <- audit_digest
  audit$jobs[[1L]]$remote_id <- "msgbatch_other"
  expect_error(collect(), class = "rubricllm_backend_protocol_error")

  audit$jobs[[1L]]$remote_id <- receipt$remote_id
  collected <- collect()
  expect_identical(attr(collected, "bundle_id"), bundle)
  expect_identical(attr(collected, "cut_kind"), "original")
  expect_identical(attr(collected, "run")$batch$accepted_jobs[[1L]]$remote_id, receipt$remote_id)
  expect_null(attr(collected, "result_reference"))
  expect_identical(calls, 4L)
})
