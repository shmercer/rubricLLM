lifecycle_test_run <- function(provider = "mock", endpoint = "synthetic", id = "007") {
  store <- normalizePath(withr::local_tempdir(.local_envir = parent.frame()), winslash = "/")
  run <- scoring_run(list(
    schema_version = 1L, store = store, backend_version = "0.1.0a3",
    provider = provider, endpoint = endpoint, model = "offline", mode = "live",
    run_id = id, run_status = NULL, outcome = "unknown", exit_status = NULL,
    category = NULL, retryable = NULL, counts = NULL
  ))
  write_live_handle(run, file.path(store, "run-handle.json"))
  writeLines('{"original":true}', file.path(store, "scoring.json"))
  run
}

lifecycle_test_response <- function(run, command = "runs status", state = "partial",
                                    exit = 0L, category = NULL) {
  counts <- as.list(stats::setNames(rep(0L, length(live_count_fields)), live_count_fields))
  counts[c("attempts", "blocked_tasks", "unresolved_submissions")] <- rep(list(1L), 3L)
  empty <- stats::setNames(list(), character())
  response <- list(
    schema_version = 1L, command = command,
    status = switch(as.character(exit), `0` = "ok", `3` = "partial", "error"),
    run_id = if (!is.null(state)) run$run_id, run_status = state,
    artifacts = if (is.null(state)) empty else list(store = run$store),
    data = if (is.null(state)) empty else c(
      c(list(task_kind = "rubric"), unclass(run)[c("provider", "endpoint", "model")]), counts,
      list(submission_certainty = list(not_started = 0L, not_submitted = 0L,
                                       unknown = 1L, accepted = 0L),
           executor_active = FALSE, recovery_required = TRUE)
    ),
    error = if (!is.null(category)) list(category = category, message = "synthetic diagnostic",
                                         retryable = FALSE)
  )
  lifecycle_test_process(response, exit)
}

lifecycle_test_process <- function(response, exit = 0L) {
  list(status = exit, stdout = rubric_encode_json(response), stderr = "synthetic stderr")
}

test_that("Gemini cache status preserves counts and reports an unresolved charge", {
  run <- lifecycle_test_run("gemini", "models.generate_content")
  response <- jsonlite::parse_json(lifecycle_test_response(run)$stdout)
  usage <- list(usage_version = 1L, create_intents = 3L, confirmed_resources = 1L,
                unresolved_creates = 1L, rejected_creates = 1L, resources_with_usage = 1L,
                confirmed_prefix_tokens = 4000L, estimated_storage_token_seconds = 14400000L,
                actual_charge_usd = NULL)
  response$data$gemini_cache_usage <- usage
  verified <- scoring_lifecycle_response(lifecycle_test_process(response), "runs status", run, run$run_id)
  expect_identical(verified$data$gemini_cache_usage, usage)
  expect_true(verified$data$recovery_required)
  expect_message(report_gemini_cache_recovery(verified$data), "may have incurred a charge")
  expect_null(gemini_cache_recovery_guidance(list()))
  expect_false(valid_gemini_cache_usage(usage, "openai"))

  unsent <- usage
  unsent$unresolved_creates <- 0L
  unsent$unsent_creates <- 1L
  response$data$gemini_cache_usage <- unsent
  response$data$recovery_required <- FALSE
  verified <- scoring_lifecycle_response(lifecycle_test_process(response), "runs status", run, run$run_id)
  expect_identical(verified$data$gemini_cache_usage$unsent_creates, 1L)
  expect_null(gemini_cache_recovery_guidance(verified$data))
  expect_false(valid_gemini_cache_usage(modifyList(unsent, list(unsent_creates = -1L)), "gemini"))

  response$data$gemini_cache_usage$confirmed_resources <- 3L
  expect_error(scoring_lifecycle_response(lifecycle_test_process(response), "runs status", run, run$run_id),
               class = "rubricllm_backend_protocol_error")
})

test_that("saved Gemini preview labels the deferred provider wire", {
  run <- lifecycle_test_run("gemini", "models.generate_content")
  commitment <- function(value) {
    bytes <- charToRaw(value)
    list(sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE), byte_length = length(bytes))
  }
  cache <- list(version = 1L, protected_prefix = commitment("rubric prefix"), ttl_seconds = 3600L,
                final_provider_wire = "deferred_until_cache_binding")
  prompt <- "rubric prefix\nResponse for this prompt"
  entry <- list(payload_text = "{}", prompt_text = prompt, payload = commitment("{}"),
                prompt = commitment(prompt), gemini_named_cache = cache)
  data <- c(list(prepared_request_preview_version = 1L, availability = "exact",
                 preparation_run_id = run$run_id, requests = list(entry)),
            unclass(run)[c("provider", "endpoint", "model", "mode")])
  local_mocked_bindings(
    original_scoring_target = function(...) list(run = run, seal = strrep("a", 64L)),
    original_scoring_query = function(...) list(data = data)
  )
  expect_identical(preview_scoring_live(run, "001", progress = FALSE)$requests[[1L]]$gemini_named_cache,
                   cache)
  data$requests[[1L]]$gemini_named_cache$protected_prefix <- commitment("wrong prefix!")
  expect_error(preview_scoring_live(run, "001", progress = FALSE), class = "rubricllm_run_identity_error")
  data$requests[[1L]]$gemini_named_cache <- cache
  data$requests[[1L]]$gemini_named_cache$final_provider_wire <- "exact"
  expect_error(preview_scoring_live(run, "001", progress = FALSE), class = "rubricllm_run_identity_error")
})

test_that("sealed generative resume sends 100000 as a decimal request limit", {
  run <- lifecycle_test_run("openai", "responses")
  seal <- strrep("a", 64L)
  run$managed_backend_payload_sha256 <- strrep("b", 64L)
  run$original_live <- list(
    reference_version = 1L, source_manifest_sha256 = seal,
    configuration_file_sha256 = digest::digest(file.path(run$store, "scoring.json"),
                                                algo = "sha256", file = TRUE)
  )
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  reply <- function(command, exit) {
    process <- lifecycle_test_response(run, command, exit = exit,
                                       category = if (exit == 3L) "partial_completion")
    response <- jsonlite::parse_json(process$stdout)
    response$data$generative_run <- c(run$original_live, unclass(run)[c("run_id", "store", "mode")])
    lifecycle_test_process(response, exit)
  }
  start_args <- NULL
  local_mocked_bindings(
    discover_scoring_backend = function(executable, ...) list(executable = executable, version = "0.1.0a3"),
    verify_managed_backend = function(...) list(package_payload_sha256 = run$managed_backend_payload_sha256),
    run_backend_process = function(...) reply("runs status", 0L),
    run_backend_credential_process = function(executable, args, ...) {
      start_args <<- args
      reply("runs start", 3L)
    }
  )

  resumed <- resume_scoring(run$store, backend = "fixture", progress = FALSE,
                            max_new_requests = 100000)
  expect_identical(start_args, c("runs", "start", "--run", run$run_id, "--store", run$store,
                                 "--preparation-seal", seal, "--max-new-requests", "100000", "--json"))
  expect_identical(resumed$status, "partial")
})

test_that("saved generative continuation cannot dispatch after verification uses the deadline", {
  now <- 200
  run <- lifecycle_test_run("openai", "responses")
  run$managed_backend_payload_sha256 <- strrep("b", 64L)
  run$original_live <- list(reference_version = 1L, source_manifest_sha256 = strrep("a", 64L),
    configuration_file_sha256 = digest::digest(file.path(run$store, "scoring.json"),
                                               algo = "sha256", file = TRUE))
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  local_mocked_bindings(
    scoring_elapsed_time = function() now,
    scoring_lifecycle_target = function(run, backend, deadline) {
      expect_identical(deadline, 205)
      now <<- 205
      list(run = run, backend = backend, status = list(run_status = "partial"))
    },
    scoring_lifecycle_call = function(...) stop("Unexpected start subprocess")
  )
  for (show in c(FALSE, TRUE)) {
    now <- 200
    error <- expect_error(resume_scoring(run, timeout = 5, progress = show),
                          class = "rubricllm_backend_timeout")
    expect_identical(error$run$run_id, run$run_id)
  }
})

test_that("managed synthetic Decisions start delivers advisory progress", {
  run <- lifecycle_test_run()
  run$provider <- "mock"
  run$endpoint <- "synthetic"
  received <- NULL
  consume <- function(bytes) received <<- bytes
  local_mocked_bindings(run_backend_process = function(executable, args, timeout, stderr_callback, ...) {
    expect_identical(executable, "fixture")
    expect_true("--decisions-progress" %in% args)
    stderr_callback(charToRaw("advisory progress\n"))
    lifecycle_test_response(run, "runs start", "completed")
  })
  reply <- scoring_lifecycle_call(c("runs", "start"), run,
    list(executable = "fixture", version = "0.1.0a3"), extra = "--decisions-progress",
    stderr_callback = consume)
  expect_identical(reply$run_status, "completed")
  expect_identical(received, charToRaw("advisory progress\n"))
})

test_that("live status, resume and stop use the original identity and distinct CLI operations", {
  local_direct_scoring_fixture()
  run <- lifecycle_test_run()
  handle <- file.path(run$store, "run-handle.json")
  saved <- readLines(handle)
  calls <- list()
  ref <- c("--run", "007", "--store", run$store)
  config <- file.path(run$store, "scoring.json")
  local_mocked_bindings(
    rubricllm_backend = function(executable) {
      expect_identical(executable, "fixture")
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      calls[[length(calls) + 1L]] <<- args
      expect_false("OPENAI_API_KEY" %in% names(env))
      if (args[[1L]] == "resume") {
        expect_identical(readLines(config), '{"original":true}')
        lifecycle_test_response(run, "resume", "cancelled", 3L, "partial_completion")
      } else if (args[[2L]] == "cancel") {
        lifecycle_test_response(run, "runs cancel", "cancelled")
      } else {
        lifecycle_test_response(run, state = "failed")
      }
    }
  )
  withr::local_envvar(OPENAI_API_KEY = "synthetic-unrelated-key")
  status <- scoring_status(run$store, backend = "fixture")
  expect_identical(status$run_status, "failed")
  expect_identical(attr(status, "exit_status"), 0L)
  expect_identical(status$data$submission_certainty$unknown, 1L)
  expect_identical(stop_scoring(run, backend = "fixture")$run_status, "cancelled")
  expect_error(cancel_scoring(run), class = "rubricllm_scoring_cancel_unsupported")
  resumed <- resume_scoring(run$store, backend = "fixture")
  expect_identical(resumed$run_id, "007")
  expect_identical(resumed$run_status, "cancelled")
  expect_identical(attr(resumed, "exit_status"), 3L)
  expect_identical(resumed$data$unresolved_submissions, 1L)
  status_args <- c("runs", "status", ref, "--json")
  expect_identical(calls, list(status_args, status_args, c("runs", "cancel", ref, "--json"),
                               status_args, c("resume", ref, "--config", config, "--json")))
  expect_identical(saved, readLines(handle))
  unlink(config)
  expect_error(resume_scoring(run, backend = "fixture"), class = "rubricllm_run_storage_error")
  expect_identical(scoring_status(run, backend = "fixture")$run_id, "007")
})

test_that("explicit retry arguments reach the original run as ordered task IDs", {
  run <- lifecycle_test_run()
  calls <- list()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (args[[1L]] != "resume") return(lifecycle_test_response(run))
      calls[[length(calls) + 1L]] <<- args
      lifecycle_test_response(run, "resume", "completed")
    }
  )
  tasks <- c("-002", "001")
  resume_scoring(run, retry_task_ids = tasks, retry_id = "0007", allow_completed = TRUE)
  resume_scoring(run, retry_task_ids = tasks[[2L]], retry_id = "0008", allow_completed = FALSE)
  resume_scoring(run, retry_task_ids = tasks[[1L]], retry_id = "0009")
  expect_error(resume_scoring(run, retry_task_ids = character()), "at least one")
  expect_error(resume_scoring(run, retry_task_ids = c("001", "001")), "unique")
  expect_error(resume_scoring(run, retry_task_ids = 1L), "character vector")
  expect_error(resume_scoring(run, retry_task_ids = "001"), "retry_id")
  expect_error(resume_scoring(run, retry_id = "0007"), "retry_task_ids")
  expect_error(resume_scoring(run, allow_completed = TRUE), "retry_task_ids")
  expect_error(resume_scoring(run, allow_completed = NULL), "allow_completed")
  prefix <- c("resume", "--run", "007", "--store", run$store,
              "--config", file.path(run$store, "scoring.json"))
  expect_identical(calls, list(
    c(prefix, "--retry-task=-002", "--retry-task=001", "--retry-id=0007", "--allow-completed", "--json"),
    c(prefix, "--retry-task=001", "--retry-id=0008", "--no-allow-completed", "--json"),
    c(prefix, "--retry-task=-002", "--retry-id=0009", "--json")
  ))
  expect_identical(read_scoring_run(run$store), run)
})

test_that("explicit production retries require same-account proof before any backend call", {
  calls <- character()
  local_mocked_bindings(
    rubricllm_backend = function(...) {
      calls <<- c(calls, "version")
      list(executable = "fixture", version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, ...) {
      calls <<- c(calls, args[[1L]])
      run <- read_scoring_run(args[[match("--store", args) + 1L]])
      if (args[[1L]] == "resume") {
        lifecycle_test_response(run, "resume", "completed")
      } else {
        lifecycle_test_response(run)
      }
    }
  )
  for (route in list(c("openai", "decisions"), c("openai", "responses"),
                     c("anthropic", "messages"), c("gemini", "generateContent"),
                     c("gemini", "decisions"), c("typesafe", "systemone"))) {
    run <- lifecycle_test_run(route[[1L]], route[[2L]])
    error <- expect_error(
      resume_scoring(run, retry_task_ids = "001", retry_id = "007"),
      class = "rubricllm_scoring_retry_unsupported"
    )
    expect_identical(error$run, run)
  }
  run <- lifecycle_test_run("openai", "decisions")
  expect_error(
    resume_scoring(run, api_key = "synthetic-resume-override", retry_task_ids = "001",
                   retry_id = "007", allow_completed = TRUE, use_frozen_snapshot = TRUE),
    class = "rubricllm_scoring_retry_unsupported"
  )
  expect_length(calls, 0L)
})

test_that("frozen snapshot authorization is explicit and keeps original run identity", {
  run <- lifecycle_test_run()
  calls <- list()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (args[[1L]] != "resume") return(lifecycle_test_response(run))
      calls[[length(calls) + 1L]] <<- args
      lifecycle_test_response(run, "resume", "completed")
    }
  )
  config <- file.path(run$store, "scoring.json")
  resume_scoring(run, use_frozen_snapshot = FALSE, allow_completed = FALSE)
  resume_scoring(run, use_frozen_snapshot = TRUE)
  expect_identical(readLines(config), '{"original":true}')
  unlink(config)
  expect_error(resume_scoring(run), class = "rubricllm_run_storage_error")
  expect_error(resume_scoring(run, use_frozen_snapshot = NULL), "use_frozen_snapshot")
  resume_scoring(run, use_frozen_snapshot = TRUE)
  prefix <- c("resume", "--run", "007", "--store", run$store)
  expect_identical(calls, list(
    c(prefix, "--config", config, "--no-use-frozen-snapshot", "--no-allow-completed", "--json"),
    c(prefix, "--use-frozen-snapshot", "--json"),
    c(prefix, "--use-frozen-snapshot", "--json")
  ))
})

test_that("a failed receipt without an ID cannot adopt a same-route record", {
  rejected <- lifecycle_test_run(id = NULL)
  rejected[c("outcome", "exit_status", "category", "retryable")] <-
    list("failed", 2L, "validation", FALSE)
  write_live_handle(rejected, file.path(rejected$store, "run-handle.json"))
  unrelated <- rejected
  unrelated$run_id <- "007"
  response <- jsonlite::parse_json(lifecycle_test_response(unrelated)$stdout)
  record <- c(response[c("schema_version", "run_id", "run_status", "artifacts")], response$data)
  page <- jsonlite::parse_json(lifecycle_test_response(rejected, "runs list", state = NULL)$stdout)
  page$data <- list(runs = list(record), next_cursor = NULL)
  calls <- list()
  local_mocked_bindings(
    rubricllm_backend = function(...) {
      calls[[length(calls) + 1L]] <<- "version"
      list(executable = "fixture", version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, ...) {
      calls[[length(calls) + 1L]] <<- args
      lifecycle_test_process(page)
    }
  )
  error <- expect_error(scoring_status(rejected), class = "rubricllm_run_identity_error")
  expect_identical(error$run, rejected)
  expect_error(resume_scoring(rejected), class = "rubricllm_run_identity_error")
  expect_error(stop_scoring(rejected), class = "rubricllm_run_identity_error")
  expect_length(calls, 0L)
  expect_identical(read_scoring_run(rejected$store), rejected)
})

test_that("an unbound receipt exposes a read-only candidate", {
  unknown <- lifecycle_test_run(id = NULL)
  known <- unknown
  known$run_id <- "007"
  full <- jsonlite::parse_json(lifecycle_test_response(known)$stdout)
  record <- c(full[c("schema_version", "run_id", "run_status", "artifacts")], full$data)
  page <- jsonlite::parse_json(lifecycle_test_response(unknown, "runs list", state = NULL)$stdout)
  entries <- list(record)
  cursor <- NULL
  calls <- character()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      command <- if (args[[1L]] == "runs") paste(args[1:2], collapse = " ") else args[[1L]]
      calls <<- c(calls, command)
      if (command == "runs list") {
        expect_identical(args, c("runs", "list", "--store", unknown$store, "--limit", "2", "--json"))
        page$data <- list(runs = entries, next_cursor = cursor)
        lifecycle_test_process(page)
      } else {
        expect_identical(command, "runs status")
        expect_identical(args[3:4], c("--run", "007"))
        lifecycle_test_response(known, command)
      }
    }
  )
  status <- scoring_status(unknown)
  expect_named(status, c("candidate_run_id", "candidate_status"))
  expect_identical(status$candidate_run_id, "007")
  expect_identical(status$candidate_status$run_id, "007")
  expect_identical(calls, c("runs list", "runs status"))
  calls <- character()
  expect_error(resume_scoring(unknown), class = "rubricllm_run_identity_error")
  expect_error(stop_scoring(unknown), class = "rubricllm_run_identity_error")
  expect_false("confirm_run_id" %in% names(formals(resume_scoring)))
  expect_false("confirm_run_id" %in% names(formals(stop_scoring)))
  expect_length(calls, 0L)

  different <- record
  different$provider <- "openai"
  for (records in list(list(), list(record, record), list(different))) {
    calls <- character()
    entries <- records
    expect_error(scoring_status(unknown), class = "rubricllm_run_identity_error")
    expect_identical(calls, "runs list")
  }
  entries <- list(record)
  calls <- character()
  cursor <- "another-page"
  expect_error(scoring_status(unknown), class = "rubricllm_run_identity_error")
  expect_identical(calls, "runs list")
  expect_identical(read_scoring_run(unknown$store), unknown)
})

test_that("resume scopes credentials and preserves interruption and failure evidence", {
  run <- lifecycle_test_run("gemini", "models.generate_content")
  key <- "synthetic-resume-child-only"
  withr::local_envvar(GOOGLE_API_KEY = "synthetic-parent-primary",
                     GEMINI_API_KEY = "synthetic-parent-alias", OPENAI_API_KEY = "synthetic-unrelated")
  simulate <- "handled"
  storage_failure <- list(phase = "persisting a received live response",
                          location = run$store, available_bytes = 0L)
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      if (args[[1L]] == "runs") {
        expect_false(any(c("GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENAI_API_KEY") %in% names(env)))
        return(lifecycle_test_response(run))
      }
      expect_identical(args[[1L]], "resume")
      expect_true(identical(env[["GOOGLE_API_KEY"]], key))
      expect_false(any(c("GEMINI_API_KEY", "OPENAI_API_KEY") %in% names(env)))
      expect_false(any(grepl(key, args, fixed = TRUE)))
      switch(simulate,
        handled = lifecycle_test_response(run, "resume", "running", 130L, "interrupted"),
        storage = {
          reply <- jsonlite::parse_json(lifecycle_test_response(run, "resume", NULL, 1L,
                                                                 "execution")$stdout)
          reply$data <- list(storage_failure = storage_failure)
          lifecycle_test_process(reply, 1L)
        },
        interrupt = signalCondition(structure(list(), class = c("interrupt", "condition"))),
        wrong_id = {
          other <- run
          other$run_id <- "008"
          lifecycle_test_response(other, "resume", "completed")
        },
        timeout = backend_process_error("The process timed out.", "rubricllm_backend_timeout"),
        unsafe = list(status = 1L, stdout = "", stderr = key)
      )
    }
  )
  handled <- expect_error(resume_scoring(run, api_key = key), class = "rubricllm_scoring_interrupted")
  expect_identical(handled$response$data$submission_certainty$unknown, 1L)
  expect_identical(handled$response$run_status, "running")
  expect_identical(handled$exit_status, 130L)
  simulate <- "storage"
  storage <- expect_error(resume_scoring(run, api_key = key), "persisting a received live response",
                          class = "rubricllm_backend_command_error")
  expect_match(conditionMessage(storage), run$store, fixed = TRUE)
  expect_match(conditionMessage(storage), "original saved run")
  expect_identical(storage$exit_status, 1L)
  expect_identical(storage$response$data$storage_failure, storage_failure)
  expect_identical(storage$run$run_id, run$run_id)
  simulate <- "interrupt"
  interrupted <- tryCatch(resume_scoring(run, api_key = key), interrupt = identity)
  expect_s3_class(interrupted, "rubricllm_scoring_interrupted")
  expect_identical(interrupted$run, run)
  simulate <- "wrong_id"
  expect_error(resume_scoring(run, api_key = key), class = "rubricllm_backend_protocol_error")
  simulate <- "timeout"
  timeout <- expect_error(resume_scoring(run, api_key = key), class = "rubricllm_backend_timeout")
  expect_identical(timeout$run, run)
  simulate <- "unsafe"
  unsafe <- expect_error(resume_scoring(run, api_key = key), class = "rubricllm_backend_output_invalid")
  expect_false(any(grepl(key, capture.output(str(unsafe)), fixed = TRUE)))
  expect_identical(Sys.getenv(c("GOOGLE_API_KEY", "GEMINI_API_KEY"), names = FALSE),
                   c("synthetic-parent-primary", "synthetic-parent-alias"))
  expect_identical(read_scoring_run(run$store), run)
})

test_that("resume withholds keys decoded from a complete multiline response", {
  run <- lifecycle_test_run("gemini", "models.generate_content")
  key <- "synthetic-resume-\u00e9/key"
  escaped_key <- "synthetic-resume-\\u00e9\\/key"
  fixture <- lifecycle_test_response(run, "resume", "completed")
  response <- jsonlite::parse_json(fixture$stdout)
  response$data$extra <- list(list("placeholder"))
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (args[[1L]] == "resume") fixture else lifecycle_test_response(run)
    }
  )

  # Literal backslashes in a decoded JSON string do not form another escape.
  response$data$extra[[1L]][[1L]] <- escaped_key
  fixture$stdout <- jsonlite::prettify(rubric_encode_json(response))
  resumed <- resume_scoring(run, api_key = key)
  expect_identical(resumed$data$extra, response$data$extra)
  expect_identical(resumed$run_status, "completed")

  for (extra in list(list(list("placeholder")), list(list(placeholder = "safe")))) {
    response$data$extra <- extra
    fixture$stdout <- sub("placeholder", escaped_key,
                          jsonlite::prettify(rubric_encode_json(response)), fixed = TRUE)
    failure <- tryCatch(resume_scoring(run, api_key = key), error = identity)
    expect_s3_class(failure, "rubricllm_backend_output_invalid")
    expect_identical(failure$run, run)
    expect_false(any(grepl("synthetic-resume-", capture.output(str(failure)), fixed = TRUE)))
  }
})
