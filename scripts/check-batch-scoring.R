# Run by check-installed-backend.py in separate socket-isolated R processes.
check_batch_scoring <- function(backend, phase) {
  root <- file.path(Sys.getenv("HOME"), "native batch-é")
  if (phase == "prepare") {
    stopifnot(dir.create(root, mode = "0700"))
    with_dir <- setwd(root)
    on.exit(setwd(with_dir))
    writeLines(c('{"schema_version":1,"item_id":"007","text":"Synthetic Batch response."}',
                 '{"schema_version":1,"item_id":"008","text":"A second synthetic response."}'),
               "responses.jsonl")
    rubric <- rubric_spec("001", "Writing", list(
      rubric_trait("01", "Clarity", "", c(Low = 0, High = 3)),
      rubric_trait("02", "Evidence", "", c(Low = 1, High = 7))
    ))
    execution <- execution_spec(mode = "batch_native", grouping = "grouped")
    spec <- scoring_spec("mock", "synthetic", "offline-batch", "responses.jsonl", rubric,
                         2L, execution = execution, capture = "minimal")
    writeLines('{"schema_version":1,"create":"uncertain"}', "unknown.json")
    for (name in c("mock", "unknown")) {
      fixture <- if (name == "unknown") "unknown.json"
      run <- prepare_scoring_batch(spec, name, backend, mock_fixture = fixture)
      stopifnot(run$outcome == "prepared", run$mode == "batch_native",
                is.character(run$run_id), nzchar(run$run_id),
                run$batch$summary$jobs == 1L, run$batch$summary$accepted_jobs == 0L,
                run$batch$summary$missing_members == 2L)
    }

    transport <- getFromNamespace("run_backend_process", "rubricLLM")
    assignInNamespace("run_backend_process", function(executable, args, ...) {
      response <- transport(executable, args, ...)
      if (identical(args[1:2], c("batch", "prepare"))) {
        staged <- read_scoring_run("lost")
        stopifnot(response$status == 0L, staged$outcome == "unknown", is.null(staged$batch),
                  identical(jsonlite::parse_json(response$stdout)$run_id, staged$run_id))
        response$stdout <- ""
      }
      response
    }, "rubricLLM")
    lost <- tryCatch(prepare_scoring_batch(spec, "lost", backend), error = identity,
                     finally = assignInNamespace("run_backend_process", transport, "rubricLLM"))
    stopifnot(inherits(lost, "rubricllm_backend_protocol_error"),
              identical(lost$run, read_scoring_run("lost")))

    for (route in list(c("openai", "responses", "gpt-6-luna"),
                       c("openai", "chat.completions", "gpt-6-luna"),
                       c("anthropic", "messages", "claude-sonnet-4-6"),
                       c("gemini", "models.generate_content", "gemini-3.5-flash-lite"))) {
      production <- scoring_spec(route[[1L]], route[[2L]], route[[3L]], "responses.jsonl",
                                rubric, execution = execution,
                                prompt = prompt_spec(structured_output = "text"))
      run <- prepare_scoring_batch(production, route[[2L]], backend)
      stopifnot(run$outcome == "prepared", run$provider == route[[1L]],
                run$batch$summary$jobs == 1L, run$batch$summary$accepted_jobs == 0L)
    }

    blocked <- list(
      scoring_spec("mock", "synthetic", "v3-mock", "responses.jsonl", rubric,
                   execution = execution, prompt = prompt_spec(structured_output = "text")),
      scoring_spec("openai", "decisions", "gpt-6-luna", "responses.jsonl", rubric, 4L),
      scoring_spec("gemini", "decisions", "gemini-decision-1", "responses.jsonl", rubric, 4L),
      scoring_spec("typesafe", "systemone", "jev-1.14.0", "responses.jsonl", rubric, 4L),
      scoring_spec("vertex", "models.generate_content", "gemini-3.5-flash-lite",
                   "responses.jsonl", rubric, execution = execution,
                   prompt = prompt_spec(structured_output = "text"))
    )
    for (spec in blocked) {
      refusal <- tryCatch(prepare_scoring_batch(spec, "unsupported", backend), error = identity)
      stopifnot(inherits(refusal, "rubricllm_scoring_batch_unsupported"), !dir.exists("unsupported"))
    }
    native <- scoring_spec("openai", "responses", "gpt-6-luna", "responses.jsonl", rubric,
      execution = execution, prompt = prompt_spec(structured_output = "native",
                                                 native_mechanism = "openai.responses.text.format"))
    refusal <- tryCatch(prepare_scoring_batch(native, "native-output", backend), error = identity)
    stopifnot(inherits(refusal, "rubricllm_backend_command_error"),
              identical(refusal$exit_status, 2L))
    cat("Installed Batch preparation and route eligibility passed without provider access.\n")
    return(invisible(NULL))
  }

  if (phase == "submit") {
    original <- read_scoring_run(file.path(root, "mock"))
    prepared <- scoring_status(original, backend)
    run <- submit_scoring_batch(original, backend)
    stopifnot(identical(run$run_id, prepared$run_id), run$outcome == "submitted",
              run$batch$summary$accepted_jobs == 1L,
              length(run$batch$accepted_jobs) == 1L,
              startsWith(run$batch$accepted_jobs[[1L]]$remote_id, "mock_job_"))
    fixture <- file.path(root, "unknown.json")
    unknown <- submit_scoring_batch(file.path(root, "unknown"), backend, mock_fixture = fixture)
    stopifnot(unknown$outcome == "partial", unknown$batch$summary$accepted_jobs == 0L,
              unknown$batch$summary$unresolved_operations == 1L)

    staged <- read_scoring_run(file.path(root, "lost"))
    refusal <- tryCatch(submit_scoring_batch(staged, backend), error = identity)
    stopifnot(staged$outcome == "unknown", is.null(staged$batch),
              inherits(refusal, "rubricllm_batch_submission_state_error"))
    recovered <- scoring_status(staged, backend)
    prepared <- read_scoring_run(staged$store)
    stopifnot(identical(recovered$run_id, staged$run_id), prepared$outcome == "prepared",
              identical(prepared$run_id, staged$run_id),
              identical(prepared$batch$summary, recovered$data$batch))
    refusal <- tryCatch(submit_scoring_batch(prepared, backend, deadline_seconds = 0), error = identity)
    stopifnot(inherits(refusal, "error"), grepl("deadline_seconds", conditionMessage(refusal), fixed = TRUE),
              identical(read_scoring_run(staged$store), prepared))
    restored <- submit_scoring_batch(prepared, backend, timeout = 120,
                                     deadline_seconds = 75.5, max_io_steps = 2048L)
    stopifnot(identical(restored$run_id, staged$run_id), restored$outcome == "submitted",
              restored$batch$summary$accepted_jobs == 1L)
    cat("Fresh R recovered the verified seal after a lost prepare response and submitted with custom bounds.\n")

    # Authoritative provider IDs are also in the backend-published audit cut.
    cli <- rubricLLM:::run_backend_process(backend$executable,
      c("results", "provenance", "--run", run$run_id, "--store", run$store, "--json"))
    stopifnot(cli$status == 0L)
    audit <- read_rubric_audit(jsonlite::parse_json(cli$stdout)$data$manifest_path)
    accepted <- audit$jobs[[1L]]
    stopifnot(identical(run$batch$accepted_jobs[[1L]],
                        list(shard_id = accepted$preparation$shard_id,
                             submission_id = accepted$submission_id, remote_id = accepted$remote_id)))
    cat("Installed mock submit retained the original accepted job and an unresolved create.\n")
    return(invisible(NULL))
  }

  stopifnot(phase == "reopen")
  for (name in c("mock", "unknown", "lost", "responses", "chat.completions", "messages",
                 "models.generate_content")) {
    run <- read_scoring_run(file.path(root, name))
    status <- scoring_status(run, backend)
    stopifnot(status$command == "batch status", identical(status$run_id, run$run_id),
              identical(status$data$batch, run$batch$summary))
  }
  for (name in c("mock", "unknown", "lost")) {
    run <- read_scoring_run(file.path(root, name))
    before <- scoring_status(run, backend)
    refusal <- tryCatch(submit_scoring_batch(run, backend), error = identity)
    stopifnot(inherits(refusal, "rubricllm_batch_submission_state_error"),
              identical(scoring_status(run, backend), before))
  }
  for (name in c("messages", "models.generate_content")) {
    refusal <- tryCatch(submit_scoring_batch(file.path(root, name), backend), error = identity)
    stopifnot(inherits(refusal, "rubricllm_scoring_batch_unsupported"))
  }
  cat("Fresh R verified the original Batch handles and refused repeated or unsupported dispatch.\n")
}

check_pending_batch_wait <- function(run, console, root) {
  fixture <- file.path(root, "delayed-collection.json")
  writeLines('{"schema_version":1,"delay_seconds":15}', fixture)
  receipt <- file.path(run$store, "run-handle.json")
  sealed <- readLines(receipt)
  started <- proc.time()[["elapsed"]]
  pending <- collect_scoring_batch(run, console, wait_seconds = 1.5,
                                   poll_interval_seconds = 37.25, mock_fixture = fixture)
  stopifnot(proc.time()[["elapsed"]] - started >= 1.5,
            identical(pending$status, "partial"), identical(attr(pending, "exit_status"), 3L),
            identical(attr(pending, "run"), run), identical(pending$run_id, run$run_id),
            pending$data$batch$accepted_jobs == 1L, pending$data$batch$missing_members == 2L,
            identical(readLines(receipt), sealed))

  script <- file.path(root, "interrupt-collection.R")
  writeLines(c(
    "library(rubricLLM)",
    "args <- commandArgs(TRUE)",
    "run <- read_scoring_run(args[[1L]])",
    "interrupted <- tryCatch(collect_scoring_batch(run, args[[2L]], wait_seconds = 300,",
    "  mock_fixture = args[[3L]]), rubricllm_scoring_interrupted = identity)",
    "stopifnot(inherits(interrupted, 'rubricllm_scoring_interrupted'),",
    "  identical(interrupted$command, 'batch collect'), identical(interrupted$run, run))"
  ), script)
  caller <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, run$store, console, fixture), stdout = "|", stderr = "|",
    cleanup_tree = TRUE)
  on.exit(caller$kill_tree())
  deadline <- proc.time()[["elapsed"]] + 15
  collecting <- FALSE
  while (caller$is_alive() && proc.time()[["elapsed"]] < deadline) {
    children <- ps::ps_children(ps::ps_handle(caller$get_pid()), recursive = TRUE)
    collecting <- any(vapply(children, function(child) {
      args <- tryCatch(ps::ps_cmdline(child), error = function(e) character())
      all(c(console, "collect", "--wait", "--wait-seconds", "300") %in% args) &&
        !("--help" %in% args)
    }, logical(1)))
    if (collecting) break
    Sys.sleep(0.05)
  }
  stopifnot(collecting, caller$signal(2L))
  caller$wait(10000)
  stopifnot(!caller$is_alive())
  if (!identical(caller$get_exit_status(), 0L)) stop(caller$read_all_error())
  stopifnot(identical(readLines(receipt), sealed))
  cat("Installed Batch wait returned pending and preserved its receipt on R interruption.\n")
}

check_reopened_batch_wait <- function(backend, console, root) {
  run <- read_scoring_run(file.path(root, "mock"))
  receipt <- file.path(run$store, "run-handle.json")
  sealed <- readLines(receipt)
  old <- tryCatch(collect_scoring_batch(run, backend, wait_seconds = 1), error = identity)
  stopifnot(inherits(old, "rubricllm_scoring_batch_unsupported"))

  invalid <- list(
    list(r = list(deadline_seconds = 0), cli = c("--deadline-seconds", "0"), category = "validation"),
    list(r = list(wait_seconds = 1, deadline_seconds = 30.5),
         cli = c("--wait-seconds", "1", "--deadline-seconds", "30.5"), category = "validation"),
    list(r = list(max_polls = 31L), cli = c("--max-polls", "31"), category = "validation"),
    list(r = list(max_io_steps = 0L), cli = c("--max-io-steps", "0"), category = "usage"),
    list(r = list(max_result_rows = 0L), cli = c("--max-result-rows", "0"), category = "usage")
  )
  collect_args <- c("batch", "collect", "--run", run$run_id, "--store", run$store, "--wait")
  for (probe in invalid) {
    refused <- tryCatch(do.call(collect_scoring_batch, c(list(run, console), probe$r)), error = identity)
    direct <- rubricLLM:::run_backend_process(console, c(collect_args, probe$cli, "--json"))
    stopifnot(inherits(refused, "error"), grepl(tail(names(probe$r), 1L), conditionMessage(refused),
                                              fixed = TRUE),
              identical(direct$status, 2L),
              identical(jsonlite::parse_json(direct$stdout)$error$category, probe$category))
  }
  no_rows <- collect_scoring_batch(run, console, deadline_seconds = 45.25, max_polls = 1L,
                                    max_io_steps = 1L)
  one_row <- collect_scoring_batch(run, console, deadline_seconds = 5.25, max_polls = 1L,
                                    max_io_steps = 1024L, max_result_rows = 1L)
  for (partial in list(no_rows, one_row)) {
    stopifnot(identical(partial$status, "partial"), identical(attr(partial, "exit_status"), 3L),
              identical(partial$run_id, run$run_id), identical(attr(partial, "run"), run),
              identical(partial$data$batch$accepted_jobs, 1L))
  }
  stopifnot(identical(no_rows$data$batch$missing_members, 2L),
            identical(one_row$data$batch$missing_members, 1L), identical(readLines(receipt), sealed))
  cat("Installed Batch pass bounds refused invalid controls and collected one row on the original job.\n")

  result <- collect_scoring_batch(run, console, poll_interval_seconds = 0.25)
  if (identical(result$status, "partial")) result <- collect_scoring_batch(run, console)
  stopifnot(identical(result$status, "ok"), result$data$batch$missing_members == 0L)
  ceiling <- collect_scoring_batch(run, console, wait_seconds = 86400, deadline_seconds = 30,
                                   max_polls = 1L, max_io_steps = 1024L, max_result_rows = 128L)
  stopifnot(identical(ceiling$status, "ok"), identical(ceiling$run_id, run$run_id),
            identical(attr(ceiling, "run"), run), identical(readLines(receipt), sealed))
  args <- c(collect_args, "--wait-seconds", "86400.01", "--json")
  above_ceiling <- rubricLLM:::run_backend_process(console, args)
  stopifnot(identical(above_ceiling$status, 2L),
            identical(jsonlite::parse_json(above_ceiling$stdout)$error$category, "validation"))

  audit <- rubricLLM:::run_backend_process(console,
    c("results", "provenance", "--run", run$run_id, "--store", run$store, "--json"))
  stopifnot(audit$status == 0L)
  jobs <- read_rubric_audit(jsonlite::parse_json(audit$stdout)$data$manifest_path)$jobs
  stopifnot(length(jobs) == 1L,
            identical(jobs[[1L]]$remote_id, run$batch$accepted_jobs[[1L]]$remote_id),
            identical(jobs[[1L]]$submission_id, run$batch$accepted_jobs[[1L]]$submission_id))
  refused <- tryCatch(submit_scoring_batch(run, backend), error = identity)
  stopifnot(inherits(refused, "rubricllm_batch_submission_state_error"))
  cat("Fresh R collected the original job, verified the 24-hour bound and refused duplicate submit.\n")
}
