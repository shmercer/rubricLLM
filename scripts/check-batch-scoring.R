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
  for (name in c("mock", "unknown", "responses", "chat.completions", "messages",
                 "models.generate_content")) {
    run <- read_scoring_run(file.path(root, name))
    status <- scoring_status(run, backend)
    stopifnot(status$command == "batch status", identical(status$run_id, run$run_id),
              identical(status$data$batch, run$batch$summary))
  }
  for (name in c("mock", "unknown")) {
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
