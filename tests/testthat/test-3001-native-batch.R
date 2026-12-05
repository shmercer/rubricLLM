batch_test_spec <- function(provider = "mock", endpoint = "synthetic") {
  execution <- execution_spec(mode = "batch_native", grouping = "grouped")
  if (provider == "mock") {
    return(scoring_spec(provider, endpoint, "offline", "inputs/items.jsonl", "inputs/rubric.json",
                        2L, execution = execution))
  }
  scoring_spec(provider, endpoint, "offline", "inputs/items.jsonl", "inputs/rubric.json",
               execution = execution, prompt = prompt_spec(structured_output = "text"))
}

batch_test_response <- function(args, accepted = 0L, unresolved = 0L, run_id = "007",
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

test_that("typed Batch prepare and status keep the exact local identity", {
  root <- withr::local_tempdir(pattern = "batch caf\u00e9 & ")
  withr::local_dir(root)
  spec <- batch_test_spec()
  calls <- character()
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ..., timeout) {
      calls <<- c(calls, args[[2L]])
      store <- normalizePath("new store", winslash = "/", mustWork = TRUE)
      if (args[[2L]] == "prepare") {
        expect_identical(args, c("batch", "prepare", "--store", store,
                                "--config", file.path(store, "scoring.json"), "--json"))
        wire <- jsonlite::read_json(file.path(store, "scoring.json"))
        expect_identical(wire$schema_version, 2L)
        expect_identical(wire$input, file.path(getwd(), "inputs/items.jsonl"))
        expect_identical(wire$execution$grouping, "grouped")
        expect_identical(read_scoring_run(store)$outcome, "unknown")
      } else {
        expect_identical(args, c("batch", "status", "--run", "007", "--store", store, "--json"))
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
  expect_identical(scoring_status(prepared)$run_id, "007")
  expect_identical(calls, c("prepare", "status"))
  for (fun in list(resume_scoring, stop_scoring, cancel_scoring)) {
    expect_error(fun(prepared), class = "rubricllm_scoring_batch_unsupported")
  }
  expect_identical(calls, c("prepare", "status"))
})

test_that("a lost submit envelope leaves an unresolved claim across calls", {
  store <- file.path(withr::local_tempdir(), "store")
  submissions <- 0L
  local_mocked_bindings(
    rubricllm_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (args[[2L]] == "submit") {
        submissions <<- submissions + 1L
        expect_identical(args, c("batch", "submit", "--run", "007", "--store", store,
                                "--config", file.path(store, "scoring.json"), "--json"))
        expect_identical(read_scoring_run(store)$outcome, "unknown")
        expect_error(submit_scoring_batch(store), class = "rubricllm_batch_submission_state_error")
        return(list(status = 1L, stdout = "", stderr = "synthetic"))
      }
      batch_test_response(args, unresolved = if (submissions) 1L else 0L)
    }
  )
  prepared <- prepare_scoring_batch(batch_test_spec(), store)
  store <- prepared$store
  lost <- tryCatch(submit_scoring_batch(prepared), error = identity)
  expect_s3_class(lost, "rubricllm_backend_protocol_error")
  expect_identical(lost$run$run_id, "007")
  expect_identical(read_scoring_run(store)$outcome, "unknown")
  expect_identical(scoring_status(store)$data$batch$unresolved_operations, 1L)
  expect_error(submit_scoring_batch(prepared), class = "rubricllm_batch_submission_state_error")
  expect_identical(submissions, 1L)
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
    jobs <- list(schema_version = 1L, preparation = list(run_id = "007", shard_id = "001"),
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
      manifest = list(schema_version = 2L, kind = "native_batch_audit", run_id = "007",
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
