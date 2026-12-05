# Called by the installed-backend check with the verified console and socket filter.
check_no_live_sentinels <- function(root) {
  for (file in fs::dir_ls(root, recurse = TRUE, type = "file", all = TRUE)) {
    raw <- readBin(file, "raw", n = as.integer(file.info(file)$size))
    stopifnot(!length(grepRaw("synthetic-live-", raw, fixed = TRUE)))
  }
}

check_live_scoring <- function(backend, probe) {
  force(backend)
  root <- file.path(Sys.getenv("HOME"), "live caf\u00e9 & scope")
  dir.create(root, mode = "0700")
  previous <- setwd(root)
  on.exit(setwd(previous))
  marker <- file.path(probe, "live-handoff")
  on.exit(unlink(marker), add = TRUE)
  receipts <- file.path(probe, "launches")
  launches <- function() length(readLines(receipts))
  score_once <- function(...) {
    before <- launches()
    result <- tryCatch(score_responses(..., backend = backend), error = identity)
    # One credential-free version probe and one scoring process for all inputs.
    count <- launches() - before
    if (count != 2L) {
      detail <- if (inherits(result, "error")) conditionMessage(result) else result$outcome
      stop(sprintf("Expected two console launches, saw %d. Scoring returned %s", count, detail),
           call. = FALSE)
    }
    result
  }

  dir.create("source files")
  rubric <- rubric_spec("001", "Synthetic writing", list(
    rubric_trait("01", "Clarity", "", c(Low = 0, High = 3)),
    rubric_trait("02", "Evidence", "", c(Low = 0, High = 7))))
  essays <- c("  A synthetic caf\u00e9 example.\nSecond line.  ", "Another synthetic response.")
  records <- lapply(seq_along(essays), function(i) {
    jsonlite::toJSON(list(schema_version = 1L, item_id = c("007", "009")[[i]], text = essays[[i]]),
                     auto_unbox = TRUE)
  })
  writeLines(unlist(records), "source files/responses.jsonl", useBytes = TRUE)
  write_rubric(rubric, "source files/rubric.json")
  spec <- scoring_spec("mock", "synthetic", "offline-live", "source files/responses.jsonl",
                       "source files/rubric.json", 4L, execution = execution_spec(mode = "live"))
  complete <- score_once(spec, "complete")
  stopifnot(inherits(complete, "rubricllm_run"), identical(complete$outcome, "completed"),
            identical(complete$run_status, "completed"), identical(complete$exit_status, 0L),
            identical(complete$counts$completed_tasks, 4L), identical(complete, read_scoring_run("complete")))

  # These inert credentials stay in the parent during a mock run.
  keys <- Sys.getenv(c("OPENAI_API_KEY", "GEMINI_API_KEY"), unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(keys)[is.na(keys)])
    if (any(!is.na(keys))) do.call(Sys.setenv, as.list(keys[!is.na(keys)]))
  }, add = TRUE)
  Sys.setenv(OPENAI_API_KEY = "synthetic-live-parent", GEMINI_API_KEY = "synthetic-live-unrelated")
  writeLines("mock", marker)
  fixture <- "source files/partial fixture.json"
  writeLines('{"fixture_version":1,"members":{"02":{"outcome":"invalid_distribution"}}}', fixture)
  partial <- score_once(spec, "partial", mock_fixture = fixture)
  stopifnot(inherits(partial, "rubricllm_partial_run"), identical(partial$outcome, "partial"),
            identical(partial$run_status, "partial"), identical(partial$exit_status, 3L),
            identical(partial$counts$successful_results, 2L), identical(partial$counts$unsuccessful_results, 2L),
            identical(partial, read_scoring_run("partial")), partial$run_id != complete$run_id)

  missing <- spec
  missing$input <- "source files/absent.jsonl"
  failure <- score_once(missing, "failed")
  stopifnot(inherits(failure, "rubricllm_backend_command_error"), identical(failure$exit_status, 1L),
            identical(failure$category, "execution"), identical(failure$run$outcome, "failed"),
            identical(failure$run$run_status, "created"), nzchar(failure$run$run_id),
            identical(failure$run, read_scoring_run("failed")))

  # Responses is invalid for RunSpec V4. The installed backend rejects this
  # configuration before credential resolution, provider construction or requests.
  rejected <- spec
  rejected$provider <- "openai"
  rejected$endpoint <- "responses"
  writeLines("openai", marker)
  error <- score_once(rejected, "rejected", api_key = "synthetic-live-child-only")
  stopifnot(inherits(error, "rubricllm_backend_command_error"), identical(error$exit_status, 2L),
            identical(error$category, "validation"), is.null(error$run$run_id),
            identical(error$run, read_scoring_run("rejected")),
            identical(Sys.getenv("OPENAI_API_KEY"), "synthetic-live-parent"),
            identical(Sys.getenv("GEMINI_API_KEY"), "synthetic-live-unrelated"),
            !any(grepl("synthetic-live-", capture.output(str(error)), fixed = TRUE)))

  # Create a durable ID on the original route, but fail on the absent source
  # before executing any provider work. Recovery hits the same source barrier.
  unavailable <- missing
  unavailable$provider <- "openai"
  unavailable$endpoint <- "decisions"
  unavailable$model <- "gpt-6-luna"
  original <- score_once(unavailable, "unavailable", api_key = "synthetic-live-child-only")
  stopifnot(inherits(original, "rubricllm_backend_command_error"), nzchar(original$run$run_id))
  unlink(marker)

  # Discard the R-side receipt after a real synthetic command returns. This
  # simulates interruption between the durable backend write and R recording
  # the response. Keep the CLI's original ID separately as confirmation evidence.
  lose_receipt <- function() {
    transport <- getFromNamespace("run_backend_credential_process", "rubricLLM")
    assignInNamespace("run_backend_credential_process", function(...) {
      response <- transport(...)
      stopifnot(identical(response$status, 3L))
      envelope <- jsonlite::parse_json(response$stdout)
      writeLines(envelope$run_id, "interrupted-cli-id")
      signalCondition(structure(list(), class = c("interrupt", "condition")))
    }, "rubricLLM")
    on.exit(assignInNamespace("run_backend_credential_process", transport, "rubricLLM"))
    tryCatch(score_responses(spec, "interrupted", backend = backend,
                             mock_fixture = "source files/uncertain fixture.json"),
             interrupt = identity)
  }
  writeLines('{"fixture_version":1,"transport":"timeout_before"}', "source files/uncertain fixture.json")
  interrupted <- lose_receipt()
  stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
            is.null(interrupted$run$run_id), identical(interrupted$run$outcome, "unknown"),
            identical(interrupted$run, read_scoring_run("interrupted")))

  accepted_fixture <- "source files/lost acknowledgement.json"
  writeLines('{"fixture_version":1,"transport":"timeout_after"}', accepted_fixture)
  accepted <- score_once(spec, "lost-acknowledgement", mock_fixture = accepted_fixture)
  stopifnot(identical(accepted$outcome, "partial"),
            accepted$counts$unresolved_submissions > 0L)

  # Export is a separate, credential-free public CLI operation on the same store.
  # Read both exports with the public R result reader and exercise completeness
  # and the scientific treatment of unsuccessful observations.
  export <- function(run) {
    result <- rubricLLM:::run_backend_process(backend$executable,
      c("results", "export", "--run", run$run_id, "--store", run$store, "--json"))
    stopifnot(result$status == 0L)
    envelope <- jsonlite::parse_json(result$stdout)
    control <- tempfile(tmpdir = root)
    writeLines(result$stdout, control, useBytes = TRUE)
    read_rubric_results(envelope$artifacts$export, export = control)
  }
  success <- export(complete)
  attempts <- export(partial)
  stopifnot(identical(success$export$data$incomplete_source, FALSE),
            identical(attempts$export$data$incomplete_source, TRUE),
            all(success$results$status == "complete"),
            identical(sort(unique(attempts$results$item_id)), c("007", "009")),
            identical(attempts$results$status[attempts$results$trait_id == "02"], c("invalid", "invalid")),
            all(is.na(attempts$results$primary_score[attempts$results$status == "invalid"])),
            all(vapply(attempts$results$probabilities[attempts$results$status == "invalid"], is.null, logical(1))))

  check_no_live_sentinels(root)
  cat("Live R scoring: four completed tasks, mixed partial outcomes, retained failure and scoped validation rejection.\n")
}

reopen_live_scoring <- function(backend, probe) {
  root <- file.path(Sys.getenv("HOME"), "live caf\u00e9 & scope")
  stopifnot(Sys.getenv("OPENAI_API_KEY") == "", Sys.getenv("GEMINI_API_KEY") == "")
  partial <- read_scoring_run(file.path(root, "partial"))
  failure <- read_scoring_run(file.path(root, "failed"))
  stopifnot(inherits(partial, "rubricllm_partial_run"), nzchar(partial$run_id),
            identical(partial$counts$unsuccessful_results, 2L),
            identical(failure$outcome, "failed"), nzchar(failure$run_id),
            partial$run_id != failure$run_id)
  complete <- read_scoring_run(file.path(root, "complete"))
  status <- scoring_status(complete, backend)
  resumed <- resume_scoring(complete, backend)
  stopifnot(identical(complete$run_id, status$run_id), identical(status$run_id, resumed$run_id),
            identical(resumed$status, "ok"), identical(resumed$run_status, "completed"),
            identical(status$data$attempts, resumed$data$attempts),
            identical(status$data$submission_certainty, resumed$data$submission_certainty))
  failed <- scoring_status(failure, backend)
  stopifnot(identical(failed$status, "ok"), identical(failed$run_id, failure$run_id))

  accepted <- read_scoring_run(file.path(root, "lost-acknowledgement"))
  recovered <- resume_scoring(accepted, backend,
                              mock_fixture = file.path(root, "source files", "lost acknowledgement.json"))
  stopifnot(identical(recovered$run_id, accepted$run_id),
            identical(recovered$run_status, "completed"),
            identical(recovered$data$attempts, accepted$counts$attempts),
            identical(recovered$data$unresolved_submissions, 0L),
            identical(recovered$data$successful_results, 4L))

  interrupted <- read_scoring_run(file.path(root, "interrupted"))
  stopifnot(identical(interrupted$outcome, "unknown"), is.null(interrupted$run_id))
  candidate <- scoring_status(interrupted, backend)
  original_id <- readLines(file.path(root, "interrupted-cli-id"))
  stopifnot(identical(candidate$candidate_run_id, original_id))
  before <- candidate$candidate_status
  fixture <- file.path(root, "source files", "uncertain fixture.json")
  stopifnot(nzchar(before$run_id), before$data$submission_certainty$unknown > 0L,
            before$data$unresolved_submissions > 0L, identical(before$data$results, 0L))
  receipts <- file.path(probe, "launches")
  launches <- length(readLines(receipts))
  unconfirmed <- tryCatch(resume_scoring(interrupted, backend, mock_fixture = fixture),
                         error = identity)
  stopifnot(inherits(unconfirmed, "rubricllm_run_identity_error"),
            identical(launches, length(readLines(receipts))))
  recovered <- resume_scoring(interrupted, backend, mock_fixture = fixture,
                              confirm_run_id = original_id)
  stopifnot(identical(recovered$status, "partial"), identical(recovered$run_id, before$run_id),
            identical(recovered$data$attempts, before$data$attempts),
            identical(recovered$data$submission_certainty, before$data$submission_certainty))
  stopped <- stop_scoring(interrupted, backend, confirm_run_id = original_id)
  stopifnot(identical(stopped$command, "runs cancel"), identical(stopped$run_id, before$run_id),
            identical(stopped$run_status, "cancelled"),
            identical(stopped$data$submission_certainty, before$data$submission_certainty))
  # The unsupported live remote operation must never launch the console.
  launches <- length(readLines(receipts))
  unsupported <- tryCatch(cancel_scoring(interrupted), error = identity)
  stopifnot(inherits(unsupported, "rubricllm_scoring_cancel_unsupported"),
            identical(launches, length(readLines(receipts))))
  after <- resume_scoring(interrupted, backend, mock_fixture = fixture,
                          confirm_run_id = original_id)
  stopifnot(identical(after$run_id, before$run_id), identical(after$run_status, "cancelled"),
            identical(after$data$attempts, before$data$attempts),
            identical(after$data$unresolved_submissions, before$data$unresolved_submissions),
            identical(after$data$results, before$data$results),
            identical(read_scoring_run(interrupted$store), interrupted))

  # The startup probe in the actual CLI checks resume only sees the selected
  # explicit key, and each local status command starts with zero provider keys.
  marker <- file.path(probe, "live-handoff")
  writeLines("openai", marker)
  on.exit(unlink(marker))
  Sys.setenv(OPENAI_API_KEY = "synthetic-live-parent", GEMINI_API_KEY = "synthetic-live-unrelated")
  unavailable <- read_scoring_run(file.path(root, "unavailable"))
  status <- scoring_status(unavailable, backend)
  rejected <- tryCatch(resume_scoring(unavailable, backend, api_key = "synthetic-live-child-only"),
                       error = identity)
  stopifnot(inherits(rejected, "rubricllm_backend_command_error"),
            identical(status$run_id, unavailable$run_id),
            identical(rejected$run$run_id, unavailable$run_id),
            identical(Sys.getenv("OPENAI_API_KEY"), "synthetic-live-parent"),
            identical(Sys.getenv("GEMINI_API_KEY"), "synthetic-live-unrelated"),
            !any(grepl("synthetic-live-", capture.output(str(rejected)), fixed = TRUE)))
  check_no_live_sentinels(root)
  cat("Fresh R process: original accepted results recovered, candidate confirmed from original CLI evidence, unresolved submission preserved through stop and resume, scoped resume rejection.\n")
}
