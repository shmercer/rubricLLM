# Called by the installed-backend check with the verified console and socket filter.
check_no_live_sentinels <- function(root) {
  for (file in fs::dir_ls(root, recurse = TRUE, type = "file", all = TRUE)) {
    raw <- readBin(file, "raw", n = as.integer(file.info(file)$size))
    stopifnot(!length(grepRaw("synthetic-live-", raw, fixed = TRUE)))
  }
}

# Export with the public CLI and retain the completeness metadata on import.
export_live_scoring <- function(run, backend) {
  result <- rubricLLM:::run_backend_process(backend$executable,
    c("results", "export", "--run", run$run_id, "--store", run$store, "--json"))
  stopifnot(result$status == 0L)
  envelope <- jsonlite::parse_json(result$stdout)
  control <- tempfile()
  on.exit(unlink(control))
  writeLines(result$stdout, control, useBytes = TRUE)
  read_rubric_results(envelope$artifacts$export, export = control)
}

export_live_audit <- function(run, backend, usage_only = FALSE) {
  result <- rubricLLM:::run_backend_process(backend$executable,
    c("results", "provenance", "--run", run$run_id, "--store", run$store, "--json"))
  stopifnot(result$status == 0L)
  read_rubric_audit(jsonlite::parse_json(result$stdout)$data$manifest_path,
                   usage_only = usage_only)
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
    result <- tryCatch(score_responses(..., backend = backend, timeout = 30), error = identity)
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
    rubric_trait("01", "Clarity", "", c(Low = 1, Mid = 3, High = 8)),
    rubric_trait("02", "Evidence", "", c(Low = 0, High = 7))))
  # Equal text at distinct source occurrences must still use separate requests.
  essays <- rep("  A synthetic caf\u00e9 example.\nSecond line.  ", 2L)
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
  minimal <- spec
  minimal$capture <- "minimal"
  stopifnot(identical(score_once(minimal, "minimal")$outcome, "completed"))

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
  grouped <- spec
  grouped$execution <- execution_spec("live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  partial <- score_once(grouped, "partial", mock_fixture = fixture)
  stopifnot(inherits(partial, "rubricllm_partial_run"), identical(partial$outcome, "partial"),
            identical(partial$run_status, "partial"), identical(partial$exit_status, 3L),
            identical(partial$counts$successful_results, 2L), identical(partial$counts$unsuccessful_results, 2L),
            identical(partial, read_scoring_run("partial")), partial$run_id != complete$run_id)

  missing <- spec
  missing$input <- "source files/absent.jsonl"
  failure <- score_once(missing, "failed")
  stopifnot(inherits(failure, "rubricllm_backend_command_error"), identical(failure$exit_status, 1L),
            identical(failure$category, "execution"), identical(failure$run$outcome, "failed"),
            is.null(failure$run$run_status), is.null(failure$run$counts), nzchar(failure$run$run_id),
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
  writeLines("configured-openai", marker)
  original <- score_once(unavailable, "unavailable")
  stopifnot(inherits(original, "rubricllm_backend_command_error"), original$exit_status == 1L,
            nzchar(original$run$run_id), identical(original$run, read_scoring_run("unavailable")),
            identical(Sys.getenv("OPENAI_API_KEY"), "synthetic-live-parent"),
            identical(Sys.getenv("GEMINI_API_KEY"), "synthetic-live-unrelated"),
            !any(grepl("synthetic-live-", capture.output(str(original)), fixed = TRUE)))
  unlink(marker)

  # Change only the reply after the real installed console writes the store.
  alter_receipt <- function(alter, score) {
    transport <- getFromNamespace("run_backend_process", "rubricLLM")
    assignInNamespace("run_backend_process", function(executable, args, ...) {
      response <- transport(executable, args, ...)
      if (identical(args[[1L]], "run")) alter(response) else response
    }, "rubricLLM")
    on.exit(assignInNamespace("run_backend_process", transport, "rubricLLM"))
    score()
  }
  malformed <- alter_receipt(function(response) {
    stopifnot(response$status == 0L, identical(response$stderr, ""))
    receipt <- jsonlite::parse_json(response$stdout)
    receipt$data$counts$pending_tasks <- 1L
    response$stdout <- jsonlite::toJSON(receipt, auto_unbox = TRUE, null = "null")
    response
  }, function() score_once(spec, "malformed"))
  stopifnot(inherits(malformed, "rubricllm_backend_protocol_error"),
            identical(malformed$run, read_scoring_run("malformed")),
            identical(malformed$run$outcome, "unknown"), is.null(malformed$run$run_id))

  uncertain_fixture <- "source files/uncertain fixture.json"
  writeLines('{"fixture_version":1,"transport":"timeout_before"}', uncertain_fixture)
  interrupted <- alter_receipt(function(response) {
    stopifnot(response$status == 3L, identical(response$stderr, ""))
    signalCondition(structure(list(), class = c("interrupt", "condition")))
  }, function() tryCatch(score_responses(spec, "interrupted", backend = backend, timeout = 30,
                                        mock_fixture = uncertain_fixture), interrupt = identity))
  stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
            is.null(interrupted$run$run_id), identical(interrupted$run$outcome, "unknown"),
            identical(interrupted$run, read_scoring_run("interrupted")))

  uncertain <- score_once(spec, "uncertain", mock_fixture = uncertain_fixture)
  stopifnot(identical(uncertain$outcome, "partial"), nzchar(uncertain$run_id),
            uncertain$counts$unresolved_submissions > 0L)

  accepted_fixture <- "source files/lost acknowledgement.json"
  writeLines('{"fixture_version":1,"transport":"timeout_after"}', accepted_fixture)
  accepted <- score_once(spec, "lost-acknowledgement", mock_fixture = accepted_fixture)
  stopifnot(identical(accepted$outcome, "partial"),
            accepted$counts$unresolved_submissions > 0L)

  export <- function(run) export_live_scoring(run, backend)
  success <- export(complete)
  attempts <- export(partial)
  stopifnot(identical(success$export$data$incomplete_source, FALSE),
            identical(attempts$export$data$incomplete_source, TRUE),
            all(success$results$status == "complete"),
            identical(sort(unique(attempts$results$item_id)), c("007", "009")),
            identical(attempts$results$status[attempts$results$trait_id == "02"], c("invalid", "invalid")),
            all(is.na(attempts$results$primary_score[attempts$results$status == "invalid"])),
            all(vapply(attempts$results$probabilities[attempts$results$status == "invalid"], is.null, logical(1))))
  baseline <- success$results
  stopifnot(all(baseline$mode == "live"), length(unique(baseline$request_uid)) == 4L,
            length(unique(baseline$attempt_id)) == 4L)

  check_bulk_scoring(spec, backend, score_once, export)

  check_no_live_sentinels(root)
  cat("Live R scoring: complete, partial, failure, malformed receipt and scoped configured credentials.\n")
}

check_bulk_scoring <- function(spec, backend, score_once, export) {
  spec$execution <- execution_spec(
    mode = "bulk_live", concurrency = 2L, bulk_limits = list(requests_per_minute = 120L),
    request_grouping = list(mode = "auto", max_questions_per_request = 2L)
  )
  baseline <- spec
  baseline$execution$request_grouping <- NULL
  one <- plan_scoring(baseline, backend)$data
  grouped <- plan_scoring(spec, backend)$data
  stopifnot(one$logical_tasks == 4L, one$requests == 4L,
            grouped$logical_tasks == 4L, grouped$requests == 2L)
  preview <- preview_scoring(spec, "007", backend = backend)$data
  stopifnot(identical(vapply(preview$questions, `[[`, "", "trait_id"), c("01", "02")))

  # Preflight the requested mode on production routes without calling them.
  # An unsupported production token limit must not be converted to live or
  # silently dropped. Exercise the same rejection through one actual run call.
  for (route in list(c("openai", "decisions", "gpt-6-luna"),
                     c("gemini", "decisions", "gemini-decision-1"),
                     c("typesafe", "systemone", "jev-1.14.0"))) {
    production <- spec
    production$provider <- route[[1L]]
    production$endpoint <- route[[2L]]
    production$model <- route[[3L]]
    stopifnot(isTRUE(validate_scoring(production, backend)$data$valid))
    production$execution$bulk_limits$tokens_per_minute <- 100000L
    rejected <- validate_scoring(production, backend)
    stopifnot(identical(rejected$data$valid, FALSE), attr(rejected, "exit_status") == 2L,
              "execution.bulk_limits.tokens_per_minute" %in%
                vapply(rejected$data$issues, `[[`, "", "field"))
    if (production$provider == "openai") {
      failure <- score_once(production, "unsupported-bulk")
      stopifnot(inherits(failure, "rubricllm_backend_command_error"), failure$exit_status == 2L,
                identical(failure$category, "unsupported_capability"), is.null(failure$run$run_id),
                identical(failure$run$outcome, "failed"), identical(failure$run$mode, "bulk_live"),
                identical(read_scoring_run("unsupported-bulk"), failure$run))
    }
  }

  fixture <- "source files/bulk fixture.json"
  writeLines(paste0('{"fixture_version":1,"members":{"02":{"outcome":"invalid_distribution"}},',
                    '"usage":{"usage_source":"synthetic.reported_usage","input_tokens":10,',
                    '"output_tokens":4,"reported_cost":{"amount":"0.125","currency":"USD",',
                    '"source":"synthetic.reported_cost"}}}'), fixture)
  run <- score_once(spec, "bulk", mock_fixture = fixture)
  stopifnot(inherits(run, "rubricllm_partial_run"), identical(run$mode, "bulk_live"),
            identical(run, read_scoring_run("bulk")), identical(run$counts$attempts, 2L),
            identical(run$counts$successful_results, 2L), identical(run$counts$unsuccessful_results, 2L))
  exported <- export(run)
  scores <- exported$results
  valid <- scores$status == "complete"
  stopifnot(isTRUE(exported$export$data$incomplete_source),
            nrow(scores) == 4L, all(scores$mode == "bulk_live"),
            identical(sort(unique(scores$item_id)), c("007", "009")),
            identical(sort(unique(scores$trait_id)), c("01", "02")),
            all(lengths(split(scores$request_uid, scores$item_id)) == 2L),
            all(lengths(lapply(split(scores$request_uid, scores$item_id), unique)) == 1L),
            length(unique(scores$request_uid)) == 2L, length(unique(scores$task_id)) == 4L,
            all(scores$trait_id[valid] == "01"), all(scores$status[!valid] == "invalid"),
            all(scores$primary_score_kind[valid] == "expected"),
            identical(scores$resolved_levels[[which(valid)[1L]]]$numeric_value, c(1, 3, 8)),
            all(vapply(scores$probabilities[valid], function(p) {
              identical(names(p), c("Low", "Mid", "High"))
            }, logical(1))),
            all(is.finite(scores$expected_value[valid])),
            all(is.na(scores$primary_score[!valid])),
            all(vapply(scores$probabilities[!valid], is.null, logical(1))),
            all(is.na(scores$input_tokens)), all(is.na(scores$output_tokens)))

  audit <- export_live_audit(run, backend)
  physical_ids <- vapply(audit$physical, function(row) row$identity$submission_id, "")
  question_ids <- vapply(audit$questions, function(row) row$identity$submission_id, "")
  source_ids <- vapply(audit$questions, `[[`, "", "source_record_id")
  task_ids <- vapply(audit$questions, function(row) row$question$task_id, "")
  totals <- audit$manifest$totals
  stopifnot(identical(audit$manifest$run_id, run$run_id),
            identical(totals$known_invocations, 2L), identical(totals$physical_requests, 2L),
            identical(totals$logical_tasks, 4L), identical(audit$manifest$usage_high_water_mark, 2L),
            identical(totals$input_tokens, 20L), identical(totals$output_tokens, 8L),
            isTRUE(all.equal(totals$cost, 0.25)),
            length(physical_ids) == 2L, !anyDuplicated(physical_ids),
            setequal(question_ids, physical_ids), all(table(question_ids) == 2L),
            identical(sort(task_ids), sort(scores$task_id)),
            all(lengths(lapply(split(source_ids, question_ids), unique)) == 1L),
            all(vapply(audit$physical, function(row) {
              identical(row$reservation$receipt$requests, 1L) &&
                identical(row$selected_usage$invocation_kind, "managed_bulk_live") &&
                identical(row$selected_usage$input_tokens, 10L) &&
                identical(row$selected_usage$output_tokens, 4L)
            }, logical(1))),
            !anyDuplicated(vapply(audit$physical, function(row) row$reservation$event_seq, 0L)))
  usage <- scoring_usage(audit)
  stopifnot(nrow(usage) == 2L, identical(usage$submission_id, physical_ids),
            all(usage$n_score_slots == 2L), all(usage$invocation_evidence == "known"),
            setequal(unlist(usage$task_ids), scores$task_id),
            nrow(merge(scores, usage, by = c("run_id", "request_uid", "attempt_id"))) == 4L,
            sum(usage$input_tokens) == totals$input_tokens,
            sum(usage$output_tokens) == totals$output_tokens, all(is.na(usage$total_tokens)),
            all(usage$reported_cost_amount == "0.125"), all(usage$reported_cost_currency == "USD"),
            sum(as.numeric(usage$reported_cost_amount)) == totals$cost)
  cat("Managed bulk-live: 4 singleton requests planned; 2 grouped physical requests, 4 typed attempts and 2 usage records. Production token caps rejected.\n")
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
            identical(status$data$decisions$known_invocations, resumed$data$decisions$known_invocations),
            identical(status$data$submission_certainty, resumed$data$submission_certainty))
  failed <- scoring_status(failure, backend)
  stopifnot(identical(failed$status, "ok"), identical(failed$run_id, failure$run_id))

  accepted <- read_scoring_run(file.path(root, "lost-acknowledgement"))
  partial_audit <- export_live_audit(accepted, backend)
  recovered <- resume_scoring(accepted, backend,
                              mock_fixture = file.path(root, "source files", "lost acknowledgement.json"))
  stopifnot(identical(recovered$run_id, accepted$run_id),
            identical(recovered$run_status, "completed"),
            identical(recovered$data$attempts, accepted$counts$attempts),
            identical(recovered$data$unresolved_submissions, 0L),
            identical(recovered$data$successful_results, 4L))
  full_audit <- export_live_audit(accepted, backend)
  partial_usage <- scoring_usage(partial_audit)
  full_usage <- scoring_usage(full_audit)
  stopifnot(partial_audit$manifest$result_high_water_mark == 0L,
            full_audit$manifest$result_high_water_mark == 4L,
            identical(partial_usage$submission_id, full_usage$submission_id),
            sum(full_usage$n_score_slots) == 4L,
            all(is.na(full_usage$input_tokens)), all(is.na(full_usage$reported_cost_amount)),
            inherits(tryCatch(scoring_usage(list(partial_audit, full_audit)), error = identity),
                     "error"))

  interrupted <- read_scoring_run(file.path(root, "interrupted"))
  stopifnot(identical(interrupted$outcome, "unknown"), is.null(interrupted$run_id))
  candidate <- scoring_status(interrupted, backend)
  inspection <- candidate$candidate_status
  stopifnot(identical(candidate$candidate_run_id, inspection$run_id),
            inspection$data$submission_certainty$unknown > 0L)
  fixture <- file.path(root, "source files", "uncertain fixture.json")
  receipts <- file.path(probe, "launches")
  malformed <- read_scoring_run(file.path(root, "malformed"))
  candidate <- scoring_status(malformed, backend)$candidate_status
  stopifnot(identical(candidate$run_status, "completed"), candidate$data$attempts == 4L)
  launches <- length(readLines(receipts))
  blocked_resume <- tryCatch(resume_scoring(interrupted, backend, mock_fixture = fixture),
                             error = identity)
  blocked_stop <- tryCatch(stop_scoring(interrupted, backend), error = identity)
  blocked_malformed <- tryCatch(resume_scoring(malformed, backend), error = identity)
  stopifnot(inherits(blocked_resume, "rubricllm_run_identity_error"),
            inherits(blocked_stop, "rubricllm_run_identity_error"),
            inherits(blocked_malformed, "rubricllm_run_identity_error"),
            identical(launches, length(readLines(receipts))),
            identical(read_scoring_run(interrupted$store), interrupted))

  uncertain <- read_scoring_run(file.path(root, "uncertain"))
  before <- scoring_status(uncertain, backend)
  stopifnot(identical(before$run_id, uncertain$run_id),
            before$data$unresolved_submissions > 0L, identical(before$data$results, 0L))
  still_uncertain <- resume_scoring(uncertain, backend, mock_fixture = fixture)
  stopifnot(identical(still_uncertain$status, "partial"),
            identical(still_uncertain$run_id, before$run_id),
            identical(still_uncertain$data$attempts, before$data$attempts),
            identical(still_uncertain$data$submission_certainty, before$data$submission_certainty),
            identical(still_uncertain$data$unresolved_submissions, before$data$unresolved_submissions))
  stopped <- stop_scoring(uncertain, backend)
  stopifnot(identical(stopped$command, "runs cancel"), identical(stopped$run_id, before$run_id),
            identical(stopped$run_status, "cancelled"),
            identical(stopped$data$submission_certainty, before$data$submission_certainty))
  # The unsupported live remote operation must never launch the console.
  launches <- length(readLines(receipts))
  unsupported <- tryCatch(cancel_scoring(uncertain), error = identity)
  stopifnot(inherits(unsupported, "rubricllm_scoring_cancel_unsupported"),
            identical(launches, length(readLines(receipts))))
  after <- resume_scoring(uncertain, backend, mock_fixture = fixture)
  stopifnot(identical(after$status, "partial"), identical(after$run_id, before$run_id),
            identical(after$run_status, "cancelled"),
            identical(after$data$attempts, before$data$attempts),
            identical(after$data$unresolved_submissions, before$data$unresolved_submissions),
            identical(after$data$results, before$data$results),
            identical(read_scoring_run(uncertain$store), uncertain))

  bulk <- read_scoring_run(file.path(root, "bulk"))
  status <- scoring_status(bulk, backend)
  resumed <- resume_scoring(bulk, backend, mock_fixture = file.path(root, "source files", "bulk fixture.json"))
  stopifnot(identical(bulk$mode, "bulk_live"), inherits(bulk, "rubricllm_partial_run"),
            identical(status$run_id, bulk$run_id), identical(resumed$run_id, bulk$run_id),
            identical(resumed$status, "partial"), identical(resumed$data$attempts, 2L),
            identical(resumed$data$decisions$known_invocations, 2L),
            identical(resumed$data$decisions$input_tokens, 20L),
            identical(read_scoring_run(bulk$store), bulk))
  # At this pin, a grouped managed bulk-live subset retry can commit an
  # operation and stall before recording a result. Refuse it before dispatch.
  launches <- length(readLines(receipts))
  bulk_retry <- tryCatch(resume_scoring(bulk, backend, retry_task_ids = "007", retry_id = "008"),
                         error = identity)
  stopifnot(inherits(bulk_retry, "rubricllm_scoring_retry_unsupported"),
            identical(bulk_retry$run, bulk), identical(length(readLines(receipts)), launches))
  check_explicit_retry(partial, backend, file.path(root, "source files", "partial fixture.json"))
  check_frozen_resume(complete, read_scoring_run(file.path(root, "minimal")), backend,
                      file.path(root, "source files", "responses.jsonl"),
                      file.path(root, "source files", "rubric.json"))

  # The startup probe in the actual CLI checks resume only sees the selected
  # explicit key, and each local status command starts with zero provider keys.
  marker <- file.path(probe, "live-handoff")
  writeLines("openai", marker)
  on.exit(unlink(marker))
  Sys.setenv(OPENAI_API_KEY = "synthetic-live-parent", GEMINI_API_KEY = "synthetic-live-unrelated")
  unavailable <- read_scoring_run(file.path(root, "unavailable"))
  launches <- length(readLines(receipts))
  retry <- tryCatch(
    resume_scoring(unavailable, backend, api_key = "synthetic-live-child-only",
                   retry_task_ids = "007", retry_id = "008"),
    error = identity
  )
  stopifnot(inherits(retry, "rubricllm_scoring_retry_unsupported"),
            identical(retry$run, unavailable), identical(length(readLines(receipts)), launches))
  cat("OpenAI Decisions explicit retry was refused without launching the installed console.\n")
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
  cat("Fresh R process: candidate stayed read-only; saved IDs supported same-run recovery and local stop; scoped resume rejection.\n")
}

check_explicit_retry <- function(run, backend, fixture) {
  before <- export_live_scoring(run, backend)$results
  failed <- before$task_id[before$status == "invalid"]
  selected <- before$task_id[before$status == "invalid" & before$item_id == "007"]
  completed <- before$task_id[before$status == "complete" & before$item_id == "009"]
  attempt <- function(tasks, id, allow_completed) {
    resume_scoring(run, backend, mock_fixture = fixture, timeout = 30,
                   retry_task_ids = tasks, retry_id = id, allow_completed = allow_completed)
  }
  reject <- function(tasks, id, allow_completed = FALSE) {
    result <- tryCatch(attempt(tasks, id, allow_completed), error = identity)
    stopifnot(inherits(result, "rubricllm_backend_command_error"), result$exit_status == 2L,
              identical(result$category, "validation"), identical(result$response$run_id, run$run_id))
    result$response$data
  }
  stopifnot(length(selected) == 1L, length(completed) == 1L, length(failed) == 2L,
            identical(reject(failed, "006")$retry_operations, 0L),
            identical(reject(completed, "008")$retry_operations, 0L))
  retry <- attempt(selected, "007", FALSE)
  audit <- export_live_audit(run, backend)
  usage <- scoring_usage(audit)
  repeated <- attempt(selected, "007", FALSE)
  repeated_usage <- scoring_usage(export_live_audit(run, backend, usage_only = TRUE))
  stopifnot(identical(retry$run_id, run$run_id), identical(retry$status, "partial"),
            identical(retry$data$retry_operation_id, "007"), identical(retry$data$retry_operations, 1L),
            identical(retry$data$attempts, 3L), identical(repeated$data$attempts, retry$data$attempts),
            identical(repeated$data$retry_operation_id, retry$data$retry_operation_id),
            identical(reject(completed, "007", TRUE)$retry_operations, 1L))

  after <- export_live_scoring(run, backend)$results
  added <- after[!after$attempt_id %in% before$attempt_id, ]
  stopifnot(nrow(after) == nrow(before) + 1L, nrow(added) == 1L, all(before$attempt_id %in% after$attempt_id),
            identical(added$task_id, selected),
            identical(added$request_uid, before$request_uid[before$task_id == selected]),
            identical(added$status, "invalid"), is.na(added$primary_score),
            is.null(added$probabilities[[1L]]))
  retry_rows <- usage[usage$request_uid == added$request_uid, ]
  stopifnot(audit$manifest$totals$physical_requests == 2L,
            audit$manifest$totals$known_invocations == 3L,
            nrow(usage) == 3L, nrow(retry_rows) == 2L,
            !anyDuplicated(usage$submission_id), sum(usage$n_score_slots) == 5L,
            length(unique(unlist(usage$task_ids))) == 4L,
            identical(retry_rows$task_ids[[match(added$attempt_id, retry_rows$attempt_id)]], selected),
            identical(usage[names(usage) != "bundle_id"], repeated_usage[names(usage) != "bundle_id"]))
  authorized <- attempt(completed, "008", TRUE)
  stopifnot(identical(authorized$data$retry_operation_id, "008"),
            identical(authorized$data$retry_operations, 2L), identical(authorized$data$attempts, 4L),
            identical(read_scoring_run(run$store), run))
  cat("Explicit V4 live retry: one original request, exact task membership, idempotent retry ID and retained attempts.\n")
}

check_frozen_resume <- function(full, minimal, backend, input, rubric) {
  config <- file.path(full$store, "scoring.json")
  recover <- function() {
    reopened <- resume_scoring(full, backend, use_frozen_snapshot = TRUE)
    stopifnot(identical(reopened$run_id, full$run_id), identical(reopened$status, "ok"),
              identical(reopened$data$attempts, full$counts$attempts),
              identical(read_scoring_run(full$store), full))
  }
  local({
    hidden_rubric <- paste0(rubric, ".moved")
    original_config <- readLines(config)
    stopifnot(file.rename(rubric, hidden_rubric), file.exists(input), !file.exists(rubric))
    on.exit(stopifnot(file.rename(hidden_rubric, rubric)))
    recover()
    stopifnot(identical(readLines(config), original_config))
  })
  cat("Frozen V4 live recovery restored the sealed config with scoring.json present and its referenced rubric absent.\n")

  hidden_input <- paste0(input, ".moved")
  stopifnot(file.rename(input, hidden_input))
  on.exit(stopifnot(file.rename(hidden_input, input)))
  refuse <- function(run, frozen) {
    result <- tryCatch(resume_scoring(run, backend, use_frozen_snapshot = frozen), error = identity)
    stopifnot(inherits(result, "rubricllm_backend_command_error"), result$exit_status == 1L,
              identical(result$category, "execution"), identical(result$response$run_id, run$run_id))
  }
  refuse(full, FALSE)
  refuse(minimal, TRUE)
  hidden_config <- paste0(config, ".moved")
  stopifnot(file.rename(config, hidden_config))
  on.exit(stopifnot(file.rename(hidden_config, config)), add = TRUE)
  recover()
  cat("Frozen V4 live recovery used the original full capture; minimal capture still required the original source.\n")
}
