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
  commands <- function() readLines(file.path(probe, "scoring-commands"))
  score_once <- function(spec, run_dir, ..., identity_probe = TRUE, project_probe = FALSE) {
    before <- length(readLines(receipts))
    result <- tryCatch(score_responses(spec, run_dir, ..., backend = backend, timeout = 30), error = identity)
    expected <- c(if (project_probe) c("--version", "--capabilities", "--version",
                                    "installed-identity --managed --json", "installed-identity --json"),
                  "--version", if (identity_probe) "installed-identity --json",
                  "--version", "installed-identity --managed --json",
                  "run --json --scoring-receipt")
    observed <- commands()
    observed <- observed[seq_along(observed) > before]
    if (!identical(observed, expected)) {
      detail <- if (inherits(result, "error")) conditionMessage(result) else result$outcome
      stop(sprintf("%s: expected [%s], observed [%s]. Scoring returned %s",
                   run_dir, paste(expected, collapse = ", "), paste(observed, collapse = ", "), detail),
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
  error <- score_once(rejected, "rejected", api_key = "synthetic-live-child-only", identity_probe = FALSE)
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
  original <- score_once(unavailable, "unavailable", project_probe = TRUE)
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
  cat("Live R scoring: exact local probe commands and one typed scoring launch per case.\n")
  cat("Complete, partial, failure, malformed receipt and scoped configured credentials verified.\n")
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
      failure <- score_once(production, "unsupported-bulk", project_probe = TRUE)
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
  interrupted <- read_scoring_run(file.path(root, "interrupted"))
  accepted <- read_scoring_run(file.path(root, "lost-acknowledgement"))
  bulk <- read_scoring_run(file.path(root, "bulk"))
  stopifnot(identical(complete$outcome, "completed"), identical(complete$counts$completed_tasks, 4L),
            identical(interrupted$outcome, "unknown"), is.null(interrupted$run_id),
            identical(accepted$outcome, "partial"), accepted$counts$unresolved_submissions > 0L,
            identical(bulk$mode, "bulk_live"), identical(bulk$counts$attempts, 2L))

  receipts <- file.path(probe, "launches")
  launches <- length(readLines(receipts))
  handles <- list(complete, interrupted, accepted, bulk)
  found <- list_scoring_runs(root, backend = backend)
  commands <- function() readLines(file.path(probe, "scoring-commands"))
  discovery <- commands()[seq_along(commands()) > launches]
  expected_discovery <- c("--version", "--version", "installed-identity --managed --json",
                          rep(c("--version", "--capabilities", "--version", "installed-identity --managed --json"), 2L))
  if (!identical(discovery, expected_discovery)) {
    stop(sprintf("Unexpected commands during saved-run listing [%s].",
                 paste(discovery, collapse = ", ")), call. = FALSE)
  }
  launches <- length(readLines(receipts))
  for (run in handles) {
    row <- found[found$location == run$store, ]
    stopifnot(nrow(row) == 1L, identical(row$verification, "unverifiable"),
              grepl("no trusted original Decisions seal", row$detail, fixed = TRUE))
    for (operation in list(scoring_status, resume_scoring, stop_scoring, publish_scoring_results)) {
      blocked <- tryCatch(operation(run, backend = backend), error = identity)
      stopifnot(inherits(blocked, "rubricllm_run_identity_error"))
    }
    destination <- tempfile()
    blocked <- tryCatch(export_scoring_results(run, destination, backend = backend), error = identity)
    stopifnot(inherits(blocked, "rubricllm_run_identity_error"), !file.exists(destination))
    stopifnot(identical(read_scoring_run(run$store), run))
  }
  operations <- commands()[seq_along(commands()) > launches]
  if (length(operations)) {
    stop(sprintf("Unexpected commands after saved-run listing [%s].",
                 paste(operations, collapse = ", ")), call. = FALSE)
  }
  stopifnot(identical(length(readLines(receipts)), launches))
  check_no_live_sentinels(root)
  cat("Fresh R reopened the original receipts. Listing used only version, identity and capability checks. Unsealed operations launched no console.\n")
}
