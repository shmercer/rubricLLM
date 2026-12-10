# The socket-isolated launcher runs each phase with stdin closed.
library(rubricLLM)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
phase <- args[[2L]]
handoff_results <- identical(args[[3L]], "handoff")
root <- Sys.getenv("HOME")
backend <- rubricllm_backend(console)
fixture <- read_study_rubric(root)
source_file <- file.path(fixture$sources, "responses_demo.csv")
distinct_results <- file.exists(file.path(root, "result-fixture.py"))
cases <- c("live-complete", "bulk_live-complete", "bulk_live-recoverable", "live-uncertain")
if (distinct_results) cases <- c("live-complete", "bulk_live-complete", "live-permuted", "live-uncertain")
keys <- c(OPENAI_API_KEY = "synthetic-decisions-key", ANTHROPIC_API_KEY = "r89-unrelated-key")
stopifnot(!interactive(), all(Sys.getenv(names(keys)) == ""))
item_id <- "essay_demo_001"
distributions <- stats::setNames(lapply(seq_along(fixture$traits), function(i) {
  stats::setNames(c(i, 25, 75 - i) / 100, fixture$labels)
}), fixture$traits)

assert_no_key <- function(x) {
  text <- capture.output(dput(x))
  stopifnot(!any(vapply(keys, function(key) any(grepl(key, text, fixed = TRUE)), FALSE)))
}

read_forwards <- function(case) {
  readLines(file.path(root, "fixture-runs", case, "forwarding.jsonl"))
}

handoff_path <- function(case) file.path(root, paste0(case, ".handoff"))

store_snapshot <- function(store) {
  paths <- fs::dir_ls(store, recurse = TRUE, all = TRUE)
  fs::file_info(paths, follow = FALSE)[c("path", "size", "modification_time", "change_time")]
}

check_identity <- function(run, state) {
  seal <- run$source_manifest_sha256
  manifest <- jsonlite::read_json(state$artifacts$manifest)
  stopifnot(nzchar(seal), identical(state$run_id, run$run_id),
            identical(state$artifacts$store, run$store),
            identical(state$data$preparation$source_manifest_sha256, seal),
            identical(digest::digest(file = state$artifacts$manifest, algo = "sha256"), seal),
            identical(manifest$preparation_identity, run$preparation_identity),
            identical(manifest$execution$mode, run$mode),
            identical(vapply(manifest$traits, `[[`, "", "trait_id"), fixture$traits),
            manifest$initial_transport_count == 1L,
            state$data$planned_tasks == 12L, state$data$planned_requests == 1L,
            state$data$attempts == 1L, state$data$retry_operations == 0L)
}

check_outcome <- function(state, uncertain, read_only = FALSE) {
  data <- state$data
  if (!read_only || !uncertain) {
    stopifnot(identical(state$run_status, if (uncertain) "partial" else "completed"))
  }
  stopifnot(data$successful_results == if (uncertain) 0L else 12L,
            data$unresolved_submissions == as.integer(uncertain),
            data$submission_certainty$unknown == as.integer(uncertain),
            data$submission_certainty$accepted == as.integer(!uncertain),
            data$decisions$known_invocations == as.integer(!uncertain),
            data$decisions$invocation_unknown == as.integer(uncertain),
            is.null(data$decisions$cost))
  if (uncertain) {
    stopifnot(is.null(data$decisions$input_tokens), is.null(data$decisions$output_tokens))
  } else {
    stopifnot(data$decisions$input_tokens == 120L, data$decisions$output_tokens == 4L,
              identical(data$decisions$usage_evidence, "reported"))
  }
}

check_usage <- function(run, rows, permuted) {
  # Check the documented production companion only as installed CLI evidence.
  reply <- processx::run(console, c("results", "provenance", "--run", run$run_id,
    "--store", run$store, "--json"), stdin = "/dev/null")
  report <- jsonlite::parse_json(reply$stdout)$data
  manifest <- report$manifest
  physical <- Filter(function(file) identical(file$name, "physical.jsonl"), manifest$files)
  stopifnot(identical(report$provenance_report_version, 2L),
            identical(manifest$provenance_manifest_version, 2L),
            identical(manifest$physical_row_version, 2L),
            identical(manifest$run_id, run$run_id),
            identical(manifest$source_manifest_sha256, run$source_manifest_sha256),
            length(physical) == 1L, physical[[1L]]$rows == 1L)
  bytes <- study_artifact_bytes(dirname(dirname(report$manifest_path)), physical[[1L]]$artifact)
  record <- jsonlite::parse_json(rawToChar(bytes))
  usage <- record$selected_usage
  stopifnot(identical(record$identity$run_id, run$run_id),
            identical(record$identity$request_uid, unique(rows$request_uid)),
            identical(record$identity$attempt_id, unique(rows$attempt_id)),
            identical(usage$submission_id, record$identity$submission_id),
            identical(usage$input_tokens, 120L), identical(usage$output_tokens, 4L),
            "reported_cost" %in% names(usage), is.null(usage$reported_cost))
  if (permuted) {
    stopifnot(identical(unlist(record$validation$findings), "answer_order"))
  }
  unsupported <- tryCatch(read_rubric_audit(report$manifest_path), error = identity)
  stopifnot(inherits(unsupported, "error"),
            grepl("Expected a JudgmentLLM Decisions v1", conditionMessage(unsupported), fixed = TRUE))
}

if (phase %in% c("score", "recover")) do.call(Sys.setenv, as.list(keys))
if (phase == "score") {
  original <- paste(readLines(file.path(fixture$sources, "prompts", "one_trait_score_only.txt"),
                             encoding = "UTF-8"), collapse = "\n")
  context <- strsplit(original, "{{ rubric }}", fixed = TRUE)[[1L]][[1L]]
  prompt <- file.path(root, "question.txt")
  writeBin(study_text_bytes(paste0(context, "{{ rubric }}\n\n{{ output_instructions }}")), prompt)

  for (case in cases) {
    mode <- sub("-.*$", "", case)
    spec <- scoring_spec("openai", "decisions", "gpt-6-luna", source_file, fixture$rubric,
      schema_version = 4L, prompt = prompt_spec(file = prompt),
      capture = if (endsWith(case, "uncertain")) "minimal" else "full",
      execution = execution_spec(mode, concurrency = 1L, cache_policy = "off",
        request_grouping = list(mode = "auto", max_questions_per_request = 12L),
        bulk_limits = if (mode == "bulk_live") list(requests_per_minute = 1L)))
    plan <- plan_scoring(spec, backend)$data
    stopifnot(plan$logical_tasks == 12L, plan$requests == 1L)

    if (distinct_results && !endsWith(case, "uncertain")) {
      preview <- preview_scoring(spec, item_id, backend = backend, prepared = TRUE)$data
      stopifnot(identical(preview$availability, "exact"), length(preview$requests) == 1L)
      questions <- preview$requests[[1L]]$decisions$questions
      traits <- vapply(questions, `[[`, "", "trait_id")
      question_keys <- vapply(questions, `[[`, "", "key")
      stopifnot(identical(traits, fixture$traits), !anyDuplicated(question_keys))
      by_question <- stats::setNames(lapply(distributions[traits], as.list), question_keys)
      path <- file.path(root, "fixture-runs", case)
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
      jsonlite::write_json(by_question, file.path(path, "distributions.json"), auto_unbox = TRUE)
    }

    store <- file.path(root, case)
    call <- tryCatch(score_responses(spec, store, backend = backend, recovery_safe = TRUE),
                     rubricllm_backend_protocol_error = identity)
    saved <- read_scoring_run(store)
    if (endsWith(case, "complete")) {
      stopifnot(identical(call, saved), identical(saved$outcome, "completed"),
                saved$counts$successful_results == 12L)
    } else if (endsWith(case, "permuted")) {
      stopifnot(identical(call, saved), identical(saved$outcome, "partial"),
                saved$exit_status == 3L, saved$counts$successful_results == 0L)
    } else {
      stopifnot(inherits(call, "rubricllm_backend_protocol_error"), call$exit_status == 79L,
                identical(call$run, saved), identical(saved$outcome, "unknown"))
    }
    assert_no_key(call)
    check_identity(saved, scoring_status(saved, backend))
    forward <- read_forwards(case)
    stopifnot(length(forward) == 1L)
    wire <- jsonlite::parse_json(forward)
    stopifnot(identical(wire$path, "/v1/decisions"), length(wire$question_keys) == 12L,
              !anyDuplicated(wire$question_keys))
    if (distinct_results && !endsWith(case, "uncertain")) {
      stopifnot(identical(unlist(wire$question_keys), question_keys))
    }
  }
  cat("Public R launched grouped OpenAI Decisions live and bulk-live with the original #39 rubric.\n")
} else if (phase == "recover") {
  for (case in cases) {
    run <- read_scoring_run(file.path(root, case))
    before <- read_forwards(case)
    state <- scoring_status(run, backend)
    check_identity(run, state)
    if (endsWith(case, "recoverable")) stopifnot(state$data$successful_results == 0L)
    uncertain <- endsWith(case, "uncertain")
    for (i in seq_len(2L)) {
      resumed <- resume_scoring(run, backend)
      check_identity(run, resumed)
      check_outcome(resumed, uncertain)
      stopifnot(attr(resumed, "exit_status") == if (uncertain) 3L else 0L,
                identical(resumed$error$category, if (uncertain) "partial_completion"),
                identical(read_forwards(case), before), identical(read_scoring_run(run$store), run))
      assert_no_key(resumed)
    }
    check_outcome(scoring_status(run, backend), uncertain)
  }
  cat("Fresh R recovered the saved response and retained the uncertain original send without resending.\n")
} else if (phase == "publish") {
  for (case in cases) {
    run <- read_scoring_run(file.path(root, case))
    before <- read_forwards(case)
    receipt_files <- file.path(run$store, c("scoring.json", "run-handle.json", "run-outcome.json",
                                           "preparation-proof.json"))
    receipt_files <- receipt_files[file.exists(receipt_files)]
    receipt_snapshot <- tools::md5sum(receipt_files)
    if (endsWith(case, "uncertain")) {
      error <- tryCatch(publish_scoring_results(run, backend, save_reference = TRUE),
                        rubricllm_backend_command_error = identity)
      stopifnot(inherits(error, "rubricllm_backend_command_error"),
                identical(error$category, "validation"),
                !file.exists(file.path(run$store, "rubricllm-result-reference.json")))
    } else {
      pin <- publish_scoring_results(run, backend, save_reference = TRUE)
      writeLines(pin, handoff_path(case))
      if (case == "live-complete") {
        snapshot <- store_snapshot(run$store)
        stopifnot(identical(publish_scoring_results(run, backend, save_reference = TRUE), pin),
                  identical(store_snapshot(run$store), snapshot))
      }
    }
    stopifnot(identical(tools::md5sum(receipt_files), receipt_snapshot),
              identical(read_forwards(case), before), identical(read_scoring_run(run$store), run))
  }
  cat("Public R saved references to settled cuts, preserved execution receipts, and declined the uncertain send.\n")
} else {
  # The existing R analysis reader imports a published backend export. Only
  # the test harness invokes the exporter; scoring and recovery above use R.
  for (case in cases) {
    run <- read_scoring_run(file.path(root, case))
    before <- read_forwards(case)
    uncertain <- endsWith(case, "uncertain")
    permuted <- endsWith(case, "permuted")
    if (distinct_results) {
      state <- scoring_status(run, backend)
      check_identity(run, state)
      if (permuted) {
        stopifnot(identical(state$run_status, "partial"), state$data$successful_results == 0L,
                  state$data$unresolved_submissions == 0L)
      } else {
        if (uncertain) stopifnot(identical(run$outcome, "unknown"))
        check_outcome(state, uncertain, read_only = TRUE)
      }
      stopifnot(length(before) == 1L, identical(read_forwards(case), before),
                identical(read_scoring_run(run$store), run))
    }
    if (uncertain) next
    if (handoff_results) {
      snapshot <- store_snapshot(run$store)
      pin <- readLines(handoff_path(case))
      reopened <- scoring_results(run$store, backend = backend)
      stopifnot(identical(reopened$handoff_sha256, pin))
      if (case == "live-complete") {
        stopifnot(identical(scoring_results(run, pin, backend), reopened))
        wrong_pin <- readLines(handoff_path("bulk_live-complete"))
        stopifnot(!identical(pin, wrong_pin))
        error <- tryCatch(scoring_results(run, wrong_pin, backend), rubricllm_backend_command_error = identity)
        stopifnot(inherits(error, "rubricllm_backend_command_error"),
                  identical(error$command, "results open-decisions"))
      }
      stopifnot(identical(store_snapshot(run$store), snapshot))
      rows <- reopened$results
      usage <- reopened$usage
      stopifnot(nrow(usage) == 1L, identical(usage$run_id, run$run_id),
                identical(usage$bundle_id, reopened$bundle_id),
                identical(usage$source_manifest_sha256, run$source_manifest_sha256),
                identical(usage$request_uid, unique(rows$request_uid)),
                identical(usage$attempt_id, unique(rows$attempt_id)),
                usage$n_score_slots == 12L, setequal(usage$task_ids[[1L]], rows$task_id),
                usage$input_tokens == 120L, usage$output_tokens == 4L,
                is.na(usage$reported_cost_amount), is.na(usage$reported_cost_currency),
                is.na(usage$reported_cost_source))
    } else {
      reply <- processx::run(console, c("results", "export", "--run", run$run_id,
        "--store", run$store, "--json"), stdin = "/dev/null")
      stopifnot(reply$status == 0L, identical(read_forwards(case), before))
      envelope <- jsonlite::parse_json(reply$stdout)
      control <- tempfile()
      writeLines(reply$stdout, control, useBytes = TRUE)
      rows <- read_rubric_results(envelope$artifacts$export, export = control)$results
      unlink(control)
    }
    stopifnot(nrow(rows) == 12L, all(rows$run_id == run$run_id), all(rows$mode == run$mode),
              all(rows$item_id == item_id), setequal(rows$trait_id, fixture$traits),
              length(unique(rows$attempt_id)) == 1L, length(unique(rows$request_uid)) == 1L,
              all(is.na(rows$category_label)), all(is.na(rows$numeric_category_value)),
              all(is.na(rows$explanation)))
    if (permuted) {
      stopifnot(all(rows$status == "invalid"), all(rows$error_kind == "invalid_output"),
                all(is.na(rows$expected_value)), all(vapply(rows$probabilities, is.null, FALSE)))
    } else {
      expected <- if (distinct_results) distributions[rows$trait_id] else
        rep(list(c("0" = 0.1, "1" = 0.25, "2" = 0.65)), nrow(rows))
      expected_scores <- vapply(expected, function(p) sum(fixture$codes * p), 0)
      stopifnot(all(rows$status == "complete"), all(rows$primary_score_kind == "expected"),
                all(abs(rows$expected_value - expected_scores) < 1e-10),
                all(mapply(identical, rows$probabilities, expected, USE.NAMES = FALSE)))
    }
    if (distinct_results && !handoff_results) check_usage(run, rows, permuted)
    stopifnot(identical(read_forwards(case), before), identical(read_scoring_run(run$store), run))
  }
  if (handoff_results) {
    cat("Fresh public R reopened the saved cuts, matched trait results and physical usage, and left the stores unchanged.\n")
  } else if (distinct_results) {
    cat("Fresh R checked both grouped modes, the permuted reply rejection, and the uncertain send.\n")
  } else {
    cat("R imported the original exported scores, probabilities and expectations from all settled cases.\n")
  }
}
if (phase %in% c("score", "recover")) stopifnot(identical(Sys.getenv(names(keys), names = TRUE), keys))
