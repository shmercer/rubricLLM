# The socket-isolated launcher runs each phase with stdin closed.
library(rubricLLM)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
phase <- args[[2L]]
handoff_results <- identical(args[[3L]], "handoff")
independent <- identical(args[[4L]], "independent")
root <- Sys.getenv("HOME")
Sys.setenv(RUBRICLLM_BACKEND = console)
backend <- rubricllm_backend()
fixture <- read_study_rubric(root)
source_file <- file.path(fixture$sources, "responses_demo.csv")
distinct_results <- file.exists(file.path(root, "result-fixture.py"))
cases <- c("live-complete", "bulk_live-complete", "bulk_live-recoverable", "live-uncertain")
if (distinct_results) cases <- c("live-complete", "bulk_live-complete", "live-permuted", "live-uncertain")
if (independent) {
  cases <- c("live-complete", "bulk_live-complete", "live-grouped", "live-permuted",
             "bulk_live-uncertain")
}
keys <- c(OPENAI_API_KEY = "synthetic-decisions-key", ANTHROPIC_API_KEY = "r89-unrelated-key")
stopifnot(!interactive(), all(Sys.getenv(names(keys)) == ""))
item_id <- "essay_demo_001"
distributions <- stats::setNames(lapply(seq_along(fixture$traits), function(i) {
  low <- 10L + 6L * (i - 1L)
  values <- if (independent) c(low, 20, 80 - low) else c(i, 25, 75 - i)
  stats::setNames(values / 100, fixture$labels)
}), fixture$traits)

request_count <- function(case) {
  if (independent && !case %in% c("live-grouped", "live-permuted")) 12L else 1L
}

forward_keys <- function(forwards, n) {
  wire <- lapply(forwards, jsonlite::parse_json)
  stopifnot(all(vapply(wire, function(row) identical(row$path, "/v1/decisions") &&
    length(row$question_keys) == 12L / n, logical(1))))
  keys <- unlist(lapply(wire, `[[`, "question_keys"), use.names = FALSE)
  stopifnot(!anyDuplicated(keys))
  keys
}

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

check_identity <- function(run, state, n = 1L) {
  seal <- run$source_manifest_sha256
  manifest <- jsonlite::read_json(state$artifacts$manifest)
  stopifnot(nzchar(seal), identical(state$run_id, run$run_id),
            identical(state$artifacts$store, run$store),
            identical(state$data$preparation$source_manifest_sha256, seal),
            identical(digest::digest(file = state$artifacts$manifest, algo = "sha256"), seal),
            identical(manifest$preparation_identity, run$preparation_identity),
            identical(manifest$execution$mode, run$mode),
            identical(vapply(manifest$traits, `[[`, "", "trait_id"), fixture$traits),
            identical(manifest$execution$request_grouping$mode, if (n == 1L) "auto" else "single"),
            manifest$initial_transport_count == n,
            state$data$planned_tasks == 12L, state$data$planned_requests == n,
            state$data$attempts == n, state$data$retry_operations == 0L)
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
    started <- proc.time()[["elapsed"]]
    mode <- sub("-.*$", "", case)
    n <- request_count(case)
    spec <- scoring_spec("openai", "decisions", "gpt-6-luna", source_file, fixture$rubric,
      schema_version = 4L, prompt = prompt_spec(file = prompt),
      capture = if (endsWith(case, "uncertain")) "minimal" else "full",
      execution = execution_spec(mode, concurrency = 1L, cache_policy = "off",
        request_grouping = if (n == 1L) {
          list(mode = "auto", max_questions_per_request = 12L)
        } else list(mode = "single"),
        bulk_limits = if (mode == "bulk_live" && n == 1L) list(requests_per_minute = 1L)))
    plan <- plan_scoring(spec, backend)$data
    stopifnot(plan$logical_tasks == 12L, plan$requests == n)

    if (distinct_results && !endsWith(case, "uncertain")) {
      preview <- preview_scoring(spec, item_id, backend = backend, prepared = TRUE)$data
      stopifnot(identical(preview$availability, "exact"), length(preview$requests) == n)
      questions <- unlist(lapply(preview$requests, function(req) req$decisions$questions),
                          recursive = FALSE)
      traits <- vapply(questions, `[[`, "", "trait_id")
      question_keys <- vapply(questions, `[[`, "", "key")
      stopifnot(identical(traits, fixture$traits), !anyDuplicated(question_keys))
      by_question <- stats::setNames(lapply(distributions[traits], as.list), question_keys)
      path <- file.path(root, "fixture-runs", case)
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
      jsonlite::write_json(by_question, file.path(path, "distributions.json"), auto_unbox = TRUE)
    }

    store <- file.path(root, case)
    call <- tryCatch(score_responses(spec, store, recovery_safe = TRUE,
                                    progress = independent && case == "live-complete"),
                     rubricllm_backend_protocol_error = identity)
    saved <- read_scoring_run(store)
    if (endsWith(case, "complete") || case == "live-grouped") {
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
    check_identity(saved, scoring_status(saved), n)
    forward <- read_forwards(case)
    stopifnot(length(forward) == if (endsWith(case, "uncertain")) 1L else n)
    keys_sent <- forward_keys(forward, n)
    if (distinct_results && !endsWith(case, "uncertain")) {
      stopifnot(identical(keys_sent, question_keys))
    }
    cat(sprintf("Decisions score %s %.2fs\n", case, proc.time()[["elapsed"]] - started))
  }
  cat("Public R launched OpenAI Decisions with the original #39 rubric.\n")
} else if (phase == "recover" && independent) {
  case <- "bulk_live-uncertain"
  run <- read_scoring_run(file.path(root, case))
  before <- read_forwards(case)
  refusal <- tryCatch(resume_scoring(run, retry_task_ids = "synthetic-task", retry_id = "retry"),
                      rubricllm_backend_command_error = identity)
  stopifnot(identical(refusal$category, "unsupported_capability"),
            identical(read_forwards(case), before))
  state <- resume_scoring(run)
  check_identity(run, state, 12L)
  forwards <- read_forwards(case)
  stopifnot(identical(state$run_status, "partial"), attr(state, "exit_status") == 3L,
            state$data$successful_results == 11L, state$data$unresolved_submissions == 1L,
            state$data$submission_certainty$unknown == 1L,
            state$data$decisions$known_invocations == 11L,
            length(forwards) == 12L, identical(forwards[1L], before),
            length(forward_keys(forwards, 12L)) == 12L, identical(read_scoring_run(run$store), run))
  cat("Fresh public R recovered 11 untouched requests and left the uncertain send unresolved.\n")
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
      error <- tryCatch(publish_scoring_results(run, save_reference = TRUE),
                        rubricllm_backend_command_error = identity)
      stopifnot(inherits(error, "rubricllm_backend_command_error"),
                identical(error$category, "validation"),
                !file.exists(file.path(run$store, "rubricllm-result-reference.json")))
    } else {
      pin <- publish_scoring_results(run, save_reference = TRUE)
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
    n <- request_count(case)
    before <- read_forwards(case)
    uncertain <- endsWith(case, "uncertain")
    permuted <- endsWith(case, "permuted")
    if (distinct_results && !independent) {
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
      reopened <- scoring_results(run$store)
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
      stopifnot(nrow(usage) == n, !anyDuplicated(usage$submission_id),
                all(usage$run_id == run$run_id),
                all(usage$bundle_id == reopened$bundle_id),
                all(usage$source_manifest_sha256 == run$source_manifest_sha256),
                identical(usage$request_uid, unique(rows$request_uid)),
                identical(usage$attempt_id, unique(rows$attempt_id)),
                all(usage$n_score_slots == 12L / n),
                setequal(unlist(usage$task_ids, use.names = FALSE), rows$task_id),
                all(usage$input_tokens == 120L), all(usage$output_tokens == 4L),
                all(is.na(usage$reported_cost_amount)), all(is.na(usage$reported_cost_currency)),
                all(is.na(usage$reported_cost_source)))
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
              length(unique(rows$attempt_id)) == n, length(unique(rows$request_uid)) == n,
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
      if (independent) {
        probabilities <- as_probability_table(reopened)
        stopifnot(identical(rows$trait_id, fixture$traits),
                  identical(run$model, "gpt-6-luna"), all(rows$model == run$model),
                  all(abs(rows$primary_score - expected_scores) < 1e-10),
                  nrow(probabilities) == 36L,
                  identical(probabilities$label, rep(fixture$labels, 12L)),
                  identical(probabilities$numeric_value, rep(fixture$codes, 12L)),
                  identical(probabilities$trait_id, rep(fixture$traits, each = 3L)),
                  identical(probabilities$probability, unlist(expected, use.names = FALSE)))
        cat(sprintf("%s %s %s %d requests %d scores %d probability rows %d input %d output tokens\n",
                    case, run$run_id, reopened$handoff_sha256, n, nrow(rows), nrow(probabilities),
                    sum(usage$input_tokens), sum(usage$output_tokens)))
      }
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
