# Credential-free reads and synthetic sealed starts in separate installed R sessions.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
fixture <- read_study_rubric(args[[2L]])
phase <- args[[3L]]
input <- file.path(fixture$sources, "responses_demo.csv")
prompt <- file.path(root, "question.txt")
item_id <- "essay_demo_001"
cases <- c("live-grouped", "live-independent", "bulk_live-grouped", "bulk_live-independent",
           "live-invalid", "bulk_live-rejected", "live-recovered", "bulk_live-uncertain")
modes <- sub("-.*$", "", cases)
requests <- ifelse(endsWith(cases, "independent"), 12L, 1L)
names(modes) <- names(requests) <- cases
distributions <- setNames(lapply(seq(10, 76, 6), function(low) c(low, 20, 80 - low) / 100),
                          fixture$traits)
store <- function(case) file.path(root, case, "store")
forwards <- function(case) readLines(file.path(root, case, "bound-forwards.jsonl"))
stopifnot(!interactive(), all(Sys.getenv(c("GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENAI_API_KEY")) == ""))

file_hashes <- function(paths) {
  stats::setNames(vapply(paths, function(path) digest::digest(path, file = TRUE, algo = "sha256"),
                        ""), paths)
}
store_snapshot <- function(case) {
  paths <- fs::dir_ls(store(case), recurse = TRUE, all = TRUE)
  info <- fs::file_info(paths, follow = FALSE)
  list(info = info[c("path", "type", "inode", "size", "modification_time", "change_time")],
       files = file_hashes(paths[info$type == "file"]))
}
receipt_snapshot <- function(case) {
  paths <- file.path(store(case), c("scoring.json", "run-handle.json", "run-outcome.json",
                                   "preparation-proof.json"))
  file_hashes(paths[file.exists(paths)])
}
check_original <- function(run, state, case) {
  n <- requests[[case]]
  stopifnot(identical(run$run_id, state$run_id), identical(run$store, state$artifacts$store),
            identical(state$data$preparation$source_manifest_sha256, run$source_manifest_sha256),
            state$data$planned_requests == n, state$data$planned_tasks == 12L,
            state$data$retry_operations == 0L, state$data$attempts == n)
  sent <- lapply(forwards(case), jsonlite::parse_json)
  stopifnot(length(sent) == n, length(unique(vapply(sent, `[[`, "", "submission_id"))) == n,
            all(vapply(sent, function(row) identical(row$run_id, run$run_id), FALSE)))
}
if (phase %in% c("score", "recover")) {
  Sys.setenv(GOOGLE_API_KEY = "SYNTHETIC_CLI_GEMINI_KEY", OPENAI_API_KEY = "r89-unrelated-key")
}
if (phase == "score") {
  backend <- rubricllm_backend()
  original <- paste(readLines(file.path(fixture$sources, "prompts", "one_trait_score_only.txt"),
                              encoding = "UTF-8"), collapse = "\n")
  context <- strsplit(original, "{{ rubric }}", fixed = TRUE)[[1L]][[1L]]
  writeBin(study_text_bytes(paste0(context, "{{ rubric }}\n\n{{ output_instructions }}")), prompt)
  jsonlite::write_json(distributions, file.path(root, "distributions.json"), auto_unbox = TRUE)
  expected <- NULL
  for (case in cases) {
    dir.create(dirname(store(case)))
    n <- requests[[case]]
    spec <- scoring_spec("gemini", "decisions", "gemini-decision-1", input, fixture$rubric,
      schema_version = 4L, capture = "full", prompt = prompt_spec(file = prompt),
      execution = execution_spec(modes[[case]], concurrency = 1L, cache_policy = "off",
        request_grouping = if (n == 1L) {
          list(mode = "auto", max_questions_per_request = 12L)
        } else list(mode = "single")))
    if (any(endsWith(case, c("-grouped", "-independent")))) {
      plan <- plan_scoring(spec)$data
      preview <- preview_scoring(spec, item_id, backend = backend, prepared = TRUE)$data
      questions <- unlist(lapply(preview$requests, function(row) row$body$questions),
                          recursive = FALSE)
      stopifnot(plan$logical_tasks == 12L, plan$requests == n, preview$availability == "exact",
                length(preview$requests) == n, length(questions) == 12L,
                !anyDuplicated(names(questions)))
      if (is.null(expected)) expected <- questions
      stopifnot(identical(questions, expected))
    }
    result <- tryCatch(score_responses(spec, store(case), recovery_safe = TRUE,
                                       progress = TRUE, timeout = 30),
                       rubricllm_backend_protocol_error = identity)
    run <- read_scoring_run(store(case))
    if (case %in% c("live-recovered", "bulk_live-uncertain")) {
      stopifnot(inherits(result, "rubricllm_backend_protocol_error"), result$exit_status == 79L,
                identical(result$run, run), run$outcome == "unknown")
    } else {
      outcome <- if (case %in% c("live-invalid", "bulk_live-rejected")) "partial" else "completed"
      stopifnot(identical(result, run), identical(run$outcome, outcome))
    }
    check_original(run, scoring_status(run), case)
    if (file.exists(file.path(root, case, "wire.jsonl"))) {
      wire <- lapply(readLines(file.path(root, case, "wire.jsonl")), jsonlite::parse_json)
      actual <- unlist(lapply(wire, function(row) row$body$questions), recursive = FALSE)
      essay <- read.csv(input, colClasses = "character", encoding = "UTF-8")
      stopifnot(identical(essay$item_id, item_id), length(wire) == n, identical(actual, expected),
                all(vapply(wire, function(row) identical(row$body$input, essay$text), FALSE)))
    }
    cat(case, run$outcome, n, "synthetic forwards\n")
  }
} else if (phase == "recover") {
  for (case in cases) {
    run <- read_scoring_run(store(case))
    before <- forwards(case)
    receipts <- receipt_snapshot(case)
    state <- resume_scoring(run, progress = TRUE, timeout = 30)
    check_original(run, state, case)
    uncertain <- case == "bulk_live-uncertain"
    rejected <- case == "bulk_live-rejected"
    successful <- switch(case, "live-invalid" = 11L, "bulk_live-rejected" = 0L,
                         "bulk_live-uncertain" = 0L, 12L)
    stopifnot(state$data$successful_results == successful,
              state$data$results == if (uncertain) 0L else 12L,
              state$data$unresolved_submissions == as.integer(uncertain),
              state$data$submission_certainty$unknown == as.integer(uncertain),
              state$data$submission_certainty$accepted == if (uncertain || rejected) 0L else requests[[case]],
              state$data$decisions$known_invocations == if (uncertain) 0L else requests[[case]],
              identical(forwards(case), before), identical(receipt_snapshot(case), receipts))
    if (case == "live-recovered") stopifnot(state$run_status == "completed")
    cat(case, successful, "successful results after recovery, zero new forwards\n")
  }
} else if (phase == "publish") {
  for (case in cases) {
    run <- read_scoring_run(store(case))
    forwards_before <- forwards(case)
    receipts <- receipt_snapshot(case)
    before <- scoring_status(run)$data
    result <- tryCatch(publish_scoring_results(run, save_reference = TRUE),
                       rubricllm_backend_command_error = identity)
    if (case == "bulk_live-uncertain") {
      stopifnot(inherits(result, "rubricllm_backend_command_error"),
                !file.exists(file.path(run$store, "rubricllm-result-reference.json")))
    } else {
      stopifnot(nchar(result) == 64L)
      snapshot <- store_snapshot(case)
      stopifnot(identical(publish_scoring_results(run, save_reference = TRUE), result),
                identical(store_snapshot(case), snapshot))
    }
    after <- scoring_status(run)$data
    execution <- c("attempts", "results", "successful_results", "unsuccessful_results",
                   "unresolved_submissions", "retry_operations", "submission_certainty", "decisions")
    # Publication adds this derived artifact path to the status report.
    before$decisions$provenance_manifest <- NULL
    after$decisions$provenance_manifest <- NULL
    stopifnot(identical(before[execution], after[execution]),
              identical(receipt_snapshot(case), receipts), identical(forwards(case), forwards_before))
  }
  unlink(c(input, prompt))
  cat("Publication preserved original execution and refused the uncertain run. Synthetic sources removed.\n")
} else if (phase == "reopen") {
  stopifnot(!file.exists(input), !file.exists(prompt))
  for (case in setdiff(cases, "bulk_live-uncertain")) {
    n <- requests[[case]]
    before <- store_snapshot(case)
    original <- forwards(case)
    run <- read_scoring_run(store(case))
    cut <- scoring_results(run)
    scores <- as_score_table(cut)
    probs <- as_probability_table(cut)
    usage <- scoring_usage(cut)
    rejected <- case == "bulk_live-rejected"
    invalid <- case == "live-invalid"
    stopifnot(nrow(scores) == 12L, identical(sort(scores$trait_id), sort(fixture$traits)),
              all(scores$item_id == item_id), all(scores$run_id == run$run_id),
              all(scores$provider == "gemini"), all(scores$endpoint == "decisions"),
              all(scores$mode == modes[[case]]), nrow(probs) == 36L, nrow(usage) == n,
              all(usage$run_id == run$run_id), all(usage$n_score_slots == 12L / n),
              all(usage$invocation_evidence == "known"),
              identical(usage$source_manifest_sha256, rep(run$source_manifest_sha256, n)),
              all(is.na(scores$category_label)), all(is.na(scores$explanation)),
              all(is.na(scores$input_tokens)), all(is.na(usage$reported_cost_amount)),
              all(is.na(usage$total_tokens)), all(is.na(usage$cache_read_tokens)),
              identical(attr(usage, "handoff_sha256"), cut$handoff_sha256),
              identical(scoring_results(run, cut$handoff_sha256), cut))
    for (i in seq_len(n)) {
      sent <- jsonlite::parse_json(original[[i]])
      at <- match(sent$submission_id, usage$submission_id)
      stopifnot(!is.na(at), identical(usage$request_uid[[at]], sent$request_uid),
                identical(usage$attempt_id[[at]], sent$attempt_id))
    }
    for (trait in fixture$traits) {
      one <- scores[scores$trait_id == trait, ]
      levels <- probs[probs$trait_id == trait, ]
      stopifnot(identical(levels$label, fixture$labels), identical(levels$numeric_value, fixture$codes))
      failed <- rejected || (invalid && identical(trait, fixture$traits[[2L]]))
      if (failed) {
        stopifnot(one$status == if (rejected) "errored" else "invalid",
                  all(is.na(levels$probability)), is.na(one$primary_score), is.na(one$confidence),
                  is.na(one$provider_expected_index), is.na(one$modal_category_label))
      } else {
        p <- if (invalid || case == "live-recovered") c(.1, .25, .65) else distributions[[trait]]
        expected <- sum(p * fixture$codes)
        index <- if (invalid) 1.550001 else expected
        confidence <- if (invalid) .6499997 else max(p)
        stopifnot(one$status == "complete", identical(levels$probability, p),
                  isTRUE(all.equal(one$provider_expected_index, index)),
                  isTRUE(all.equal(one$expected_value, expected)),
                  identical(one$expected_value, one$primary_score), one$primary_score_kind == "expected",
                  identical(one$modal_category_label, fixture$labels[[which.max(p)]]),
                  identical(one$modal_numeric_category_value, fixture$codes[[which.max(p)]]),
                  identical(one$confidence, confidence))
      }
    }
    if (rejected) {
      stopifnot(all(scores$error_kind == "transport_not_submitted"),
                all(is.na(usage$input_tokens)), all(is.na(usage$output_tokens)),
                identical(usage$transport_rejection[[1L]]$reason, "max_tokens_exceeded"),
                identical(usage$transport_rejection[[1L]]$http_status, 400L),
                identical(usage$transport_rejection[[1L]]$submission_id, usage$submission_id[[1L]]))
    } else {
      stopifnot(all(lengths(usage$transport_rejection) == 0L),
                sum(usage$input_tokens) == 120 * n, all(usage$output_tokens == 0))
    }
    stopifnot(summary(cut)$n_submissions_without_reported_charge == n,
              identical(store_snapshot(case), before), identical(forwards(case), original))
    cat(case, nrow(scores), n, sum(usage$input_tokens), "verified rows, submissions, input tokens\n")
  }
  wrong <- scoring_results(store("live-grouped"))$handoff_sha256
  refusal <- tryCatch(scoring_results(store("bulk_live-grouped"), wrong),
                      rubricllm_backend_command_error = identity)
  stopifnot(inherits(refusal, "rubricllm_backend_command_error"))
}
