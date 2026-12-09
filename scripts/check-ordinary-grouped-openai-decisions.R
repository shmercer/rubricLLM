# The socket-isolated launcher runs each phase with stdin closed.
library(rubricLLM)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
phase <- args[[2L]]
root <- Sys.getenv("HOME")
backend <- rubricllm_backend(console)
fixture <- read_study_rubric(root)
source_file <- file.path(fixture$sources, "responses_demo.csv")
cases <- c("live-complete", "bulk_live-complete", "bulk_live-recoverable", "live-uncertain")
keys <- c(OPENAI_API_KEY = "synthetic-decisions-key", ANTHROPIC_API_KEY = "r89-unrelated-key")
stopifnot(!interactive(), all(Sys.getenv(names(keys)) == ""))

assert_no_key <- function(x) {
  text <- capture.output(dput(x))
  stopifnot(!any(vapply(keys, function(key) any(grepl(key, text, fixed = TRUE)), FALSE)))
}

read_forwards <- function(case) {
  readLines(file.path(root, "fixture-runs", case, "forwarding.jsonl"))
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

check_outcome <- function(state, uncertain) {
  data <- state$data
  stopifnot(identical(state$run_status, if (uncertain) "partial" else "completed"),
            data$successful_results == if (uncertain) 0L else 12L,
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

if (phase != "results") do.call(Sys.setenv, as.list(keys))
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

    store <- file.path(root, case)
    call <- tryCatch(score_responses(spec, store, backend = backend, recovery_safe = TRUE),
                     rubricllm_backend_protocol_error = identity)
    saved <- read_scoring_run(store)
    if (endsWith(case, "complete")) {
      stopifnot(identical(call, saved), identical(saved$outcome, "completed"),
                saved$counts$successful_results == 12L)
    } else {
      stopifnot(inherits(call, "rubricllm_backend_protocol_error"), call$exit_status == 79L,
                identical(call$run, saved), identical(saved$outcome, "unknown"))
    }
    assert_no_key(call)
    state <- scoring_status(saved, backend)
    check_identity(saved, state)
    forward <- read_forwards(case)
    stopifnot(length(forward) == 1L)
    wire <- jsonlite::parse_json(forward)
    stopifnot(identical(wire$path, "/v1/decisions"), length(wire$question_keys) == 12L,
              !anyDuplicated(wire$question_keys))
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
} else {
  # The existing R analysis reader imports a published backend export. Only
  # the test harness invokes the exporter; scoring and recovery above use R.
  for (case in cases[!endsWith(cases, "uncertain")]) {
    run <- read_scoring_run(file.path(root, case))
    before <- read_forwards(case)
    reply <- processx::run(console, c("results", "export", "--run", run$run_id,
      "--store", run$store, "--json"), stdin = "/dev/null")
    stopifnot(reply$status == 0L, identical(read_forwards(case), before))
    envelope <- jsonlite::parse_json(reply$stdout)
    control <- tempfile()
    writeLines(reply$stdout, control, useBytes = TRUE)
    rows <- read_rubric_results(envelope$artifacts$export, export = control)$results
    unlink(control)
    stopifnot(nrow(rows) == 12L, all(rows$run_id == run$run_id), all(rows$mode == run$mode),
              all(rows$item_id == "essay_demo_001"), setequal(rows$trait_id, fixture$traits),
              length(unique(rows$attempt_id)) == 1L, length(unique(rows$request_uid)) == 1L,
              all(rows$status == "complete"), all(is.na(rows$explanation)),
              all(abs(rows$expected_value - 1.55) < 1e-10),
              all(vapply(rows$probabilities, function(p) {
                identical(p, c("0" = 0.1, "1" = 0.25, "2" = 0.65))
              }, FALSE)))
  }
  cat("R imported the original exported scores, probabilities and expectations from all settled cases.\n")
}
if (phase != "results") stopifnot(identical(Sys.getenv(names(keys), names = TRUE), keys))
