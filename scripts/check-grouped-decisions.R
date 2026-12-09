# Invoked in distinct vanilla R sessions by the socket-denied installed check.
library(rubricLLM)

args <- commandArgs(trailingOnly = TRUE)
if (args[[3L]] == "compete") {
  store <- args[[1L]]
  run <- read_scoring_run(store)
  seal <- if (basename(store) == "live-conflict-lost-prepare") strrep("b", 64L) else args[[2L]]
  stopifnot(is.null(run$source_manifest_sha256))
  receipt <- list(schema_version = 1L, run_id = run$run_id, store = run$store,
                  preparation_identity = run$preparation_identity, source_manifest_sha256 = seal)
  winner <- file.path(store, "winning-proof.json")
  jsonlite::write_json(receipt, winner, auto_unbox = TRUE, pretty = TRUE)
  stopifnot(file.link(winner, file.path(store, "preparation-proof.json")))
  quit(save = "no")
}
backend <- rubricllm_backend(args[[1L]])
interrupt_console <- args[[2L]]
phase <- args[[3L]]
root <- Sys.getenv("HOME")
setwd(root)
path_for <- function(mode, event) file.path(root, paste0(mode, "-", event))
modes <- c("live", "bulk_live")
routes <- list(c("openai", "decisions", "gpt-6-luna"),
               c("gemini", "decisions", "gemini-decision-1"),
               c("typesafe", "systemone", "jev-1.14.0"))
mock <- c("mock", "synthetic", "synthetic-decisions")
unproved <- file.path(root, "unproved")
sync_failure <- file.path(root, "sync-failure")
competing <- list(live = path_for("live", "conflict-lost-prepare"),
                  bulk_live = path_for("bulk_live", "match-lost-prepare"))
cap <- 9L

check_identity <- function(run, state) {
  data <- state$data
  seal <- data$preparation$source_manifest_sha256
  stopifnot(identical(state$run_id, run$run_id), identical(state$artifacts$store, run$store),
            is.null(run$source_manifest_sha256) || identical(run$source_manifest_sha256, seal),
            identical(digest::digest(state$artifacts$manifest, file = TRUE, algo = "sha256"), seal),
            data$planned_tasks == 4L, data$planned_requests == 2L)
  manifest <- jsonlite::read_json(state$artifacts$manifest)
  stopifnot(identical(manifest$run_id, run$run_id),
            identical(manifest$preparation_identity, run$preparation_identity),
            identical(manifest$execution$mode, run$mode),
            identical(manifest$execution$request_grouping$max_questions_per_request, cap),
            manifest$initial_transport_count == 2L,
            identical(vapply(manifest$traits, `[[`, "", "trait_id"), c("02", "01")))
  for (trait in manifest$traits) {
    stopifnot(identical(vapply(trait$categories, `[[`, 0, "numeric_value"), c(1, 2, 7)))
  }
}

score_bound_fixture <- function(spec, dir, backend, timeout = 30) {
  score_responses(spec, dir, backend = backend, timeout = timeout, recovery_safe = TRUE)
}

check_observations <- function(state, complete) {
  data <- state$data
  stopifnot(identical(state$run_status, if (complete) "completed" else "submitted"),
            data$decisions$known_invocations == if (complete) 2L else 0L,
            data$submission_certainty$accepted == if (complete) 2L else 0L,
            data$results == if (complete) 4L else 0L,
            data$attempts == 2L, data$retry_operations == 0L,
            data$unresolved_submissions == 0L)
}

if (phase == "initial") {
  rubric <- rubric_spec("001", "Synthetic writing", list(
    rubric_trait("02", "Clarity", "Assess clarity.", c("00" = 1, "01" = 2, "02" = 7)),
    rubric_trait("01", "Evidence", "Assess evidence.", c("00" = 1, "01" = 2, "02" = 7))))
  writeLines(c('{"item_id":"007","text":"Same synthetic response."}',
               '{"item_id":"009","text":"Same synthetic response."}'), "source.jsonl")
  spec <- function(route, mode, grouping = list(mode = "auto", max_questions_per_request = cap)) {
    scoring_spec(route[[1L]], route[[2L]], route[[3L]], "source.jsonl", rubric,
      schema_version = 4L, capture = "full",
      execution = execution_spec(mode, concurrency = 2L, request_grouping = grouping))
  }
  fixture <- file.path(root, "custom-mock.json")
  writeLines('{"fixture_version":1,"members":{"01":{"outcome":"invalid_distribution"}}}', fixture)
  for (mode in modes) {
    grouped <- spec(mock, mode)
    plan <- plan_scoring(grouped, backend)$data
    independent <- spec(mock, mode, list(mode = "single", max_questions_per_request = 1L))
    single_plan <- plan_scoring(independent, backend)$data
    preview <- preview_scoring(grouped, "007", backend = backend)$data
    stopifnot(plan$logical_tasks == 4L, plan$requests == 2L, single_plan$requests == 4L,
              identical(vapply(preview$questions, `[[`, "", "trait_id"), c("02", "01")))
    ordinary <- score_responses(grouped, path_for(mode, "ordinary"), backend,
                                mock_fixture = fixture, timeout = 30)
    stopifnot(identical(ordinary$schema_version, 1L), identical(ordinary$outcome, "partial"),
              ordinary$counts$successful_results == 2L, ordinary$counts$unsuccessful_results == 2L)
    scored <- score_bound_fixture(grouped, path_for(mode, "complete"), backend)
    stopifnot(identical(scored, read_scoring_run(scored$store)),
              identical(scored$outcome, "completed"), scored$counts$planned_requests == 2L)
    # An outcome write may be interrupted after dispatch. Keep the original
    # synchronized identity and proof usable in the fresh-session phase.
    writeLines("{", file.path(scored$store, "run-outcome.json"))
    stopifnot(identical(read_scoring_run(scored$store)$outcome, "unknown"))
    for (event in c("lost-prepare", "lost-start")) {
      dir <- path_for(mode, event)
      interrupted <- tryCatch(
        score_bound_fixture(grouped, dir, interrupt_console),
        rubricllm_scoring_interrupted = identity
      )
      stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
                file.exists(file.path(dir, "interrupted-after-commit")),
                identical(interrupted$run, read_scoring_run(dir)),
                identical(interrupted$run$outcome, "unknown"),
                is.null(interrupted$run$source_manifest_sha256) == (event == "lost-prepare"))
    }
    if (mode == "bulk_live") {
      dir <- path_for(mode, "timed-out-start")
      expired <- tryCatch(score_bound_fixture(grouped, dir, interrupt_console, timeout = 12),
                          rubricllm_backend_timeout = identity)
      stopifnot(inherits(expired, "rubricllm_backend_timeout"),
                file.exists(file.path(dir, "timed-out-after-commit")),
                identical(expired$run, read_scoring_run(dir)),
                identical(expired$run$outcome, "unknown"),
                !is.null(expired$run$source_manifest_sha256))
    }
    for (route in routes) {
      prepared <- score_bound_fixture(spec(route, mode), path_for(mode, route[[1L]]), backend)
      stopifnot(identical(prepared$outcome, "prepared"), prepared$counts$planned_requests == 2L,
                prepared$counts$successful_results == 0L)
    }
    interrupted <- tryCatch(
      score_bound_fixture(grouped, competing[[mode]], interrupt_console),
      rubricllm_scoring_interrupted = identity
    )
    stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
              is.null(interrupted$run$source_manifest_sha256))
  }
  denied <- tryCatch(score_bound_fixture(spec(mock, "live"), sync_failure, interrupt_console),
                     rubricllm_run_storage_error = identity)
  stopifnot(inherits(denied, "rubricllm_run_storage_error"),
            dir.exists(file.path(sync_failure, "scoring.json")),
            !file.exists(file.path(sync_failure, "unexpected-prepare")))
  failed <- tryCatch(score_bound_fixture(spec(mock, "live"), unproved, interrupt_console),
                     rubricllm_backend_protocol_error = identity)
  stopifnot(inherits(failed, "rubricllm_backend_protocol_error"),
            nzchar(read_scoring_run(unproved)$preparation_identity))
  cat("Initial R session verified both live modes, lost replies, timeout and production preparations.\n")
} else {
  for (mode in modes) {
    events <- c("complete", "lost-prepare", "lost-start", if (mode == "bulk_live") "timed-out-start")
    for (event in events) {
      first <- read_scoring_run(path_for(mode, event))
      before <- scoring_status(first, backend)
      run <- read_scoring_run(first$store)
      stopifnot(identical(first$run_id, run$run_id),
                identical(first$preparation_identity, run$preparation_identity),
                identical(first$source_manifest_sha256, run$source_manifest_sha256))
      check_identity(run, before)
      check_observations(before, event != "lost-prepare")
      for (i in seq_len(2L)) {
        resumed <- resume_scoring(run, backend, timeout = 30)
        run <- read_scoring_run(first$store)
        stopifnot(!is.null(run$source_manifest_sha256))
        check_identity(run, resumed)
        check_observations(resumed, TRUE)
      }
      check_observations(scoring_status(run, backend), TRUE)
    }
    for (route in routes) {
      run <- read_scoring_run(path_for(mode, route[[1L]]))
      state <- scoring_status(run, backend)
      check_identity(run, state)
      check_observations(state, FALSE)
      gate <- tryCatch(resume_scoring(run, backend), rubricllm_backend_command_error = identity)
      stopifnot(inherits(gate, "rubricllm_backend_command_error"),
                identical(gate$category, "unsupported_capability"),
                grepl("Bound production rubric dispatch is unavailable", conditionMessage(gate), fixed = TRUE))
    }
  }
  for (operation in list(scoring_status, resume_scoring, stop_scoring)) {
    refused <- tryCatch(operation(unproved, backend), rubricllm_run_identity_error = identity)
    stopifnot(inherits(refused, "rubricllm_run_identity_error"),
              identical(refused$cause$category, "not_found"))
  }
  stopifnot(!file.exists(file.path(unproved, "preparation-proof.json")))
  for (mode in modes) {
    dir <- competing[[mode]]
    resumed <- tryCatch(resume_scoring(dir, interrupt_console),
                        rubricllm_run_identity_error = identity)
    receipt <- file.path(dir, "preparation-proof.json")
    winner <- file.path(dir, "winning-proof.json")
    sha <- function(path) digest::digest(path, file = TRUE, algo = "sha256")
    stopifnot(identical(sha(receipt), sha(winner)))
    if (mode == "live") {
      stopifnot(inherits(resumed, "rubricllm_run_identity_error"),
                !file.exists(file.path(dir, "unexpected-start")))
    } else {
      check_identity(read_scoring_run(dir), resumed)
      check_observations(resumed, TRUE)
    }
  }
  cat(paste(
    "Fresh R verified both modes on the original seals and replayed the same attempts.",
    "Each completed run had four results, two physical invocations and zero retries.",
    "Production stayed locally prepared and missing proof blocked recovery.",
    "Sync failure blocked prepare. A fresh session's exact receipt was reused and its conflicting receipt blocked start.\n"
  ))
}
