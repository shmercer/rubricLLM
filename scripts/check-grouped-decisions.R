# Invoked in distinct vanilla R sessions by the socket-denied installed check.
library(rubricLLM)

args <- commandArgs(trailingOnly = TRUE)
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
cap <- 9L

check_identity <- function(run, state) {
  data <- state$data
  seal <- run$source_manifest_sha256
  stopifnot(identical(state$run_id, run$run_id), identical(state$artifacts$store, run$store),
            identical(data$preparation$source_manifest_sha256, seal),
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
  for (mode in modes) {
    grouped <- spec(mock, mode)
    plan <- plan_scoring(grouped, backend)$data
    independent <- spec(mock, mode, list(mode = "single", max_questions_per_request = 1L))
    single_plan <- plan_scoring(independent, backend)$data
    preview <- preview_scoring(grouped, "007", backend = backend)$data
    stopifnot(plan$logical_tasks == 4L, plan$requests == 2L, single_plan$requests == 4L,
              identical(vapply(preview$questions, `[[`, "", "trait_id"), c("02", "01")))
    scored <- score_responses(grouped, path_for(mode, "complete"), backend = backend, timeout = 30)
    stopifnot(identical(scored$outcome, "completed"), scored$counts$planned_requests == 2L)
    for (event in c("lost-prepare", "lost-start")) {
      dir <- path_for(mode, event)
      interrupted <- tryCatch(
        score_responses(grouped, dir, backend = interrupt_console, timeout = 30),
        rubricllm_scoring_interrupted = identity
      )
      stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
                file.exists(file.path(dir, "interrupted-after-commit")),
                identical(interrupted$run, read_scoring_run(dir)),
                identical(interrupted$run$outcome, "unknown"),
                is.null(interrupted$run$source_manifest_sha256) == (event == "lost-prepare"))
    }
    for (route in routes) {
      prepared <- score_responses(spec(route, mode), path_for(mode, route[[1L]]), backend = backend)
      stopifnot(identical(prepared$outcome, "prepared"), prepared$counts$planned_requests == 2L,
                prepared$counts$successful_results == 0L)
    }
  }
  failed <- tryCatch(score_responses(spec(mock, "live"), unproved, backend = interrupt_console),
                     rubricllm_backend_protocol_error = identity)
  stopifnot(inherits(failed, "rubricllm_backend_protocol_error"),
            nzchar(read_scoring_run(unproved)$preparation_identity))
  cat("Initial R session verified both live modes, lost replies and production preparations.\n")
} else {
  for (mode in modes) {
    for (event in c("complete", "lost-prepare", "lost-start")) {
      first <- read_scoring_run(path_for(mode, event))
      before <- scoring_status(first, backend)
      run <- read_scoring_run(first$store)
      stopifnot(identical(first$run_id, run$run_id),
                identical(first$preparation_identity, run$preparation_identity))
      check_identity(run, before)
      check_observations(before, event != "lost-prepare")
      for (i in seq_len(2L)) {
        resumed <- resume_scoring(run, backend, timeout = 30)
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
  cat(paste(
    "Fresh R verified both modes on the original seals and replayed the same attempts.",
    "Each completed run had four results, two physical invocations and zero retries.",
    "Production stayed locally prepared and missing proof blocked recovery.\n"
  ))
}
