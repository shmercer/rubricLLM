# Each phase runs in a fresh R session with the installed package.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
provider <- args[[1L]]
phase <- args[[2L]]
split <- args[[3L]] == "split"
case <- args[[3L]]
store <- "store"
collect <- function(...) {
  collect_scoring_batch(store, wait_seconds = 3, progress = FALSE, save_reference = TRUE, ...)
}
expect_error <- function(value, class) {
  error <- tryCatch(force(value), error = identity)
  if (!inherits(error, class)) stop(error)
  invisible(error)
}
write_cut <- function(reply, name) writeLines(attr(reply, "bundle_id"), paste0(name, ".txt"))
snapshot <- function() {
  tools::md5sum(list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE))
}

switch(phase,
  prepare = {
    setup <- check_setup(provider, quiet = TRUE, details = TRUE)
    stopifnot(setup$build$status == "verified",
              "consolidated_native_batch_backend" %in% setup$build$roles)
    input <- rubric_responses(data.frame(
      ID = c("001", "1", "003", "4"),
      text = c("Add a covered bench.", "Plant a maple by the gate.",
               "Wooden seats suit the garden.", "The path needs a place to rest.")
    ))
    rubric <- rubric_spec("park", "Park proposal", list(
      rubric_trait("01", "Clarity", "Assess how clear the proposal is.", c(top = 0, middle = 5)),
      rubric_trait("02", "Support", "Assess the reasons given.", c("001" = 1, middle = 9))
    ))
    endpoint <- switch(provider, openai = "responses", anthropic = "messages",
                       gemini = "models.generate_content")
    model <- switch(provider, openai = "gpt-6-luna", anthropic = "claude-haiku-5-5",
                    gemini = "gemini-3.5-flash-lite")
    mechanism <- switch(provider, openai = "openai.responses.text.format",
                         anthropic = "anthropic.messages.output_config.format",
                         gemini = "gemini.generate_content.response_json_schema")
    spec <- scoring_spec(provider, endpoint, model, input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 500L),
      execution = execution_spec("batch_native", grouping = "grouped",
                                 explanations = TRUE, cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native", native_mechanism = mechanism))
    expect_error(prepare_scoring_batch(spec, "invalid", max_job_requests = 1.5), "simpleError")
    run <- prepare_scoring_batch(spec, store, max_job_requests = if (split) 2L,
      queue_input_tokens = if (provider == "openai" && split) 500000,
      queue_utilization_percent = if (provider == "openai" && split) 75L)
    if (provider == "anthropic") {
      expected <- paste(if (split) 2L else 1L, "original Messages Batch jobs")
      stopifnot(expected %in% capture.output(print(run)))
    }
    local <- scoring_status(store)
    capacity <- local$data[[paste0(provider, "_capacity")]]
    stopifnot(run$outcome == "prepared", local$data$batch$accepted_jobs == 0L,
              capacity$original_job_count == if (split) 2L else 1L)
    if (split) {
      page <- scoring_status(store, original_job_offset = 1L)
      stopifnot(length(page$data$original_jobs) == 1L,
                page$data$original_jobs[[1L]]$ordinal == 1L,
                page$data$batch$jobs == 2L)
    }
    if (provider == "openai" && split) {
      stopifnot(capacity$queue_source == "caller", capacity$queue_utilization_percent == 75L)
    }
    cat(provider, "prepared", capacity$original_job_count, "job(s)\n")
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(run$batch$summary$accepted_jobs == 1L)
  },
  submit_interrupted = {
    error <- expect_error(submit_scoring_batch(store), "rubricllm_backend_protocol_error")
    stopifnot(error$exit_status %in% c(73L, 77L))
    expect_error(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
  },
  uncertain = {
    status <- scoring_status(store)
    stopifnot(status$data$batch$accepted_jobs == 0L,
              status$data$batch$unresolved_operations == 1L)
    reply <- collect(advance_waves = TRUE)
    stopifnot(reply$status == "partial", reply$data$batch$accepted_jobs == 0L,
              reply$data$batch$unresolved_operations == 1L,
              is.null(attr(reply, "result_reference")))
    report <- scoring_batch_coverage(store, attr(reply, "bundle_id"))
    stopifnot(report$request_counts$unresolved == 4L, report$request_counts$retry_eligible == 0L,
              all(report$attempts$outcome == "acceptance_unresolved"),
              all(is.na(report$assessments$primary_score)),
              all(nzchar(report$assessments$original_attempt_id)))
  },
  failed_job = {
    reply <- collect()
    stopifnot(reply$status == "partial", is.null(attr(reply, "result_reference")))
    report <- scoring_batch_coverage(store, attr(reply, "bundle_id"))
    stopifnot(report$overall$planned_scores == 8L, report$overall$admitted_scores == 0L,
              all(report$attempts$job_state == "failed"),
              all(report$attempts$job_error_code == 1L),
              all(report$assessments$job_error_code == 1L),
              all(is.na(report$attempts$provider_code)),
              all(report$attempts$outcome == "terminal_job_failure"))
    before <- snapshot()
    discovered <- list_scoring_runs(store)
    stopifnot(nrow(discovered) == 1L, is.na(discovered$status),
              discovered$verification == "unverifiable", discovered$planned_tasks == 8,
              identical(discovered$provider_outcome_unresolved, FALSE),
              grepl("1 failed", discovered$detail, fixed = TRUE),
              identical(snapshot(), before))
  },
  partial = {
    reply <- collect()
    stopifnot(reply$status == "partial", reply$data$batch$accepted_jobs == 1L,
              is.null(attr(reply, "result_reference")))
    write_cut(reply, "partial")
  },
  partial_reopen = {
    partial <- scoring_batch_coverage(store, readLines("partial.txt"))
    stopifnot(partial$overall$planned_scores == 8L, nrow(partial$usage) == 4L,
              any(partial$by_essay$admitted_scores == 0L),
              any(partial$usage$member_state == "no_accepted_job"),
              partial$overall$available_explanations <= partial$overall$admitted_scores,
              nrow(partial$assessments) == 8L, !anyNA(partial$assessments$original_attempt_id),
              any(partial$assessments$outcome == "not_submitted"),
              partial$request_counts$unresolved >= 2L,
              all(is.na(partial$attempts$provider_message)))
  },
  settle = {
    answer <- collect(advance_waves = split)
    if (is.null(attr(answer, "result_reference"))) print(answer$data$collection)
    stopifnot(!is.null(attr(answer, "result_reference")))
    if (provider == "gemini" && split) {
      stopifnot(answer$status == "partial", !is.null(answer$next_action))
    } else stopifnot(answer$status == "ok")
    write_cut(answer, "original")
  },
  original_reopen = {
    local <- scoring_status(store)
    stopifnot(local$data$batch$accepted_jobs == if (split) 2L else 1L)
    original <- scoring_batch_coverage(store, inspect_retries = TRUE)
    stopifnot(original$overall$planned_scores == 8L, nrow(original$usage) == 4L,
              !anyNA(original$usage$observation_id), !anyDuplicated(original$usage$observation_id),
              original$overall$requested_explanations == 8L,
              original$overall$available_explanations <= original$overall$admitted_scores,
              identical(original$cut$bundle_id, readLines("original.txt")))
    stopifnot(nrow(original$assessments) == 8L, nrow(original$attempts) == 4L,
              all(is.na(original$attempts$provider_message)),
              all(original$assessments$primary_score[!original$assessments$score_admitted] %in% NA_real_),
              original$request_counts$unresolved == 0L)
    if (split) {
      stopifnot(original$overall$admitted_scores < 8L,
                original$request_counts$failed > 0L,
                any(original$assessments$outcome == "terminal_failure"))
    }
    if (provider == "gemini") {
      stopifnot(!any(original$attempts$retry_eligible), original$request_counts$retry_eligible == 0L)
      if (split) stopifnot(setequal(stats::na.omit(original$attempts$provider_code), c("13", "14")))
      inspection <- retry_scoring_batch(store, inspect = TRUE)
      stopifnot(identical(inspection$dispatch_qualified, FALSE),
                length(inspection$candidates) == if (split) 2L else 0L)
      expect_error(retry_scoring_batch(store), "rubricllm_scoring_batch_unsupported")
    } else {
      inspection <- retry_scoring_batch(store, inspect = TRUE)
      if (split) {
        expected_codes <- if (provider == "openai") "batch_expired" else c("api_error", "expired")
        stopifnot(any(inspection$eligible), any(!inspection$eligible),
                  original$request_counts$retry_eligible == sum(inspection$eligible),
                  setequal(stats::na.omit(original$attempts$provider_code), expected_codes))
        writeLines(inspection$item_id[inspection$eligible], "eligible.txt")
      } else {
        stopifnot(!any(inspection$eligible))
        expect_error(retry_scoring_batch(store), "rubricllm_batch_retry_selection_error")
      }
    }
    print(original)
  },
  retry_interrupt = {
    ids <- if (provider == "openai") readLines("eligible.txt")[[1L]]
    error <- expect_error(retry_scoring_batch(store, item_ids = ids, progress = FALSE),
                          "rubricllm_backend_protocol_error")
    stopifnot(error$exit_status == 77L)
  },
  retry_start = {
    ids <- if (provider == "openai") readLines("eligible.txt")[[1L]]
    reply <- retry_scoring_batch(store, item_ids = ids, progress = FALSE)
    stopifnot(reply$data$selected_requests >= 1L)
  },
  retry_pending = {
    ids <- readLines("eligible.txt")
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(sum(report$eligible) == 1L, identical(report$item_id[report$eligible], ids[[2L]]),
              !any(report$dispatch_ready))
    coverage <- scoring_batch_coverage(store, inspect_retries = TRUE)
    stopifnot(coverage$request_counts$retry_eligible == 1L,
              coverage$request_counts$retry_dispatch_ready == 0L,
              identical(coverage$cut$bundle_id, readLines("original.txt")),
              coverage$overall$admitted_scores == 4L)
  },
  retry_wait = {
    ids <- if (provider == "openai") readLines("eligible.txt")[[1L]]
    expected <- if (is.null(ids)) length(readLines("eligible.txt")) else length(ids)
    reply <- retry_scoring_batch(store, item_ids = ids, wait_seconds = 8, progress = FALSE)
    stopifnot(reply$status == "ok", reply$data$successful_requests == expected)
  },
  cumulative = {
    answer <- collect()
    stopifnot(answer$status == "ok", !is.null(attr(answer, "result_reference")))
    write_cut(answer, "combined")
  },
  combined_reopen = {
    original <- scoring_batch_coverage(store, inspect_retries = provider == "openai")
    combined <- scoring_batch_coverage(store, include_retries = TRUE,
                                       inspect_retries = provider == "openai")
    partial <- scoring_batch_coverage(store, readLines("partial.txt"))
    stopifnot(combined$overall$planned_scores == 8L,
              combined$overall$admitted_scores > original$overall$admitted_scores,
              nrow(combined$usage) == 4L + if (provider == "openai") 1L else length(readLines("eligible.txt")),
              !anyDuplicated(combined$usage$observation_id),
              combined$cut$bundle_id == readLines("combined.txt"),
              original$cut$bundle_id == readLines("original.txt"),
              partial$overall$planned_scores == 8L)
    before <- snapshot()
    discovered <- list_scoring_runs(store)
    stopifnot(nrow(discovered) == 1L, discovered$planned_tasks == 8,
              grepl("including follow-up jobs", discovered$detail, fixed = TRUE),
              identical(snapshot(), before))
    if (provider == "openai") {
      stopifnot(original$request_counts$retry_dispatch_ready == 1L,
                combined$request_counts$retry_dispatch_ready == 1L)
    }
    print(combined$overall)
  },
  stop("Unknown phase")
)
cat(provider, case, phase, "passed\n")
