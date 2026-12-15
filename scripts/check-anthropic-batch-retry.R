# Each phase uses the installed public package in a fresh R process.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
phase <- args[[1L]]
case <- args[[2L]]
store <- "store"
selected <- if (case == "selected") "007"
n_retry <- if (is.null(selected)) 2L else 1L
retry <- function(...) retry_scoring_batch(store, item_ids = selected, ...)
collect <- function(...) collect_scoring_batch(store, save_reference = TRUE,
                                                deadline_seconds = 5, progress = FALSE, ...)
fails_as <- function(expr, class) {
  failure <- tryCatch(force(expr), error = identity)
  if (inherits(failure, "error") && !inherits(failure, class)) stop(failure)
  stopifnot(inherits(failure, class))
  failure
}
settle <- function() {
  for (i in seq_len(4L)) {
    answer <- collect()
    if (answer$status == "ok") return(answer)
  }
  stop("Synthetic Messages Batch did not settle.")
}

switch(phase,
  prepare = {
    levels <- c(low = 0, middle = 2, high = 5)
    rubric <- rubric_spec("001", "Synthetic", list(
      rubric_trait("01", "Quality", "Assess clarity", levels),
      rubric_trait("02", "Reasoning", "Assess reasoning", levels)
    ))
    input <- rubric_responses(data.frame(ID = c("007", "7", "021"),
                                         text = c("Synthetic A", "Synthetic B", "Synthetic C")))
    model <- if (case == "selected") "claude-haiku-5-5" else "claude-sonnet-5-5"
    spec <- scoring_spec("anthropic", "messages", model, input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 4096L),
      execution = execution_spec("batch_native", grouping = "grouped", cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "anthropic.messages.output_config.format"))
    run <- prepare_scoring_batch(spec, store)
    stopifnot(run$outcome == "prepared", run$batch$summary$jobs == 1L)
    invisible(fails_as(retry_scoring_batch(store, inspect = TRUE), "rubricllm_result_reference_error"))
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(run$outcome == "submitted", length(run$batch$accepted_jobs) == 1L)
  },
  incomplete = {
    answer <- collect()
    stopifnot(answer$status == "partial", is.null(answer$data$settled_cut))
    invisible(fails_as(retry_scoring_batch(store, inspect = TRUE), "rubricllm_result_reference_error"))
  },
  original = {
    answer <- settle()
    stopifnot(!is.null(answer$data$settled_cut))
    audit <- scoring_batch_provenance(store)
    stopifnot(nrow(audit$results) == 6L, sum(audit$results$status == "complete") == 2L)
    saveRDS(audit, "original.rds")
  },
  inspect = {
    eligibility <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(nrow(eligibility) == 3L, identical(sort(eligibility$item_id[eligibility$eligible]), c("007", "7")),
              identical(eligibility$item_id[eligibility$reason == "successful"], "021"),
              all(lengths(eligibility$trait_ids) == 2L), all(lengths(eligibility$task_ids) == 2L))
    invisible(fails_as(retry_scoring_batch(store, c("007", "021")), "rubricllm_batch_retry_selection_error"))
  },
  wrong_key = {
    error <- fails_as(retry(), "rubricllm_backend_command_error")
    stopifnot(grepl("original Anthropic key", conditionMessage(error), fixed = TRUE))
  },
  cut = {
    error <- fails_as(retry(), "rubricllm_backend_protocol_error")
    stopifnot(error$exit_status == 77L)
  },
  pending = {
    answer <- collect()
    stopifnot(answer$status == "partial", is.null(attr(answer, "result_reference")),
              grepl("acceptance is unresolved", answer$error$message, fixed = TRUE))
    invisible(fails_as(scoring_batch_provenance(store, include_retries = TRUE),
                       "rubricllm_result_reference_error"))
  },
  accepted = {
    answer <- retry(progress = TRUE)
    stopifnot(answer$status == "ok", answer$data$selected_requests == n_retry,
              answer$data$retried_requests == n_retry, answer$data$eligible_requests == 2L,
              answer$data$create_receipt$remote_id == "msgbatch_2")
  },
  uncertain = {
    answer <- retry()
    stopifnot(answer$status == "partial", answer$data$retried_requests == 0L,
              is.null(answer$data$create_receipt), answer$data$selected_requests == n_retry,
              grepl("acceptance is unresolved", answer$error$message, fixed = TRUE))
  },
  combined = {
    answer <- settle()
    stopifnot(answer$data$batch$accepted_jobs == 2L, !is.null(attr(answer, "result_reference")))
    writeLines(attr(answer, "bundle_id"), "combined.txt")
    answer <- retry()
    stopifnot(answer$data$retried_requests == n_retry, answer$data$successful_requests == n_retry)
  },
  reopen = {
    old <- readRDS("original.rds")
    current <- scoring_batch_provenance(store)
    stopifnot(identical(current$results, old$results), identical(current$members, old$members),
              identical(current$manifest, old$manifest))
    id <- readLines("combined.txt")
    combined <- scoring_batch_provenance(store, include_retries = TRUE)
    named <- scoring_batch_provenance(store, id, include_retries = TRUE)
    stopifnot(identical(combined$manifest$bundle_id, id), identical(combined$results, named$results),
              identical(combined$results[seq_len(6L), ], old$results),
              nrow(combined$results) == 6L + 2L * n_retry)
    scores <- as_score_table(combined)
    stopifnot(sum(!is.na(scores$primary_score)) == 2L * (1L + n_retry))
    usage <- scoring_batch_usage(store, include_retries = TRUE)
    stopifnot(nrow(usage) == 3L + n_retry, !anyDuplicated(usage$observation_id),
              all(usage$n_results == 2L), sum(is.na(usage$input_tokens)) == 2L,
              sum(usage$input_tokens == 0, na.rm = TRUE) == n_retry,
              sum(usage$input_tokens, na.rm = TRUE) == 7,
              all(is.na(usage$reported_cost_amount)),
              sum(!is.na(usage$parent_receipt_sha256)) == n_retry)
    original_usage <- scoring_batch_usage(store)
    stopifnot(nrow(original_usage) == 3L,
              identical(original_usage$observation_id, usage$observation_id[seq_len(3L)]))
  },
  slot_used = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(!any(report$eligible), sum(report$reason == "retry_slot_used") == 2L)
    failure <- fails_as(retry_scoring_batch(store, "7"), "rubricllm_batch_retry_selection_error")
    stopifnot(grepl("slot is already used", conditionMessage(failure), fixed = TRUE))
  },
  stop("Unknown installed acceptance phase.")
)
cat(case, phase, "passed\n")
