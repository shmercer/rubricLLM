# Installed public R check. Each phase runs in a fresh R session.
args <- commandArgs(trailingOnly = TRUE)
library(rubricLLM)
store <- "store"
sequence <- args[[2L]] == "sequence"
selection <- if (args[[2L]] == "selected") "007"
n_retry <- if (is.null(selection)) 2L else 1L
retry <- function(...) retry_scoring_batch(store, item_ids = selection, ...)
expect_error <- function(expr, class) {
  error <- tryCatch(force(expr), error = identity)
  if (!inherits(error, class)) {
    if (inherits(error, "error")) stop(error)
    stop("Expected ", class, ".", call. = FALSE)
  }
  invisible(error)
}
collect <- function() collect_scoring_batch(store, save_reference = TRUE,
                                             deadline_seconds = 15, max_polls = 1L,
                                             progress = FALSE)
settle <- function() {
  for (i in seq_len(4L)) {
    answer <- collect()
    if (answer$status == "ok") return(answer)
  }
  stop("Synthetic Batch did not settle.")
}

switch(args[[1L]],
  prepare = {
    levels <- c(low = 0, high = 5)
    rubric <- rubric_spec("001", "Synthetic", list(
      rubric_trait("01", "Quality", "Assess clarity", levels),
      rubric_trait("02", "Reasoning", "Assess reasoning", levels)
    ))
    input <- rubric_responses(data.frame(ID = c("007", "7", "021"),
                                         text = c("Synthetic A", "Synthetic B", "Synthetic C")))
    spec <- scoring_spec("openai", "responses", "gpt-6-luna", input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 300L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped", cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "openai.responses.text.format"))
    run <- prepare_scoring_batch(spec, store)
    stopifnot(run$batch$summary$jobs == 1L)
    expect_error(retry(inspect = is.null(selection)), "rubricllm_scoring_batch_unsupported")
  },
  submit = {
    submitted <- submit_scoring_batch(store)
    stopifnot(!is.null(submitted$batch$create_receipt))
    pending <- collect_scoring_batch(store, wait_seconds = 0.5, poll_interval_seconds = 0.1,
                                     save_reference = TRUE, progress = FALSE)
    stopifnot(identical(pending$status, "partial"), is.null(pending$data$settled_cut))
    err <- expect_error(retry(), "rubricllm_result_reference_error")
    stopifnot(grepl("collect_scoring_batch(save_reference = TRUE)", conditionMessage(err), fixed = TRUE))
  },
  original = {
    settled <- settle()
    stopifnot(!is.null(settled$data$settled_cut))
    before <- scoring_batch_coverage(store)
    stopifnot(before$overall$planned_scores == 6L, before$overall$admitted_scores == 2L,
              before$planned_requests == 3L)
    saveRDS(scoring_batch_provenance(store), "original.rds")
  },
  inspect = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(nrow(report) == 3L, identical(sort(report$item_id[report$eligible]), c("007", "7")),
              identical(report$item_id[report$reason == "successful"], "021"),
              all(lengths(report$trait_ids) == 2L))
    expect_error(retry_scoring_batch(store, c("007", "021")), "rubricllm_batch_retry_selection_error")
    expect_error(retry_scoring_batch(store, "missing"), "rubricllm_batch_retry_selection_error")
  },
  expanded_gate = {
    original <- read_scoring_run(store)$batch
    stopifnot(is.null(original$original_shards), length(original$accepted_jobs) == 1L,
              !is.null(original$create_receipt), !is.null(original$create_proof_sha256))
    expanded <- normalizePath("expanded-judgmentllm", mustWork = TRUE)
    for (inspect in c(TRUE, FALSE)) {
      err <- expect_error(
        retry_scoring_batch(store, item_ids = if (!inspect) "007", backend = expanded,
                            inspect = inspect, progress = FALSE),
        "rubricllm_scoring_batch_unsupported"
      )
      stopifnot(identical(err$category, "unsupported_capability"),
                grepl("package payload fingerprint", conditionMessage(err), fixed = TRUE),
                !grepl("openai_expanded_original_wave_backend", conditionMessage(err), fixed = TRUE))
    }
  },
  wrong_key = {
    err <- expect_error(retry(), "rubricllm_backend_command_error")
    stopifnot(identical(err$category, "retry_account_unverified"), !err$retryable)
  },
  original_after_refusal = {
    before <- readRDS("original.rds")
    result <- collect()
    stopifnot(result$status == "ok", result$data$batch$jobs == 1L,
              identical(result$data$settled_cut$bundle_id, before$manifest$bundle_id),
              identical(scoring_batch_provenance(store)$results, before$results),
              is.null(attr(result, "result_reference")))
  },
  selected_first = {
    answer <- retry_scoring_batch(store, item_ids = "007")
    stopifnot(answer$status == "ok", answer$data$retried_requests == 1L,
              answer$data$eligible_requests == 2L)
    saveRDS(answer$data$create_receipt, "selected-receipt.rds")
  },
  selected_collected = {
    answer <- settle()
    stopifnot(answer$status == "ok", !is.null(attr(answer, "result_reference")))
    selected <- retry_scoring_batch(store, item_ids = "007")
    stopifnot(identical(selected$data$create_receipt, readRDS("selected-receipt.rds")),
              selected$data$successful_requests == 1L)
    saveRDS(attr(answer, "result_reference")$bundle_id, "selected-id.rds")
  },
  remaining_inspect = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(identical(report$item_id[report$eligible], "7"),
              identical(report$item_id[report$reason == "superseded"], "007"))
  },
  remaining_retry = {
    answer <- retry_scoring_batch(store)
    stopifnot(answer$status == "ok", answer$data$retried_requests == 1L,
              answer$data$eligible_requests == 1L, answer$data$selected_requests == 1L,
              !identical(answer$data$create_receipt, readRDS("selected-receipt.rds")))
    saveRDS(answer$data$create_receipt, "accepted.rds")
  },
  interrupted = {
    expect_error(retry(), "rubricllm_backend_protocol_error")
  },
  lost = {
    progress <- character()
    answer <- withCallingHandlers(retry(progress = TRUE), message = function(event) {
      progress <<- c(progress, trimws(conditionMessage(event)))
      invokeRestart("muffleMessage")
    })
    phases <- grepl("^Batch retry \\| ", progress)
    progress[phases] <- sub(" \\| [0-9]+ s elapsed$", "", progress[phases])
    progress <- progress[!phases | !duplicated(progress)]
    stopifnot(answer$status == "partial", answer$data$retried_requests == 0L,
              is.null(answer$data$create_receipt), answer$data$selected_requests == n_retry,
              identical(progress, c("Batch retry | Verifying the original cut",
                                    "Batch retry | Processing the saved retry",
                                    "Batch: Checking the saved retry.",
                                    "Batch: Retry acceptance unresolved.",
                                    "Batch retry | Saved retry outcome verified")))
    saveRDS(answer$data$retry_shard_id, "pending-shard.rds")
  },
  uncertain = {
    answer <- retry()
    stopifnot(answer$status == "partial", answer$data$retried_requests == 0L,
              identical(answer$data$retry_shard_id, readRDS("pending-shard.rds")))
  },
  recover = {
    answer <- retry()
    stopifnot(answer$status == "ok", answer$data$retried_requests == n_retry,
              answer$data$eligible_requests == 2L, answer$data$successful_requests == 0L,
              answer$data$remaining_failed_requests == n_retry)
    if (is.null(selection)) {
      stopifnot(identical(answer$data$retry_shard_id, readRDS("pending-shard.rds")))
    }
    saveRDS(answer$data$create_receipt, "accepted.rds")
  },
  pending_collection = {
    partial <- collect()
    bundle_id <- attr(partial, "bundle_id")
    stopifnot(partial$status == "partial", is.null(attr(partial, "result_reference")),
              is.character(bundle_id), length(bundle_id) == 1L, nzchar(bundle_id))
    if (sequence) {
      prior <- scoring_batch_provenance(store, include_retries = TRUE)
      stopifnot(identical(prior$manifest$bundle_id, readRDS("selected-id.rds")))
    } else {
      expect_error(scoring_batch_provenance(store, include_retries = TRUE),
                   "rubricllm_result_reference_error")
    }
    partial_audit <- scoring_batch_provenance(store, bundle_id, include_retries = TRUE)
    stopifnot(partial_audit$verification == "verified")
  },
  collect = {
    final <- settle()
    stopifnot(!is.null(attr(final, "result_reference")))
    saveRDS(attr(final, "result_reference")$bundle_id, "combined-id.rds")
    replay <- retry()
    stopifnot(identical(replay$data$create_receipt, readRDS("accepted.rds")),
              replay$data$successful_requests == if (sequence) 1L else n_retry)
    stopifnot(replay$data$remaining_failed_requests == 0L)
    expect_error(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
  },
  reopen = {
    before <- readRDS("original.rds")
    original <- scoring_batch_provenance(store)
    named_original <- scoring_batch_provenance(store, before$manifest$bundle_id)
    combined <- scoring_batch_provenance(store, include_retries = TRUE)
    named_combined <- scoring_batch_provenance(store, readRDS("combined-id.rds"), include_retries = TRUE)
    report <- retry_scoring_batch(store, inspect = TRUE)
    expired_items <- c("007", "7")
    retried_items <- if (n_retry == 1L) "007" else expired_items
    stopifnot(nrow(report) == 3L,
              identical(report$item_id[report$reason == "successful"], "021"),
              identical(sort(report$item_id[report$reason == "superseded"]), retried_items),
              identical(sort(report$item_id[report$eligible]), setdiff(expired_items, retried_items)),
              all(lengths(report$trait_ids) == 2L))
    usage <- scoring_batch_usage(store, include_retries = TRUE)
    original_usage <- scoring_batch_usage(store)
    summary <- summary(combined)
    attempt <- !is.na(usage$parent_receipt_sha256)
    expired <- original_usage$member_state == "provider_error"
    scores <- as_score_table(combined)
    planned <- scoring_batch_coverage(store)
    if (sequence) {
      prior <- scoring_batch_provenance(store, readRDS("selected-id.rds"), include_retries = TRUE)
      stopifnot(nrow(prior$results) == 8L)
    }
    stopifnot(identical(before$manifest, original$manifest),
              identical(original$results, named_original$results),
              identical(original$results, before$results),
              identical(combined$results, named_combined$results),
              nrow(combined$results) == 6L + 2L * n_retry,
              length(unique(combined$results$task_id)) == 6L,
              planned$planned_requests == 3L, planned$overall$planned_scores == 6L,
              sum(scores$selected_attempt) == 2L + 2L * n_retry,
              all(scores$primary_score[scores$selected_attempt] == 0),
              identical(scores$attempt_id[scores$item_id == "021"],
                        original$results$attempt_id[original$results$item_id == "021"]),
              setequal(scores$item_id[scores$selected_attempt],
                       if (n_retry == 1L) c("007", "021") else c("007", "7", "021")),
              nrow(usage) == 3L + n_retry, sum(attempt) == n_retry,
              !anyDuplicated(usage$attempt_id), !anyDuplicated(usage$observation_id),
              all(usage$n_results == 2L), all(usage$input_tokens[attempt] == 20),
              all(is.na(original_usage$input_tokens[expired])),
              all(is.na(usage$input_tokens[usage$member_state == "provider_error"])),
              summary$tokens$known_total[summary$tokens$counter == "input_tokens"] == 20 * (1 + n_retry),
              all(is.na(summary$tokens$total)), is.na(summary$estimated_cost))
  },
  stop("Unknown installed check phase.", call. = FALSE)
)
cat("PASS", args[[2L]], args[[1L]], "\n")
