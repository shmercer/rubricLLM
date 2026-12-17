# Each phase uses the installed package and opens the saved run in fresh R.
args <- commandArgs(trailingOnly = TRUE)
phase <- args[[1L]]
queue_refusal <- identical(args[[2L]], "queue-refusal")
library(rubricLLM)
store <- "store"
partitioned <- identical(args[[2L]], "partitioned")
essay_ids <- c("007", "7", "021", "21", if (partitioned) c("031", "31"))

expect_error <- function(expr, class) {
  result <- tryCatch(force(expr), error = identity)
  if (inherits(result, class)) return(invisible(result))
  if (inherits(result, "error")) stop(result)
  stop("Expected ", class, ".", call. = FALSE)
}

collect <- function(...) {
  collect_scoring_batch(store, wait_seconds = 3, poll_interval_seconds = 0.1,
                        progress = FALSE, save_reference = TRUE, ...)
}
settle <- function() {
  for (pass in seq_len(3L)) {
    resume_scoring_batch(store, max_io_steps = 256L)
    cut <- collect()
    if (cut$status == "ok") return(cut)
  }
  stop("Synthetic Batch did not settle.")
}
selected_retry <- function(...) {
  retry_scoring_batch(store, item_ids = readLines("selected.txt"), ...)
}
other_retry <- function() retry_scoring_batch(store, item_ids = readLines("first-eligible.txt"))
states <- function(reply) vapply(reply$data$original_jobs, `[[`, "", "state")
complete <- function(audit) audit$results[audit$results$status == "complete", ]
coverage <- function(audit) {
  value <- summary(audit)
  c(attempts = sum(value$members), observed = value$n_observed_attempts,
    scored = nrow(complete(audit)))
}

switch(phase,
  prepare = {
    input <- rubric_responses(data.frame(
      ID = essay_ids,
      text = c("Put a bench by the path.", "A covered bench would keep visitors dry.",
               "Add a bench in the garden.", "Shaded seats give walkers a place to rest.",
               if (partitioned) c("Put seats by the gate.", "A seat near the pond would suit walkers."))
    ))
    rubric <- rubric_spec("bench-rubric", "Bench proposal", list(
      rubric_trait("01", "Clarity", "Is the proposal clear?", c(low = 0, high = 5)),
      rubric_trait("02", "Support", "Does it give a reason?", c(low = 0, high = 5))
    ))
    spec <- scoring_spec("openai", "responses", "gpt-6-luna", input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 300L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped", cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "openai.responses.text.format"))
    run <- prepare_scoring_batch(spec, store)
    stopifnot(run$batch$summary$jobs == (if (partitioned) 3L else 2L), run$batch$summary$accepted_jobs == 0L)
    writeLines(run$run_id, "run-id.txt")
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(identical(run$outcome, "partial"), length(run$batch$accepted_jobs) == 1L)
  },
  partial_collect = {
    first <- collect()
    cut <- collect()
    stopifnot(first$status == "partial", cut$status == "partial",
              identical(states(cut), rep(c("accepted", "capacity_waiting"),
                                         c(1L, if (partitioned) 2L else 1L))),
              is.null(attr(cut, "result_reference")))
    writeLines(attr(cut, "bundle_id"), "partial-id.txt")
    saveRDS(cut$data$original_jobs[[1L]]$acceptance, "first-receipt.rds")
  },
  partial_inspect = {
    id <- readLines("partial-id.txt")
    report <- retry_scoring_batch(store, inspect = TRUE, bundle_id = id)
    stopifnot(nrow(report) == 4L, sum(report$eligible) == 1L, !any(report$dispatch_ready),
              sum(is.na(report$item_id)) == 2L, all(lengths(report$task_ids) == 2L))
    error <- expect_error(retry_scoring_batch(store, item_ids = report$item_id[report$eligible]),
                          "rubricllm_result_reference_error")
    stopifnot(grepl("Finish all original waves", conditionMessage(error), fixed = TRUE))
    expect_error(scoring_batch_provenance(store), "rubricllm_result_reference_error")
    audit <- scoring_batch_provenance(store, id)
    stopifnot(identical(coverage(audit), c(attempts = 4L, observed = 2L, scored = 2L)))
    saveRDS(audit$results, "partial-results.rds")
    writeLines(report$item_id[report$eligible], "first-eligible.txt")
  },
  advance = {
    reply <- resume_scoring_batch(store)
    stopifnot(reply$status == "partial", identical(states(reply), c(rep("accepted", 2L), if (partitioned) "capacity_waiting")),
              identical(reply$data$original_jobs[[1L]]$acceptance, readRDS("first-receipt.rds")))
  },
  original_collect = {
    cut <- settle()
    stopifnot(cut$status == "ok", !is.null(attr(cut, "result_reference")),
              identical(cut$data$original_jobs[[1L]]$acceptance, readRDS("first-receipt.rds")))
    saveRDS(cut$data$original_jobs, "original-jobs.rds")
  },
  settled_inspect = {
    audit <- scoring_batch_provenance(store)
    stopifnot(identical(coverage(audit), c(attempts = 4L, observed = 4L, scored = 2L)))
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(setequal(report$item_id, essay_ids), sum(report$eligible) == 3L,
              identical(report$dispatch_ready, report$eligible))
    error <- expect_error(retry_scoring_batch(store, item_ids = report$item_id),
                          "rubricllm_batch_retry_selection_error")
    stopifnot(grepl("Every selected essay", conditionMessage(error), fixed = TRUE))
    later_wave <- sort(setdiff(report$item_id[report$eligible], readLines("first-eligible.txt")))
    chosen <- later_wave[[1L]]
    writeLines(chosen, "selected.txt")
    if (queue_refusal) writeLines(later_wave[[2L]], "remaining.txt")
    saveRDS(audit$results, "original-results.rds")
  },
  wrong_key = {
    error <- expect_error(selected_retry(), "rubricllm_backend_command_error")
    stopifnot(identical(error$category, "retry_account_unverified"),
              grepl("Configure the original OpenAI key", conditionMessage(error), fixed = TRUE))
  },
  oversize = {
    error <- expect_error(retry_scoring_batch(store), "rubricllm_scoring_batch_unsupported")
    stopifnot(grepl("Select fewer essays", conditionMessage(error), fixed = TRUE))
  },
  interrupted = {
    expect_error(selected_retry(), "rubricllm_backend_protocol_error")
  },
  collect_unaccepted = {
    cut <- collect()
    stopifnot(cut$status == "partial", is.null(attr(cut, "result_reference")),
              identical(cut$data$original_jobs, readRDS("original-jobs.rds")))
    audit <- scoring_batch_provenance(store, attr(cut, "bundle_id"), include_retries = TRUE)
    stopifnot(identical(coverage(audit), c(attempts = 5L, observed = 4L, scored = 2L)))
  },
  queue_blocked = {
    before <- scoring_status(store)$data$batch
    error <- expect_error(retry_scoring_batch(store), "rubricllm_backend_command_error")
    stopifnot(identical(error$category, "validation"),
              grepl("Reconcile and collect the existing OpenAI Batch retry",
                    conditionMessage(error), fixed = TRUE),
              identical(scoring_status(store)$data$batch, before))
  },
  lost = ,
  uncertain = {
    reply <- selected_retry()
    stopifnot(reply$status == "partial", reply$data$selected_requests == 1L,
              reply$data$retried_requests == 0L, is.null(reply$data$create_receipt))
    if (phase == "lost") writeLines(reply$data$retry_id, "retry-id.txt")
    stopifnot(identical(reply$data$retry_id, readLines("retry-id.txt")))
  },
  recover = {
    progress <- character()
    reply <- withCallingHandlers(selected_retry(progress = TRUE), message = function(event) {
      progress <<- c(progress, trimws(conditionMessage(event)))
      invokeRestart("muffleMessage")
    })
    stopifnot(reply$status == "ok", identical(reply$data$retry_id, readLines("retry-id.txt")),
              reply$data$retried_requests == 1L, reply$data$eligible_requests == 3L,
              identical(progress, c("Batch: Checking the saved retry.", "Batch: Retry accepted.")))
    saveRDS(reply$data$create_receipt, "selected-receipt.rds")
  },
  collect_selected = {
    cut <- settle()
    stopifnot(cut$status == "ok", cut$data$batch$jobs == 3L,
              !is.null(attr(cut, "result_reference")))
    reply <- selected_retry()
    stopifnot(reply$data$successful_requests == 1L,
              identical(reply$data$create_receipt, readRDS("selected-receipt.rds")))
    writeLines(attr(cut, "bundle_id"), "selected-cut.txt")
  },
  retry_other = {
    reply <- other_retry()
    stopifnot(reply$status == "ok", reply$data$eligible_requests == 2L,
              reply$data$selected_requests == 1L, reply$data$retried_requests == 1L,
              !identical(reply$data$retry_id, readLines("retry-id.txt")))
    saveRDS(reply$data[c("retry_id", "create_receipt")], "other-receipt.rds")
  },
  collect_other = {
    cut <- settle()
    reply <- other_retry()
    stopifnot(cut$data$batch$jobs == 4L, reply$data$successful_requests == 1L,
              identical(reply$data[c("retry_id", "create_receipt")], readRDS("other-receipt.rds")))
  },
  inspect_remaining = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(identical(report$item_id[report$eligible], readLines("remaining.txt")),
              identical(report$dispatch_ready, report$eligible))
  },
  retry_remaining = {
    n <- if (queue_refusal) 1L else 2L
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(sum(report$eligible) == n, report$reason[report$item_id == readLines("selected.txt")] ==
                "superseded")
    reply <- retry_scoring_batch(store)
    stopifnot(reply$status == "ok", reply$data$eligible_requests == n,
              reply$data$selected_requests == n, reply$data$retried_requests == n)
    if (queue_refusal) {
      earlier <- c(readLines("blocked-id.txt"), readLines("retry-id.txt"), readRDS("other-receipt.rds")$retry_id)
      stopifnot(!reply$data$retry_id %in% earlier)
      saveRDS(reply$data[c("retry_id", "create_receipt")], "remaining-receipt.rds")
    }
  },
  collect_final = {
    cut <- settle()
    stopifnot(cut$status == "ok", cut$data$batch$jobs == (if (queue_refusal) 5L else 4L),
              !is.null(attr(cut, "result_reference")),
              identical(cut$data$original_jobs, readRDS("original-jobs.rds")))
    again <- collect()
    stopifnot(identical(attr(cut, "result_reference"), attr(again, "result_reference")))
    if (queue_refusal) {
      reply <- retry_scoring_batch(store)
      stopifnot(reply$data$successful_requests == 1L,
                identical(reply$data[c("retry_id", "create_receipt")], readRDS("remaining-receipt.rds")))
    }
  },
  reopen = {
    stopifnot(Sys.getenv("OPENAI_API_KEY") == "")
    final <- scoring_batch_provenance(store, include_retries = TRUE)
    usage <- scoring_batch_usage(store, include_retries = TRUE)
    original <- scoring_batch_provenance(store)
    selected <- scoring_batch_provenance(store, readLines("selected-cut.txt"), include_retries = TRUE)
    partial <- scoring_batch_provenance(store, readLines("partial-id.txt"))
    stopifnot(identical(original$results, readRDS("original-results.rds")),
              identical(partial$results, readRDS("partial-results.rds")),
              identical(coverage(selected), c(attempts = 5L, observed = 5L, scored = 4L)),
              identical(coverage(final), c(attempts = 7L, observed = 7L, scored = 8L)),
              identical(final$manifest$run_id, readLines("run-id.txt")))
    score <- as_score_table(final, layout = "wide", value = "primary_score")
    expected <- ifelse(score$item_id %in% complete(original)$item_id, 0, 5)
    stopifnot(setequal(score$item_id, essay_ids), nrow(score) == 4L,
              identical(score$trait_01, expected), identical(score$trait_02, expected),
              sum(attr(score, "attempt_counts")$n_failed) == 6L)
    retries <- !is.na(usage$parent_receipt_sha256)
    expired <- usage$member_state == "provider_error"
    tokens <- summary(final)$tokens
    stopifnot(!anyDuplicated(usage$observation_id), !anyDuplicated(usage$attempt_id),
              length(unique(usage$request_uid)) == 4L, sum(retries) == 3L, sum(expired) == 3L,
              all(usage$n_results == 2L), all(is.na(usage$input_tokens[expired])),
              all(is.na(usage$cache_read_tokens[expired])),
              sum(usage$cache_read_tokens == 0, na.rm = TRUE) == 1L,
              all(is.na(usage$reported_cost_amount)),
              is.na(tokens$total[tokens$counter == "input_tokens"]),
              tokens$known_total[tokens$counter == "input_tokens"] == 80,
              tokens$known_total[tokens$counter == "output_tokens"] == 40)
  },
  partition_original_advance = {
    reply <- resume_scoring_batch(store)
    stopifnot(identical(states(reply), rep("accepted", 3L)))
  },
  partition_inspect = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    stopifnot(setequal(report$item_id, essay_ids), sum(report$dispatch_ready) == 5L,
              sum(report$reason == "successful") == 1L)
    writeLines(report$item_id[report$dispatch_ready], "selected.txt")
    original <- scoring_batch_provenance(store)
    usage <- scoring_batch_usage(store)
    stopifnot(!anyDuplicated(report$request_uid), setequal(report$request_uid, usage$request_uid))
    saveRDS(original$results, "original-results.rds")
    saveRDS(usage, "original-usage.rds")
  },
  partition_wrong_key = {
    error <- expect_error(selected_retry(), "rubricllm_backend_command_error")
    stopifnot(identical(error$category, "retry_account_unverified"))
  },
  partition_first = ,
  partition_pending = ,
  partition_lost = ,
  partition_recover = ,
  partition_recover_final = {
    progress <- character()
    reply <- withCallingHandlers(selected_retry(progress = TRUE), message = function(event) {
      progress <<- c(progress, trimws(conditionMessage(event)))
      invokeRestart("muffleMessage")
    })
    all_accepted <- phase == "partition_recover_final"
    expected <- switch(phase, partition_recover = 4L, partition_recover_final = 5L, 2L)
    successful <- if (phase %in% c("partition_lost", "partition_recover")) 1L else NULL
    stopifnot(reply$status == (if (all_accepted) "ok" else "partial"),
              identical(reply$run_id, readLines("run-id.txt")),
              identical(reply$data$original_jobs, readRDS("original-jobs.rds")),
              reply$data$eligible_requests == 5L, reply$data$selected_requests == 5L,
              reply$data$retried_requests == expected,
              is.null(successful) || reply$data$successful_requests == successful,
              phase != "partition_lost" || reply$data$batch$unresolved_operations == 1L,
              length(reply$data$retry_shard_ids) == 3L,
              identical(reply$data$retry_shard_id, reply$data$retry_shard_ids[[1L]]),
              identical(reply$data$create_receipt$remote_id, switch(as.character(expected),
                        `2` = "batch_4", `4` = "batch_5", `5` = "batch_6")),
              grepl("collect_scoring_batch", reply$next_action, fixed = TRUE),
              identical(progress, c("Batch: Checking the saved retry.",
                                    "Batch: Saved retry has an accepted receipt.")))
    selection <- reply$data[c("retry_id", "bundle_id", "retry_shard_ids")]
    if (phase == "partition_first") saveRDS(selection, "partition-selection.rds")
    stopifnot(identical(selection, readRDS("partition-selection.rds")))
  },
  partition_settle_accepted = ,
  partition_collect = {
    # Verify both collection and resume leave retry dispatch to the caller.
    cut <- collect()
    stopifnot(cut$status == "partial", is.null(attr(cut, "result_reference")))
    if (file.exists("partition-selection.rds")) {
      stopifnot(grepl("same retry_scoring_batch", cut$next_action, fixed = TRUE))
      audit <- scoring_batch_provenance(store, attr(cut, "bundle_id"), include_retries = TRUE)
      stopifnot(length(audit$jobs) == 6L, length(audit$members) == 11L)
    }
    reply <- resume_scoring_batch(store)
    stopifnot(reply$status == "partial")
    if (phase == "partition_settle_accepted") {
      # A completed job may have separate output and error Files; finish
      # the second bounded pass before authorizing the next job.
      reply <- resume_scoring_batch(store)
      stopifnot(reply$status == "partial")
    }
  },
  partition_interrupt = {
    expect_error(selected_retry(), "rubricllm_backend_protocol_error")
  },
  wait_unsaved = ,
  wait_mismatch = {
    items <- readLines("selected.txt")
    if (phase == "wait_mismatch") items <- items[-1L]
    expect_error(retry_scoring_batch(store, item_ids = items, wait_seconds = 1),
                 "rubricllm_batch_retry_selection_error")
  },
  wait_wrong_key = {
    error <- expect_error(selected_retry(wait_seconds = 1), "rubricllm_backend_command_error")
    stopifnot(identical(error$category, "retry_account_unverified"))
  },
  wait_interrupt = {
    expect_error(selected_retry(wait_seconds = 20), "rubricllm_backend_protocol_error")
  },
  wait_first = ,
  wait_lost = ,
  wait_all_accepted = ,
  wait_settled = {
    settled <- phase == "wait_settled"
    accepted <- switch(phase, wait_first = 2L, wait_lost = 2L, 5L)
    successful <- switch(phase, wait_first = 0L, wait_lost = 1L, wait_all_accepted = 3L, 4L)
    progress <- character()
    reply <- withCallingHandlers(
      selected_retry(wait_seconds = if (phase %in% c("wait_first", "wait_all_accepted")) 1 else 20,
                     progress = TRUE),
      message = function(event) {
        progress <<- c(progress, trimws(conditionMessage(event)))
        invokeRestart("muffleMessage")
      })
    stopifnot(reply$status == if (settled) "ok" else "partial",
              identical(reply$data$original_jobs, readRDS("original-jobs.rds")),
              reply$data$eligible_requests == 5L, reply$data$selected_requests == 5L,
              reply$data$retried_requests == accepted, reply$data$successful_requests == successful,
              reply$data$remaining_failed_requests == 5L - successful,
              length(reply$data$retry_shard_ids) == 3L,
              identical(reply$data$create_receipt$remote_id, if (accepted == 2L) "batch_4" else "batch_6"),
              identical(progress, c("Batch: Checking the saved retry.",
                                    "Batch: Saved retry has an accepted receipt.")))
    selection <- reply$data[c("retry_id", "bundle_id", "retry_shard_ids")]
    if (phase == "wait_first") saveRDS(selection, "partition-selection.rds")
    stopifnot(identical(selection, readRDS("partition-selection.rds")))
    if (phase == "wait_lost") stopifnot(reply$data$batch$unresolved_operations == 1L)
    if (phase == "wait_all_accepted") {
      stopifnot(grepl("wait_seconds", reply$next_action, fixed = TRUE))
      cut <- collect()
      stopifnot(cut$status == "partial", is.null(attr(cut, "result_reference")))
      writeLines(attr(cut, "bundle_id"), "wait-partial-id.txt")
    }
  },
  partition_final = {
    resume_scoring_batch(store)
    resume_scoring_batch(store)
    cut <- collect()
    stopifnot(cut$status == "ok", !is.null(attr(cut, "result_reference")),
              grepl("include_retries = TRUE", cut$next_action, fixed = TRUE))
    reply <- selected_retry()
    stopifnot(reply$data$successful_requests == 4L, reply$data$remaining_failed_requests == 1L,
              identical(reply$data[c("retry_id", "bundle_id", "retry_shard_ids")],
                        readRDS("partition-selection.rds")))
  },
  partition_reopen = {
    stopifnot(Sys.getenv("OPENAI_API_KEY") == "")
    original <- scoring_batch_provenance(store)
    original_usage <- scoring_batch_usage(store)
    final <- scoring_batch_provenance(store, include_retries = TRUE)
    usage <- scoring_batch_usage(store, include_retries = TRUE)
    stopifnot(identical(original$results, readRDS("original-results.rds")),
              identical(original_usage, readRDS("original-usage.rds")),
              identical(final$manifest$run_id, readLines("run-id.txt")),
              identical(coverage(final), c(attempts = 11L, observed = 11L, scored = 10L)),
              nrow(usage) == 11L, !anyDuplicated(usage$attempt_id),
              !anyDuplicated(usage$observation_id), length(unique(usage$request_uid)) == 6L,
              sum(!is.na(usage$parent_receipt_sha256)) == 5L,
              all(is.na(usage$input_tokens[usage$member_state == "provider_error"])),
              summary(final)$tokens$known_total[summary(final)$tokens$counter == "input_tokens"] == 100)
    score <- as_score_table(final, layout = "wide", value = "primary_score")
    stopifnot(setequal(score$item_id, essay_ids),
              identical(score$trait_01, score$trait_02),
              sum(score$trait_01 == 0, na.rm = TRUE) == 1L,
              sum(score$trait_01 == 5, na.rm = TRUE) == 4L,
              sum(is.na(score$trait_01)) == 1L)
  },
  wait_reopen = {
    stopifnot(Sys.getenv("OPENAI_API_KEY") == "")
    original <- scoring_batch_coverage(store)
    combined <- scoring_batch_coverage(store, include_retries = TRUE)
    named <- scoring_batch_coverage(store, combined$cut$bundle_id, include_retries = TRUE)
    partial <- scoring_batch_coverage(store, readLines("wait-partial-id.txt"), include_retries = TRUE)
    stopifnot(original$cut$cut_kind == "original", combined$cut$cut_kind == "combined",
              partial$cut$disposition == "partial",
              identical(original$cut$schedule_sha256, combined$cut$schedule_sha256),
              identical(original$cut$schedule_sha256, partial$cut$schedule_sha256),
              identical(original$results, readRDS("original-results.rds")),
              identical(combined$assessments, named$assessments),
              identical(combined$usage, named$usage),
              nrow(original$assessments) == 12L, nrow(combined$assessments) == 12L,
              sum(!is.na(original$assessments$primary_score)) == 2L,
              sum(!is.na(partial$assessments$primary_score)) == 8L,
              sum(!is.na(combined$assessments$primary_score)) == 10L,
              combined$usage_summary$n_observed_attempts == 11L,
              !anyDuplicated(combined$usage$observation_id),
              identical(combined$usage, scoring_batch_usage(store, include_retries = TRUE)))
    cat("Original, partial and final admitted scores 2/12, 8/12 and 10/12.",
        "Final physical observations 11.\n")
  },
  stop("Unknown synthetic wave retry phase.", call. = FALSE)
)
cat("PASS", phase, "\n")
