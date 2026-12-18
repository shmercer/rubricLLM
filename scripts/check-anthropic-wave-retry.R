# Each phase runs the installed public API in a fresh R session.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
phase <- args[[1L]]
case <- args[[2L]]
store <- "store"
single <- case == "single"
timed <- startsWith(case, "timed-")
large <- startsWith(case, "large-")
large_wait <- startsWith(case, "large-wait-")
partitioned <- timed || startsWith(case, "partitioned-")
uncertain <- case %in% c("uncertain", "partitioned-uncertain", "timed-uncertain", "large-uncertain", "large-wait-uncertain")
original_jobs <- if (partitioned) 3L else if (single) 1L else 2L
n_retry_jobs <- if (partitioned) 3L else 1L
essay_ids <- c("007", "7", "021", "010", "003", "3")[seq_len(2L * original_jobs)]
selected <- if (partitioned) rev(head(essay_ids, 5L)) else if (large) "007" else
  if (case == "retained") c("021", "007")
n_retry <- if (partitioned) 5L else if (large || single) 1L else 2L
retry <- function(...) retry_scoring_batch(store, item_ids = selected, ...)
wait_retry <- function(...) retry(wait_seconds = 5, ...)
collect <- function(...) collect_scoring_batch(
  store, save_reference = TRUE, wait_seconds = 8, poll_interval_seconds = 1,
  deadline_seconds = 4, ...
)
failure <- function(expr, class, message = NULL) {
  err <- tryCatch(force(expr), error = identity)
  if (inherits(err, "error") && !inherits(err, class)) stop(err)
  stopifnot(inherits(err, class))
  if (!is.null(message)) stopifnot(grepl(message, conditionMessage(err), fixed = TRUE))
  invisible(err)
}
check_partition <- function(reply, accepted, successful, complete = FALSE) {
  ids <- reply$data$retry_shard_ids
  stopifnot(reply$status == (if (complete) "ok" else "partial"),
            reply$data$selected_requests == 5L, reply$data$retried_requests == accepted,
            reply$data$successful_requests == successful,
            reply$data$remaining_failed_requests == 5L - successful,
            length(ids) == 3L, !anyDuplicated(ids),
            identical(reply$data$retry_shard_id, ids[[1L]]))
  if (file.exists("retry-plan.rds")) {
    stopifnot(identical(list(reply$data$retry_id, ids), readRDS("retry-plan.rds")))
  } else saveRDS(list(reply$data$retry_id, ids), "retry-plan.rds")
}
check_partial <- function(id, accepted, observed, unresolved = FALSE) {
  audit <- scoring_batch_provenance(store, id, include_retries = TRUE)
  usage <- scoring_batch_usage(store, id, include_retries = TRUE)
  report <- summary(audit)
  child <- !is.na(usage$parent_receipt_sha256)
  pending_creates <- Filter(function(op) is.null(op$receipt), audit$operations)
  stopifnot(length(audit$jobs) == 6L, nrow(usage) == 11L,
            sum(child) == 5L, sum(!is.na(usage$submission_id[child])) == accepted,
            sum(!is.na(usage$observation_id[child])) == observed,
            all(usage$n_results[child & is.na(usage$observation_id)] == 0L),
            nrow(audit$results) == 12L + 2L * observed,
            report$n_observed_attempts == 6L + observed,
            sum(report$members[names(report$members) == "no_accepted_job"]) == 5L - accepted,
            all(report$scores$n_scores == 1L + observed),
            length(pending_creates) == as.integer(unresolved))
  if (unresolved) {
    shard <- pending_creates[[1L]]$intent$shard_id
    stopifnot(identical(shard, readRDS("retry-plan.rds")[[2L]][[2L]]),
              sum(usage$shard_id == shard) == 2L,
              all(is.na(usage$submission_id[usage$shard_id == shard])))
  }
}

check_coverage <- function(admitted, observed, bundle_id = NULL) {
  report <- if (is.null(bundle_id)) scoring_batch_coverage(store) else
    scoring_batch_coverage(store, bundle_id, include_retries = TRUE)
  stopifnot(report$overall$planned_scores == 12L,
            report$overall$admitted_scores == admitted,
            report$overall$missing_scores == 12L - admitted,
            all(report$by_trait$admitted_scores == admitted / 2L),
            report$planned_requests == 6L,
            report$usage_summary$n_observed_attempts == observed,
            !anyDuplicated(stats::na.omit(report$usage$observation_id)))
  report
}

switch(phase,
  prepare = {
    levels <- c(low = 0, middle = 2, high = 5)
    rubric <- rubric_spec("001", "Synthetic", list(
      rubric_trait("01", "Quality", "Assess clarity", levels),
      rubric_trait("02", "Reasoning", "Assess reasoning", levels)
    ))
    text <- paste("Synthetic essay", essay_ids)
    if (large) {
      passage <- 'The writer claims "clarity" and cites an example from Montréal. '
      long <- if (large_wait) seq_along(text) else c(2L, 4L)
      text[long] <- paste(text[long], strrep(passage, 72000L))
    }
    input <- rubric_responses(data.frame(ID = essay_ids, text = text))
    spec <- scoring_spec("anthropic", "messages",
      if (uncertain) "claude-sonnet-5-5" else "claude-haiku-5-5",
      input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 4096L),
      execution = execution_spec("batch_native", grouping = "grouped", cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "anthropic.messages.output_config.format"))
    run <- prepare_scoring_batch(spec, store)
    stopifnot(run$outcome == "prepared", run$batch$summary$jobs == original_jobs)
    if (large) stopifnot(jsonlite::read_json(run$batch$manifest)$ordinary_partition$max_input_bytes == 33554432L)
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(length(run$batch$accepted_jobs) == 1L)
  },
  pending_original = {
    result <- collect()
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")),
              result$data$batch$accepted_jobs == 1L)
    writeLines(attr(result, "bundle_id"), "partial.txt")
    failure(retry_scoring_batch(store, inspect = TRUE), "rubricllm_result_reference_error")
    failure(retry(), "rubricllm_result_reference_error")
  },
  original = {
    result <- collect(advance_waves = !single)
    stopifnot(result$status == "ok", result$data$batch$accepted_jobs == original_jobs)
    audit <- scoring_batch_provenance(store)
    stopifnot(nrow(audit$results) == 2L * length(essay_ids))
    saveRDS(audit, "original.rds")
    saveRDS(result$data$original_jobs, "original-jobs.rds")
  },
  inspect = {
    report <- retry_scoring_batch(store, inspect = TRUE)
    expected <- if (partitioned) selected else if (single) "007" else if (case == "retained") {
      c("007", "7", "021")
    } else c("007", "021")
    stopifnot(nrow(report) == length(essay_ids), setequal(report$item_id[report$eligible], expected),
              identical(report$eligible, report$dispatch_ready), all(lengths(report$task_ids) == 2L),
              all(lengths(report$trait_ids) == 2L),
              setequal(report$item_id[report$reason == "successful"], setdiff(essay_ids, expected)))
    if (partitioned) {
      original <- readRDS("original.rds")
      stopifnot(!anyDuplicated(report$request_uid),
                setequal(report$request_uid, original$results$request_uid))
    }
    failure(retry_scoring_batch(store, item_ids = c("007", tail(essay_ids, 1L))),
            "rubricllm_batch_retry_selection_error", "verified eligible request")
  },
  too_large = {
    for (i in 1:2) {
      failure(retry_scoring_batch(store), "rubricllm_backend_command_error", "Select fewer essays")
    }
  },
  wrong_key = {
    failure(retry(), "rubricllm_backend_command_error", "original Anthropic key")
  },
  legacy_no_wait = {
    failure(wait_retry(), "rubricllm_scoring_batch_unsupported",
            if (large) "anthropic_large_input_retry_wait_backend" else "anthropic_retry_wait_backend")
  },
  large_wait_no_selection = {
    failure(retry_scoring_batch(store, wait_seconds = 1),
            "rubricllm_batch_retry_selection_error", "explicit essay IDs")
    failure(wait_retry(), "rubricllm_batch_retry_selection_error", "same selection")
  },
  large_wait_no_registered_job = {
    failure(wait_retry(), "rubricllm_scoring_batch_unsupported", "one registered Anthropic follow-up job")
  },
  large_wait_outside_scope = {
    failure(retry(), "rubricllm_scoring_batch_unsupported", "anthropic_large_input_retry_backend")
    failure(collect(advance_waves = TRUE), "rubricllm_scoring_batch_unsupported")
  },
  large_wait_wrong_selection = {
    failure(retry_scoring_batch(store, item_ids = "021", wait_seconds = 1),
            "rubricllm_batch_retry_selection_error", "same selection")
  },
  large_wait_collect_pending = {
    result <- collect()
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")),
              result$data$batch$accepted_jobs == original_jobs)
    id <- attr(result, "bundle_id")
    usage <- scoring_batch_usage(store, id, include_retries = TRUE)
    child <- !is.na(usage$parent_receipt_sha256)
    stopifnot(nrow(usage) == 5L, sum(child) == 1L, is.na(usage$submission_id[child]),
              is.na(usage$observation_id[child]), usage$n_results[child] == 0L,
              sum(!is.na(usage$observation_id)) == 4L)
  },
  large_wait_pending = {
    result <- wait_retry()
    stopifnot(result$status == "partial", attr(result, "exit_status") == 3L,
              result$data$selected_requests == 1L, result$data$retried_requests == 1L,
              result$data$successful_requests == 0L, result$data$remaining_failed_requests == 1L,
              result$data$create_receipt$remote_id == "msgbatch_3",
              identical(result$data$original_jobs, readRDS("original-jobs.rds")),
              grepl("wait_seconds", result$next_action, fixed = TRUE))
    saveRDS(result$data$create_receipt, "retry-receipt.rds")
  },
  large_wait_settled = {
    result <- wait_retry()
    stopifnot(result$status == "ok", attr(result, "exit_status") == 0L,
              result$data$selected_requests == 1L, result$data$retried_requests == 1L,
              result$data$successful_requests == 1L, result$data$remaining_failed_requests == 0L,
              identical(result$data$create_receipt, readRDS("retry-receipt.rds")),
              identical(result$data$original_jobs, readRDS("original-jobs.rds")))
  },
  large_wait_held = {
    result <- wait_retry()
    stopifnot(result$status == "partial", attr(result, "exit_status") == 3L,
              result$data$selected_requests == 1L, result$data$retried_requests == 0L,
              result$data$successful_requests == 0L, result$data$remaining_failed_requests == 1L,
              is.null(result$data$create_receipt), result$data$batch$unresolved_operations == 1L,
              grepl("acceptance is unresolved", result$next_action, fixed = TRUE))
  },
  timed_no_selection = {
    failure(retry_scoring_batch(store, wait_seconds = 1),
            "rubricllm_batch_retry_selection_error", "same selection")
    failure(retry_scoring_batch(store, item_ids = head(selected, 4L), wait_seconds = 1),
            "rubricllm_batch_retry_selection_error", "same selection")
  },
  timed_unregistered = {
    failure(wait_retry(), "rubricllm_backend_command_error", "requires a registered multi-job selection")
  },
  timed_wrong_key = {
    failure(wait_retry(), "rubricllm_backend_command_error", "original Anthropic key")
  },
  first_retry = {
    result <- retry()
    check_partition(result, 2L, 0L)
    stopifnot(result$data$create_receipt$remote_id == "msgbatch_4")
  },
  pending_first = {
    result <- retry_scoring_batch(store, item_ids = rev(selected))
    check_partition(result, 2L, 0L)
    stopifnot(result$data$create_receipt$remote_id == "msgbatch_4")
  },
  first_cut = {
    result <- collect(advance_waves = TRUE)
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")),
              grepl("same retry_scoring_batch", result$next_action, fixed = TRUE))
    id <- attr(result, "bundle_id")
    check_partial(id, 2L, 2L)
    writeLines(id, "first-cut.txt")
  },
  stale_selection = {
    failure(retry_scoring_batch(store, "007"), "rubricllm_batch_retry_selection_error", "slot is already used")
  },
  interrupt = {
    err <- failure(retry(progress = TRUE), "rubricllm_backend_protocol_error")
    stopifnot(err$exit_status == 77L)
  },
  timed_pending_first = {
    result <- retry_scoring_batch(store, item_ids = rev(selected), wait_seconds = 5)
    check_partition(result, 2L, 0L)
    stopifnot(attr(result, "exit_status") == 3L,
              result$data$create_receipt$remote_id == "msgbatch_4",
              grepl("wait_seconds", result$next_action, fixed = TRUE))
  },
  timed_interrupt = {
    err <- failure(wait_retry(progress = TRUE), "rubricllm_backend_protocol_error")
    stopifnot(err$exit_status == 77L)
  },
  timed_held = {
    result <- wait_retry()
    check_partition(result, 2L, 2L)
    stopifnot(result$data$batch$unresolved_operations == 1L,
              grepl("acceptance is unresolved", result$next_action, fixed = TRUE))
  },
  timed_pending_last = {
    result <- wait_retry()
    check_partition(result, 5L, 4L)
    stopifnot(attr(result, "exit_status") == 3L,
              result$data$create_receipt$remote_id == "msgbatch_6")
  },
  timed_pending_last_cut = {
    result <- collect()
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")))
    id <- attr(result, "bundle_id")
    check_partial(id, 5L, 4L)
    writeLines(id, "second-cut.txt")
  },
  timed_settled = {
    result <- wait_retry()
    check_partition(result, 5L, 4L, complete = TRUE)
    stopifnot(attr(result, "exit_status") == 0L,
              result$data$create_receipt$remote_id == "msgbatch_6",
              grepl("settled", result$next_action, fixed = TRUE))
  },
  second_cut = {
    result <- collect()
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")))
    id <- attr(result, "bundle_id")
    check_partial(id, if (uncertain) 2L else 4L, if (uncertain) 2L else 4L, unresolved = uncertain)
    writeLines(id, "second-cut.txt")
  },
  still_held = {
    result <- retry()
    check_partition(result, 2L, 2L)
    stopifnot(grepl("acceptance is unresolved", result$next_action, fixed = TRUE))
  },
  resume_held = {
    result <- resume_scoring_batch(store)
    stopifnot(result$status == "partial", result$data$batch$accepted_jobs == 4L)
  },
  last_retry = {
    result <- retry()
    check_partition(result, 5L, 4L, complete = TRUE)
    stopifnot(result$data$create_receipt$remote_id == "msgbatch_6")
  },
  unresolved = {
    result <- retry()
    stopifnot(result$status == "partial", result$data$retried_requests == 0L,
              result$data$selected_requests == n_retry, is.null(result$data$create_receipt),
              grepl("acceptance is unresolved", result$error$message, fixed = TRUE))
    failure(retry_scoring_batch(store, if (large) "021" else "007"),
            "rubricllm_batch_retry_selection_error", "slot is already used")
  },
  collect_pending_retry = {
    result <- collect()
    stopifnot(result$status == "partial", is.null(attr(result, "result_reference")),
              grepl("acceptance is unresolved", result$error$message, fixed = TRUE))
    failure(scoring_batch_provenance(store, include_retries = TRUE), "rubricllm_result_reference_error")
  },
  combined = {
    result <- collect()
    stopifnot(result$status == "ok", result$data$batch$accepted_jobs == original_jobs + n_retry_jobs,
              identical(result$data$original_jobs, readRDS("original-jobs.rds")),
              !is.null(attr(result, "result_reference")))
    writeLines(attr(result, "bundle_id"), "combined.txt")
  },
  replay = {
    result <- if (timed) wait_retry() else retry()
    successful <- n_retry - as.integer(timed)
    stopifnot(result$status == "ok", result$data$selected_requests == n_retry,
              result$data$successful_requests == successful, result$data$retried_requests == n_retry,
              result$data$create_receipt$remote_id == paste0("msgbatch_", original_jobs + n_retry_jobs))
    if (partitioned) check_partition(result, 5L, successful, complete = TRUE)
  },
  reopen = {
    run <- read_scoring_run(store)
    original <- scoring_batch_provenance(run)
    saved <- readRDS("original.rds")
    stopifnot(identical(original$manifest, saved$manifest), identical(original$operations, saved$operations),
              identical(original$members, saved$members), identical(original$results, saved$results))
    if (!single) {
      historical <- scoring_batch_usage(run, readLines("partial.txt"))
      stopifnot(sum(is.na(historical$observation_id)) == length(essay_ids) - 2L)
    }
    if (partitioned) {
      first_id <- readLines("first-cut.txt")
      second_id <- readLines("second-cut.txt")
      check_partial(first_id, 2L, 2L)
      check_partial(second_id, if (uncertain) 2L else if (timed) 5L else 4L,
                    if (uncertain) 2L else 4L, unresolved = uncertain)
      if (timed) {
        check_coverage(2L, 6L)
        check_coverage(6L, 8L, first_id)
        check_coverage(if (uncertain) 6L else 10L, if (uncertain) 8L else 10L, second_id)
      }
    }
    if (!file.exists("combined.txt")) quit(save = "no", status = 0L)
    combined <- scoring_batch_provenance(run, include_retries = TRUE)
    id <- readLines("combined.txt")
    stopifnot(identical(combined$manifest$bundle_id, id),
              identical(combined$results, scoring_batch_provenance(run, id, include_retries = TRUE)$results),
              nrow(combined$results) == nrow(original$results) + 2L * n_retry)
    retried <- if (single) "007" else selected
    recovered <- if (timed) setdiff(retried, "003") else retried
    scores <- as_score_table(combined, layout = "wide", value = "primary_score")
    original_successes <- original$results$item_id[original$results$status == "complete"]
    baseline <- ifelse(scores$item_id %in% original_successes, 2, NA_real_)
    stopifnot(setequal(scores$item_id, essay_ids), nrow(scores) == length(essay_ids),
              identical(scores$trait_01, ifelse(scores$item_id %in% recovered, 5, baseline)),
              identical(scores$trait_02, ifelse(scores$item_id %in% recovered, 0, baseline)))
    attempts <- as_score_table(combined)
    chosen <- attempts[attempts$selected_attempt, ]
    stopifnot(!anyDuplicated(chosen$task_id),
              sum(!attempts$selected_attempt) == sum(original$results$status != "complete") +
                2L * length(setdiff(retried, recovered)))
    if (partitioned) {
      tasks <- original$results$task_id[original$results$item_id %in% selected]
      repeated <- attempts[attempts$task_id %in% tasks, ]
      expected <- original$results$task_id[original$results$item_id %in% c(original_successes, recovered)]
      stopifnot(setequal(chosen$task_id, expected),
                all(table(repeated$task_id) == 2L),
                all(is.na(as_probability_table(combined)$probability)))
    }
    usage <- scoring_batch_usage(run, include_retries = TRUE)
    base <- scoring_batch_usage(run)
    is_retry <- !is.na(usage$parent_receipt_sha256)
    retry_success <- is_retry & usage$request_uid %in%
      original$results$request_uid[original$results$item_id %in% recovered]
    report <- summary(combined)
    input <- report$tokens[report$tokens$counter == "input_tokens", ]
    stopifnot(sum(is_retry) == n_retry, nrow(usage) == nrow(base) + n_retry,
              !anyNA(usage$observation_id), !anyDuplicated(usage$observation_id),
              identical(usage$observation_id[!is_retry], base$observation_id),
              setequal(usage$request_uid[is_retry], original$results$request_uid[original$results$item_id %in% retried]),
              all(usage$n_results == 2L), all(usage$input_tokens[retry_success] == 0L),
              all(usage$output_tokens[retry_success] == 3L),
              all(is.na(usage$input_tokens[is_retry & !retry_success])),
              all(is.na(usage$reported_cost_amount)),
              input$known_total == sum(usage$input_tokens, na.rm = TRUE), is.na(input$total),
              report$n_observed_attempts == nrow(usage))
    if (timed) {
      final <- check_coverage(10L, 11L, id)
      stopifnot(final$cut$disposition == "settled", identical(final$usage, usage),
                all(is.na(final$assessments$primary_score[final$assessments$item_id == "003"])))
    }
    if (large) {
      prior <- scoring_batch_coverage(run)
      final <- scoring_batch_coverage(run, id, include_retries = TRUE)
      stopifnot(prior$cut$disposition == "settled", final$cut$disposition == "settled",
                prior$overall$planned_scores == 8L, final$overall$planned_scores == 8L,
                prior$overall$admitted_scores == 4L, final$overall$admitted_scores == 6L,
                all(final$by_trait$admitted_scores == 3L),
                final$usage_summary$n_observed_attempts == 5L,
                identical(final$usage, usage), identical(final$results, combined$results))
      original_id <- original$manifest$bundle_id
      failure(scoring_batch_coverage(run, original_id, include_retries = TRUE),
              "rubricllm_backend_command_error")
      failure(scoring_batch_coverage(run, id), "rubricllm_backend_command_error")
    }
    stopifnot(!any(retry_scoring_batch(run, inspect = TRUE)$eligible))
  },
  stop("Unknown smoke phase.")
)
cat("PASS", case, phase, "\n")
