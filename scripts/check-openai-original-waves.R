# Public installed-R assertions, invoked in a fresh session for each phase.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
library(rubricLLM)
source(args[[2L]])

store <- "store"
states <- function(reply) vapply(reply$data$original_jobs, `[[`, "", "state")
read_status <- function() scoring_status(read_scoring_run(store))
expect_error <- function(expr, class) {
  error <- tryCatch(force(expr), error = identity)
  if (!inherits(error, class)) {
    if (inherits(error, "error")) stop(error)
    stop("Expected ", class, ".", call. = FALSE)
  }
  invisible(error)
}

check_cut <- function(audit, usage, responses, usage_total) {
  results <- audit$results
  report <- summary(audit)
  observed <- !is.na(usage$observation_id)
  expected_keys <- expand.grid(item_id = responses, trait_id = c("01", "02"))
  key <- function(rows) paste(rows$item_id, rows$trait_id)
  tokens <- report$tokens$known_total[match(c("input_tokens", "output_tokens"), report$tokens$counter)]
  result_members <- match(results$attempt_id, usage$attempt_id)
  stopifnot(
    identical(audit$verification, "verified"), !anyNA(result_members),
    identical(sort(key(results)), sort(key(expected_keys))),
    all(results$category_label == "low"), all(results$primary_score == 0),
    all(results$status == "complete"), all(is.na(results$explanation)),
    !anyDuplicated(usage$attempt_id), !anyDuplicated(usage$observation_id[observed]),
    nrow(usage) == 3L, report$n_observed_attempts == length(responses),
    identical(usage$n_results, tabulate(result_members, nbins = 3L)),
    all(usage$n_results[observed] == 2L), all(usage$n_results[!observed] == 0L),
    all(usage$input_tokens[observed] == 20), all(usage$output_tokens[observed] == 10),
    all(is.na(usage$input_tokens[!observed])), all(is.na(usage$reported_cost_amount)),
    identical(tokens, usage_total),
    report$n_observed_attempts_without_reported_charge == length(responses)
  )
  if (length(responses) < 3L) {
    stopifnot(all(is.na(report$tokens$total)), all(usage$member_state[!observed] == "no_accepted_job"))
  }
  stopifnot(identical(report$tokens$total[match(c("input_tokens", "output_tokens"),
                                                report$tokens$counter)],
                      if (length(responses) == 3L) usage_total else c(NA_real_, NA_real_)))
}

switch(args[[1L]],
  prepare = {
    run <- prepare_scoring_batch(direct_batch_case()$spec, store)
    status <- read_status()
    stopifnot(identical(run$outcome, "prepared"), status$data$batch$jobs == 2L,
              status$data$batch$missing_members == 3L,
              identical(states(status), c("ready", "capacity_waiting")))
    expect_error(resume_scoring_batch(store), "rubricllm_batch_submission_state_error")
    expect_error(submit_scoring_batch(store), "rubricllm_backend_command_error")
  },
  advance_before_submit = {
    expect_error(collect_scoring_batch(store, advance_waves = TRUE),
                 "rubricllm_batch_submission_state_error")
    stopifnot(identical(states(read_status()), c("ready", "capacity_waiting")))
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(identical(run$outcome, "partial"), length(run$batch$accepted_jobs) == 1L)
    status <- read_status()
    stopifnot(identical(states(status), c("accepted", "capacity_waiting")),
              status$data$batch$missing_members == 3L)
    expect_error(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
  },
  partial = {
    messages <- character()
    cut <- withCallingHandlers(collect_scoring_batch(store, wait_seconds = 2,
                                                     save_reference = TRUE, progress = TRUE),
      message = function(message) {
        messages <<- c(messages, conditionMessage(message))
        invokeRestart("muffleMessage")
      }
    )
    stopifnot(identical(cut$status, "partial"), cut$data$batch$missing_members == 1L,
              identical(states(cut), c("accepted", "capacity_waiting")), length(messages) > 0L,
              all(startsWith(messages, "Batch:")), !any(grepl("synthetic-batch-key", messages, fixed = TRUE)))
    id <- attr(cut, "bundle_id")
    check_cut(scoring_batch_provenance(store, id), scoring_batch_usage(store, id),
              c("007", "7"), c(40, 20))
    expect_error(retry_scoring_batch(store, inspect = TRUE), "rubricllm_scoring_batch_unsupported")
    expect_error(retry_scoring_batch(store, item_ids = "021"), "rubricllm_scoring_batch_unsupported")
    stopifnot(!dir.exists(file.path(store, ".rubricllm-openai-retry")))
    expect_error(scoring_batch_provenance(store), "rubricllm_result_reference_error")
    writeLines(id, "partial-id.txt")
    saveRDS(cut$data$original_jobs[[1L]]$acceptance, "first-receipt.rds")
  },
  wrong_resume = {
    answer <- expect_error(resume_scoring_batch(store), "rubricllm_backend_command_error")
    stopifnot(identical(answer$category, "validation"))
  },
  interrupted = {
    expect_error(resume_scoring_batch(store), "rubricllm_backend_protocol_error")
  },
  retained = {
    status <- read_status()
    receipt <- status$data$original_jobs[[2L]]$acceptance
    stopifnot(status$data$batch$accepted_jobs == 1L,
              identical(receipt$create_receipt$remote_id, "batch_2"))
    saveRDS(receipt, "retained-receipt.rds")
  },
  wrong_collect = {
    answer <- expect_error(collect_scoring_batch(store, progress = FALSE), "rubricllm_backend_command_error")
    stopifnot(identical(answer$category, "validation"))
  },
  wrong_advance = {
    answer <- expect_error(collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 2),
                           "rubricllm_backend_command_error")
    stopifnot(identical(answer$category, "validation"))
  },
  advance_interrupted = {
    expect_error(collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 15),
                 "rubricllm_backend_protocol_error")
  },
  advance_finish = {
    original <- readRDS("first-receipt.rds")
    second_path <- "retained-receipt.rds"
    messages <- character()
    final <- withCallingHandlers(
      collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 15,
                            max_result_rows = 1, progress = TRUE, save_reference = TRUE),
      message = function(message) {
        messages <<- c(messages, conditionMessage(message))
        invokeRestart("muffleMessage")
      }
    )
    stopifnot(identical(final$status, "ok"), final$data$batch$missing_members == 0L,
              identical(states(final), c("accepted", "accepted")),
              identical(final$data$original_jobs[[1L]]$acceptance, original),
              !is.null(attr(final, "result_reference")), length(messages) > 0L,
              all(startsWith(messages, "Batch:")),
              !any(grepl("synthetic-batch-key", messages, fixed = TRUE)))
    if (file.exists(second_path)) {
      stopifnot(identical(final$data$original_jobs[[2L]]$acceptance, readRDS(second_path)))
    }
    again <- collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 2,
                                   save_reference = TRUE)
    stopifnot(identical(attr(again, "result_reference"), attr(final, "result_reference")))
  },
  advance_holds = {
    pending <- collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 2,
                                     save_reference = TRUE)
    stopifnot(identical(pending$status, "partial"), attr(pending, "exit_status") == 3L,
              identical(states(pending), c("accepted", "capacity_waiting")),
              pending$data$batch$missing_members == 2L,
              is.null(attr(pending, "result_reference")))
    id <- attr(pending, "bundle_id")
    audit <- scoring_batch_provenance(store, id)
    usage <- scoring_batch_usage(store, id)
    stopifnot(nrow(audit$results) == 2L, sum(!is.na(usage$observation_id)) == 1L)
  },
  recover = {
    receipt <- readRDS("retained-receipt.rds")
    first <- collect_scoring_batch(store, progress = FALSE)
    stopifnot(identical(first$data$original_jobs[[2L]]$acceptance, receipt),
              first$data$batch$accepted_jobs == 2L)
    final <- collect_scoring_batch(store, progress = FALSE, save_reference = TRUE)
    stopifnot(identical(final$status, "ok"), final$data$batch$missing_members == 0L,
              !is.null(attr(final, "result_reference")),
              identical(final$data$original_jobs[[2L]]$acceptance, receipt))
    again <- collect_scoring_batch(store, progress = FALSE, save_reference = TRUE)
    stopifnot(identical(attr(again, "result_reference"), attr(final, "result_reference")))
  },
  reopen = {
    stopifnot(Sys.getenv("OPENAI_API_KEY") == "")
    final <- scoring_batch_provenance(store)
    check_cut(final, scoring_batch_usage(store), c("007", "7", "021"), c(60, 30))
    writeLines(vapply(final$jobs, function(job) job$preparation$input$sha256, ""),
               "original-input-digests.txt")
    id <- readLines("partial-id.txt")
    check_cut(scoring_batch_provenance(store, id), scoring_batch_usage(store, id),
              c("007", "7"), c(40, 20))
    path <- file.path(store, "rubricllm-batch-result-reference.json")
    reference <- jsonlite::read_json(path)
    reference$bundle_id <- id
    jsonlite::write_json(reference, path, auto_unbox = TRUE)
    expect_error(scoring_batch_provenance(store), "rubricllm_result_reference_error")
  },
  uncertain = {
    pending <- resume_scoring_batch(store)
    stopifnot(identical(pending$status, "partial"),
              identical(states(pending), c("accepted", "acceptance_uncertain")),
              pending$data$batch$unresolved_operations == 1L)
  },
  uncertain_again = {
    status <- read_status()
    again <- resume_scoring_batch(store)
    stopifnot(identical(again$data$original_jobs, status$data$original_jobs),
              again$data$batch$unresolved_operations == 1L)
    expect_error(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
  },
  advance_uncertain = {
    pending <- collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 2)
    stopifnot(identical(pending$status, "partial"),
              identical(states(pending), c("accepted", "acceptance_uncertain")),
              pending$data$batch$unresolved_operations == 1L)
  },
  upload_interrupted = {
    expect_error(submit_scoring_batch(store), "rubricllm_backend_protocol_error")
  },
  upload_retained = {
    status <- read_status()
    stopifnot(status$data$batch$accepted_jobs == 0L,
              identical(states(status), c("upload_accepted", "capacity_waiting")))
  },
  upload_resume = {
    status <- resume_scoring_batch(store)
    stopifnot(identical(states(status), c("accepted", "capacity_waiting")),
              status$data$batch$accepted_jobs == 1L)
  },
  single_prepare = {
    case <- direct_batch_case()
    spec <- case$spec
    spec$input <- rubric_responses(case$responses[1L, ])
    prepared <- prepare_scoring_batch(spec, store)
    stopifnot(prepared$batch$summary$jobs == 1L)
  },
  single = {
    submitted <- submit_scoring_batch(store)
    stopifnot(length(submitted$batch$accepted_jobs) == 1L,
              !is.null(submitted$batch$create_proof_sha256))
    expect_error(collect_scoring_batch(store, advance_waves = TRUE),
                 "rubricllm_scoring_batch_unsupported")
    first <- collect_scoring_batch(store, save_reference = TRUE, progress = FALSE)
    stopifnot(identical(first$status, "partial"), is.null(first$data$settled_cut))
    cut <- collect_scoring_batch(store, save_reference = TRUE, progress = FALSE)
    stopifnot(identical(cut$status, "ok"), !is.null(cut$data$settled_cut))
  },
  single_wave = {
    submitted <- submit_scoring_batch(store)
    stopifnot(length(submitted$batch$accepted_jobs) == 1L, identical(states(read_status()), "accepted"))
    final <- collect_scoring_batch(store, advance_waves = TRUE, wait_seconds = 15,
                                   save_reference = TRUE)
    stopifnot(identical(final$status, "ok"), identical(states(final), "accepted"),
              !is.null(attr(final, "result_reference")))
  },
  single_reopen = {
    audit <- scoring_batch_provenance(store)
    usage <- scoring_batch_usage(store)
    stopifnot(nrow(audit$results) == 2L, nrow(usage) == 1L, usage$input_tokens == 20)
  },
  stop("Unknown offline check phase.", call. = FALSE)
)
cat("PASS", args[[1L]], "\n")
