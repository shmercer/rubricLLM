# Every phase runs through the installed package in a fresh R session.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
phase <- args[[1L]]
case <- args[[2L]]
retry_supported <- identical(args[3L], "retry-supported")
capacity <- identical(case, "capacity")
store <- "store"
essays <- c("007", "7", "021", "010")
status <- function() scoring_status(store)$data
states <- function(data) vapply(data$original_jobs, `[[`, "", "state")
collect <- function(run = store, ...) {
  collect_scoring_batch(run, deadline_seconds = 4, wait_seconds = 8,
                        poll_interval_seconds = 1, save_reference = TRUE, ...)
}
fails_as <- function(expr, class) {
  failure <- tryCatch(force(expr), error = identity)
  if (!inherits(failure, class)) {
    if (inherits(failure, "error")) stop(failure)
    stop("Expected ", class)
  }
  invisible(failure)
}

switch(phase,
  prepare = {
    levels <- c(low = 0, middle = 2, high = 5)
    rubric <- rubric_spec("001", "Synthetic", list(
      rubric_trait("01", "Quality", "Assess clarity", levels),
      rubric_trait("02", "Reasoning", "Assess reasoning", levels)
    ))
    text <- paste("Synthetic essay", essays)
    if (capacity) {
      passage <- 'The writer claims "clarity" and cites an example from Montréal. '
      text <- paste(text, strrep(passage, 36000L))
    }
    input <- rubric_responses(data.frame(ID = essays, text = text))
    spec <- scoring_spec("anthropic", "messages",
      if (case == "retained") "claude-sonnet-5-5" else "claude-haiku-5-5",
      input, rubric, capture = "full",
      generation = generation_spec(max_output_tokens = 4096L),
      execution = execution_spec("batch_native", grouping = "grouped", cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "anthropic.messages.output_config.format"))
    run <- prepare_scoring_batch(spec, store)
    stopifnot(run$outcome == "prepared", run$batch$summary$jobs == if (case == "single") 1L else 2L)
    if (capacity) {
      partition <- jsonlite::read_json(run$batch$manifest)$ordinary_partition
      stopifnot(partition$max_input_bytes == 33554432L, partition$max_requests == 2L)
    }
    if (case != "single") {
      stopifnot(length(run$batch$original_shards) == 2L,
                identical(states(status()), c("ready", "capacity_waiting")))
      saveRDS(run, "prepared.rds")
    }
  },
  before_submit = {
    fails_as(collect(advance_waves = TRUE), "rubricllm_batch_submission_state_error")
    fails_as(resume_scoring_batch(store), "rubricllm_batch_submission_state_error")
  },
  missing_key = {
    fails_as(submit_scoring_batch(store), "rubricllm_backend_command_error")
    stopifnot(read_scoring_run(store)$outcome == "prepared")
  },
  submit = {
    run <- submit_scoring_batch(store)
    stopifnot(length(run$batch$accepted_jobs) == 1L)
    if (case == "single") {
      stopifnot(run$outcome == "submitted", !is.null(run$batch$create_receipt))
    } else {
      stopifnot(run$outcome == "partial", run$run_id == readRDS("prepared.rds")$run_id,
                identical(states(list(original_jobs = run$batch$original_jobs)),
                          c("accepted", "capacity_waiting")))
      saveRDS(run, "submitted.rds")
    }
  },
  partial = {
    answer <- collect(readRDS("submitted.rds"))
    id <- attr(answer, "bundle_id")
    stopifnot(answer$status == "partial", answer$data$batch$accepted_jobs == 1L,
              answer$data$batch$missing_members == 2L, is.null(attr(answer, "result_reference")))
    audit <- scoring_batch_provenance(store, id)
    usage <- scoring_batch_usage(store, id)
    stopifnot(nrow(audit$results) == 4L, nrow(usage) == 4L,
              sum(!is.na(usage$observation_id)) == 2L,
              unname(summary(audit)$members[["no_accepted_job"]]) == 2L)
    writeLines(id, "partial.txt")
  },
  wrong_key = {
    fails_as(collect(advance_waves = TRUE), "rubricllm_backend_command_error")
    fails_as(resume_scoring_batch(store), "rubricllm_backend_command_error")
  },
  release_held = {
    answer <- collect(advance_waves = TRUE)
    stopifnot(answer$status == "partial", attr(answer, "exit_status") == 3L,
              "original_wave_release_unverified" %in% unlist(answer$data$collection$codes),
              identical(states(answer$data), c("accepted", "capacity_waiting")),
              answer$data$batch$missing_members == 3L,
              is.null(attr(answer, "result_reference")),
              identical(answer$data$original_jobs[[1L]], readRDS("submitted.rds")$batch$original_jobs[[1L]]))
    writeLines(attr(answer, "bundle_id"), "partial.txt")
  },
  release_held_reopen = {
    stopifnot(identical(states(status()), c("accepted", "capacity_waiting")))
    usage <- scoring_batch_usage(store, readLines("partial.txt"))
    stopifnot(sum(!is.na(usage$observation_id)) == 1L)
  },
  interrupt = {
    error <- fails_as(if (case %in% c("retained", "capacity")) collect(advance_waves = TRUE) else
      resume_scoring_batch(store), "rubricllm_backend_protocol_error")
    stopifnot(error$exit_status == 77L)
  },
  retained = {
    run <- read_scoring_run(store)
    reply <- status()
    stopifnot(run$outcome == "unknown", identical(states(reply), c("accepted", "accepted")),
              identical(reply$original_jobs[[1L]], readRDS("submitted.rds")$batch$original_jobs[[1L]]),
              reply$original_jobs[[2L]]$acceptance$create_receipt$remote_id == "msgbatch_2")
    saveRDS(reply$original_jobs, "retained.rds")
    stopifnot(nrow(scoring_batch_provenance(run, readLines("partial.txt"))$results) == 4L)
  },
  uncertain_status = {
    reply <- status()
    stopifnot(identical(states(reply), c("accepted", "acceptance_uncertain")),
              reply$batch$unresolved_operations == 1L)
    stopifnot(nrow(scoring_batch_provenance(store, readLines("partial.txt"))$results) == 4L)
  },
  uncertain_again = {
    fails_as(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
    stopifnot(resume_scoring_batch(store)$status == "partial")
    answer <- collect(advance_waves = TRUE)
    stopifnot(answer$status == "partial", is.null(attr(answer, "result_reference")),
              identical(states(answer$data), c("accepted", "acceptance_uncertain")))
  },
  finish = {
    messages <- character()
    answer <- withCallingHandlers(
      collect(advance_waves = case == "advance", progress = TRUE),
      message = function(m) messages <<- c(messages, conditionMessage(m))
    )
    stopifnot(any(grepl("Collection started", messages)),
              any(grepl("Collection settled", messages)),
              answer$status == "ok", answer$data$batch$accepted_jobs == 2L,
              answer$data$batch$missing_members == 0L, !is.null(attr(answer, "result_reference")))
    if (case %in% c("retained", "capacity")) {
      stopifnot(identical(answer$data$original_jobs, readRDS("retained.rds")))
    }
    saveRDS(answer$data$original_jobs, "final-jobs.rds")
    writeLines(attr(answer, "bundle_id"), "final.txt")
  },
  reopen = {
    run <- read_scoring_run(store)
    stopifnot(identical(status()$original_jobs, readRDS("final-jobs.rds")))
    audit <- scoring_batch_provenance(run)
    final <- readLines("final.txt")
    stopifnot(identical(audit$manifest$bundle_id, final),
              identical(audit$results, scoring_batch_provenance(run, final)$results))
    scores <- as_score_table(audit)
    expected <- c("007|01" = NA, "007|02" = NA, "7|01" = 2, "7|02" = 2,
                  "021|01" = 5, "021|02" = 0, "010|01" = 0, "010|02" = 5)
    keys <- paste(scores$item_id, scores$trait_id, sep = "|")
    stopifnot(!anyDuplicated(keys), setequal(keys, names(expected)),
              identical(scores$primary_score, unname(expected[keys])))
    usage <- scoring_batch_usage(run)
    report <- summary(audit)
    input <- report$tokens[report$tokens$counter == "input_tokens", ]
    stopifnot(nrow(usage) == 4L, !anyNA(usage$observation_id), !anyDuplicated(usage$observation_id),
              all(usage$n_results == 2L), sum(is.na(usage$input_tokens)) == 1L,
              sum(usage$input_tokens == 0, na.rm = TRUE) == 1L,
              sum(usage$input_tokens, na.rm = TRUE) == 14,
              input$n_attempts_reporting == 3L, is.na(input$total), input$known_total == 14,
              report$n_observed_attempts == 4L, sum(report$outcomes) == 8L)
    stopifnot(nrow(scoring_batch_provenance(run, readLines("partial.txt"))$results) == 4L)
    if (retry_supported || capacity) {
      retry <- retry_scoring_batch(run, inspect = TRUE)
      stopifnot(nrow(retry) == length(essays), !any(retry$eligible))
    } else {
      fails_as(retry_scoring_batch(run, inspect = TRUE), "rubricllm_scoring_batch_unsupported")
    }
    if (capacity) {
      fails_as(retry_scoring_batch(run), "rubricllm_batch_retry_selection_error")
      partial <- readLines("partial.txt")
      early <- scoring_batch_coverage(run, partial)
      settled <- scoring_batch_coverage(run)
      for (cut in list(early, settled)) {
        stopifnot(cut$overall$planned_scores == 8L, cut$planned_requests == 4L,
                  !anyDuplicated(stats::na.omit(cut$usage$observation_id)))
      }
      stopifnot(early$overall$admitted_scores == 2L, early$overall$missing_scores == 6L,
                early$usage_summary$n_observed_attempts == 2L,
                settled$overall$admitted_scores == 6L, settled$overall$missing_scores == 2L,
                settled$usage_summary$n_observed_attempts == 4L,
                all(settled$by_trait$admitted_scores == 3L),
                identical(settled$usage, usage),
                identical(settled$results, audit$results))
      fails_as(scoring_batch_coverage(run, final, include_retries = TRUE),
               "rubricllm_backend_command_error")
    } else {
      fails_as(scoring_batch_coverage(run), "rubricllm_scoring_batch_unsupported")
    }
  },
  replay = {
    fails_as(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
    stopifnot(resume_scoring_batch(store)$status == "ok")
    answer <- collect(advance_waves = TRUE)
    stopifnot(answer$status == "ok", attr(answer, "result_reference")$bundle_id == readLines("final.txt"))
  },
  single_collect = {
    fails_as(collect(advance_waves = TRUE), "rubricllm_scoring_batch_unsupported")
    answer <- collect()
    stopifnot(answer$status == "ok", answer$data$batch$accepted_jobs == 1L,
              !is.null(answer$data$settled_cut))
  },
  single_reopen = {
    stopifnot(nrow(scoring_batch_provenance(store)$results) == 8L,
              nrow(scoring_batch_usage(store)) == 4L)
  },
  stop("Unknown test phase")
)
cat("PASS", case, phase, "\n")
