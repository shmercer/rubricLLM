# Fixture driver: evaluate exactly one installed public section in fresh R.
args <- commandArgs(trailingOnly = TRUE)
example <- system.file("examples", "openai-batch-walkthrough.R", package = "rubricLLM")
stopifnot(nzchar(example))
lines <- readLines(example)
marks <- grep("^## ", lines)
names(marks) <- sub("^## ", "", lines[marks])
start <- marks[[args[[1L]]]]
end <- c(marks[marks > start], length(lines) + 1L)[1L] - 1L
code <- parse(text = lines[seq.int(start + 1L, end)])
one_job <- Sys.getenv("GARDEN_CASE") == "single"
if (Sys.getenv("GARDEN_EXPECT_INTERRUPT") == "1") {
  stopifnot(args[[1L]] == "retry")
  error <- tryCatch({eval(code, envir = .GlobalEnv); NULL}, error = identity)
  stopifnot(inherits(error, "rubricllm_backend_protocol_error"))
  report <- retry_scoring_batch(store, inspect = TRUE)
  stopifnot(identical(report$reason[report$item_id == selected], "superseded"))
  cat("PASS garden intended interruption and registered selection\n")
  quit(status = 0L)
}
eval(code, envir = .GlobalEnv)
if (args[[1L]] == "setup") stopifnot(prepared$batch$summary$jobs == if (one_job) 1L else 2L)
if (args[[1L]] == "partial") {
  stopifnot(partial$status == "partial", identical(is.null(partial_id), one_job))
}
if (args[[1L]] == "select_retry" && one_job) stopifnot(!any(eligibility$eligible), is.na(selected))
if (args[[1L]] == "retry") {
  stopifnot(retry_result$status == "ok", retry_result$data$retried_requests == 1L)
  writeLines(retry_result$data$retry_id, "recovered-retry-id.txt")
}
if (args[[1L]] == "coverage_single") {
  stopifnot(coverage$overall$planned_scores == 8L, coverage$overall$admitted_scores == 8L,
            coverage$planned_requests == 4L)
}
if (args[[1L]] == "reopen") {
  stopifnot(identical(is.null(partial_id), one_job), original$verification == "verified")
  if (one_job) {
    stopifnot(nrow(original_scores) == 4L, nrow(original_usage) == 4L,
              !anyDuplicated(original_usage$attempt_id),
              all(original_scores$trait_01 == 0), all(original_scores$trait_02 == 0))
  }
}
if (args[[1L]] == "reopen_retries") {
  done <- final$results[final$results$status == "complete", ]
  original <- scoring_batch_provenance(store)
  original_complete <- original$results[original$results$status == "complete", ]
  expected <- ifelse(scores$item_id %in% original_complete$item_id, 0, 5)
  tokens <- summary(final)$tokens
  stopifnot(nrow(scores) == 4L, nrow(done) == 8L,
            setequal(scores$item_id, c("g01", "g02", "g03", "g04")),
            !anyDuplicated(usage$attempt_id), !anyDuplicated(usage$observation_id),
            identical(scores$trait_01, expected), identical(scores$trait_02, expected),
            nrow(usage) == 7L, all(usage$n_results == 2L),
            sum(!is.na(usage$parent_receipt_sha256)) == 3L,
            sum(usage$member_state == "provider_error") == 3L,
            all(is.na(usage$input_tokens[usage$member_state == "provider_error"])),
            all(is.na(usage$reported_cost_amount)),
            tokens$known_total[tokens$counter == "input_tokens"] == 80,
            tokens$known_total[tokens$counter == "output_tokens"] == 40,
            is.na(tokens$total[tokens$counter == "input_tokens"]))
}
cat("PASS garden", if (one_job) "single" else "waves", args[[1L]], "\n")
