# Run the exact lines inside a section of the installed, sectioned R example.
args <- commandArgs(trailingOnly = TRUE)
stage <- args[[1L]]
headings <- c(
  setup = "Prepare and preview locally",
  submit = "Submit once",
  collect = "Collect the original results",
  report = "Report the settled original results",
  partial = "Optional: inspect a saved partial result",
  advance = "Optional: advance later original jobs or continue a wave wait after expiry",
  select = "Optional: inspect eligibility and save the essays to retry",
  retry = "Optional: send or recover the saved retry",
  collect_retry = "Optional: collect the accepted retry",
  combined = "Optional: report settled original and retry results together"
)
example <- system.file("examples", "openai-batch-walkthrough.R", package = "rubricLLM", mustWork = TRUE)
source(example)
stopifnot(!file.exists(store) || stage != "setup")
# A pending fixture job never completes on its own. Shorten only the test wait.
wait_seconds <- 3
poll_seconds <- 0.1
lines <- readLines(example)
marks <- grep("^## ", lines)
start <- match(paste("##", headings[[stage]]), lines)
end <- min(marks[marks > start]) - 1L
section <- parse(text = lines[seq.int(start + 1L, end)])[[1L]]
stopifnot(identical(section[[1L]], as.name("if")), identical(section[[2L]], FALSE))
code <- section[[3L]]
one_job <- Sys.getenv("GARDEN_CASE") == "single"
expect <- Sys.getenv("GARDEN_EXPECT")

if (expect == "interrupted") {
  stopifnot(stage == "retry")
  error <- tryCatch({eval(code, envir = .GlobalEnv); NULL}, error = identity)
  stopifnot(inherits(error, "rubricllm_backend_protocol_error"), file.exists(selection_file),
            !file.exists(accepted_file), identical(readRDS(selection_file), selected))
  report <- retry_scoring_batch(store, inspect = TRUE)
  stopifnot(identical(report$reason[report$item_id == selected], "superseded"))
  cat("PASS garden intended interruption and registered selection\n")
  quit(status = 0L)
}
if (expect == "duplicate") {
  stopifnot(stage == "submit")
  error <- tryCatch({eval(code, envir = .GlobalEnv); NULL}, error = identity)
  stopifnot(inherits(error, "rubricllm_batch_submission_state_error"))
  cat("PASS garden refused a second original submission\n")
  quit(status = 0L)
}
if (expect == "unsettled") {
  error <- tryCatch({eval(code, envir = .GlobalEnv); NULL}, error = identity)
  stopifnot(inherits(error, "rubricllm_result_reference_error"), !file.exists(selection_file))
  cat("PASS garden refused ", stage, " before original settlement\n", sep = "")
  quit(status = 0L)
}
eval(code, envir = .GlobalEnv)
if (stage == "setup") {
  stopifnot(prepared$batch$summary$jobs == if (one_job) 1L else 2L)
  stopifnot(grepl("Plant herbs near the entrance.", preview$data$text, fixed = TRUE),
            grepl("Add a water tap", preview$data$text, fixed = TRUE))
}
if (stage == "collect" && expect == "partial") {
  stopifnot(!garden_settled(original_wait), original_wait$status == "partial",
            identical(file.exists(partial_file), !one_job))
}
if (stage == "select" && one_job) {
  stopifnot(!any(eligibility$eligible), !length(selected), !file.exists(selection_file))
}
if (stage == "retry" && !one_job) {
  stopifnot(retry_result$status == "ok", retry_result$data$retried_requests == 1L,
            !file.exists(selection_file), identical(readRDS(accepted_file), selected))
  writeLines(retry_result$data$retry_id, "recovered-retry-id.txt")
}
if (stage == "retry" && one_job) stopifnot(!exists("retry_result"))
if (stage == "report") {
  scores <- original_report$scores
  usage <- original_report$usage
  coverage <- original_report$coverage
  stopifnot(nrow(scores) == 4L, nrow(usage) == 4L, !anyDuplicated(usage$attempt_id))
  if (one_job) {
    stopifnot(coverage$overall$planned_scores == 8L, coverage$overall$admitted_scores == 8L,
              coverage$planned_requests == 4L, all(scores$trait_01 == 0), all(scores$trait_02 == 0))
  } else {
    stopifnot(is.null(coverage), sum(original_report$results$status == "complete") == 2L,
              sum(usage$member_state == "provider_error") == 3L)
  }
}
if (stage == "combined") {
  if (expect == "pending") {
    stopifnot(!exists("combined_report"))
  } else {
    scores <- combined_report$scores
    usage <- combined_report$usage
    done <- combined_report$results[combined_report$results$status == "complete", ]
    original <- scoring_batch_provenance(store)
    original_complete <- original$results[original$results$status == "complete", ]
    expected <- ifelse(scores$item_id %in% original_complete$item_id, 0, 5)
    tokens <- summary(scoring_batch_provenance(store, include_retries = TRUE))$tokens
    stopifnot(is.null(combined_report$coverage), nrow(scores) == 4L, nrow(done) == 8L,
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
}
cat("PASS garden", if (one_job) "single" else "waves", stage, "\n")
