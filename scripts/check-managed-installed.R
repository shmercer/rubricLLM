# Invoked once per phase by JudgmentLLM's offline managed CI driver.
library(rubricLLM)
phase <- commandArgs(TRUE)[[1L]]
console <- Sys.getenv("MANAGED_R_CONSOLE")
stopifnot(identical(normalizePath(getNamespaceInfo(asNamespace("rubricLLM"), "path")),
                    normalizePath(file.path(Sys.getenv("MANAGED_R_LIBRARY"), "rubricLLM"))))
options(rubricllm.backend = console)

make_rubric <- function() {
  rubric_spec("park", "Park proposals", list(
    rubric_trait("01", "Clarity", "Assess clarity.", c(low = 0, middle = 4)),
    rubric_trait("02", "Support", "Assess the reason.", c(low = 0, middle = 7))
  ))
}
samples <- c("Add a bench by the gate.", "Plant a maple.", "Leave room to walk.", "Paint the sign.")
reopen <- function(run, digest, folder) scoring_results(run, digest, destination = folder)
collect <- function(advance = FALSE) {
  collect_scoring_batch("batch-store", advance_waves = advance, wait_seconds = 12,
                        progress = FALSE, save_reference = TRUE)
}

switch(phase,
  setup = {
    options(rubricllm.backend = NULL)
    stopifnot(identical(rubricllm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    Sys.setenv(RUBRICLLM_BACKEND = console)
    stopifnot(identical(rubricllm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    print(sessionInfo())
  },
  interrupt = {
    utils::write.csv(data.frame(item_id = c("01", "002", "3"), text = samples[1:3]),
                     "input.csv", row.names = FALSE)
    spec <- scoring_spec("mock", "synthetic", "synthetic-decisions", "input.csv",
      make_rubric(), schema_version = 4L, execution = execution_spec("live", concurrency = 1L,
        request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
    fault <- tryCatch(score_responses(spec, "store", progress = FALSE), error = identity)
    if (!inherits(fault, "rubricllm_backend_protocol_error") || fault$exit_status != 77L) stop(fault)
    stopifnot(file.exists("interrupted"))
    run <- read_scoring_run("store")
    # Inspect and export from the undisturbed installed console.
    options(rubricllm.backend = Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE"))
    status <- scoring_status(run)
    stopifnot(identical(status$run_id, run$run_id), status$data$results == 2L,
              status$data$submission_certainty$accepted == 2L)
    digest <- publish_scoring_results(run, destination = "partial")
    part <- reopen(run, digest, "partial")
    stopifnot(nrow(part$results) == 2L, nrow(part$usage) >= 1L,
              all(part$results$attempt_id == readLines("admitted-attempt.txt", warn = FALSE)))
    saveRDS(list(run = run, digest = digest, results = part$results), "partial.rds")
  },
  continue = {
    prior <- readRDS("partial.rds")
    status <- resume_scoring(prior$run, progress = FALSE)
    stopifnot(identical(status$run_id, prior$run$run_id), status$run_status == "completed",
              status$data$attempts == 3L)
    digest <- publish_scoring_results(prior$run, save_reference = TRUE, destination = "settled")
    cut <- reopen(prior$run, digest, "settled")
    saved <- reopen(prior$run, prior$digest, "partial")
    expected_scores <- c("01" = 2, "02" = 3.5)
    expected_assessments <- as.vector(outer(c("01", "002", "3"), names(expected_scores), paste))
    stopifnot(identical(saved$results, prior$results), nrow(cut$results) == 6L,
              setequal(paste(cut$results$item_id, cut$results$trait_id), expected_assessments),
              all(cut$results$status == "complete"),
              all(cut$results$primary_score == expected_scores[cut$results$trait_id]),
              nrow(cut$usage) == 3L, !anyDuplicated(cut$usage$attempt_id),
              identical(prior$results, cut$results[cut$results$attempt_id %in% prior$results$attempt_id, ]),
              all(cut$results$attempt_id %in% cut$usage$attempt_id))
    saveRDS(list(digest = digest, results = cut$results, usage = cut$usage), "settled.rds")
    writeLines(as.character(nrow(cut$usage)), "physical-count.txt")
  },
  reopen = {
    prior <- readRDS("partial.rds")
    settled <- readRDS("settled.rds")
    stopifnot(file.rename("store", "inactive-store"))
    cut <- reopen(prior$run, settled$digest, "settled")
    stopifnot(identical(cut$results, settled$results), identical(cut$usage, settled$usage))
  },
  publication = {
    name <- "discovered managed scoring can recover its exact detached publication"
    path <- system.file("tests", "testthat", "test-2000-live-scoring.R",
                        package = "rubricLLM", mustWork = TRUE)
    result <- as.data.frame(testthat::test_file(path, package = "rubricLLM", desc = name,
                                             stop_on_failure = TRUE, stop_on_warning = TRUE))
    stopifnot(nrow(result) == 1L, identical(result$test, name), !result$skipped, result$passed > 0)
  },
  `batch-prepare` = {
    input <- rubric_responses(data.frame(ID = c("001", "1", "003", "4"), text = samples))
    spec <- scoring_spec("anthropic", "messages", "claude-haiku-5-5", input, make_rubric(),
      capture = "full", generation = generation_spec(max_output_tokens = 500L),
      execution = execution_spec("batch_native", grouping = "grouped", explanations = TRUE, cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native", native_mechanism = "anthropic.messages.output_config.format"))
    run <- prepare_scoring_batch(spec, "batch-store", max_job_requests = 2L)
    before <- scoring_status("batch-store")
    stopifnot(run$outcome == "prepared", before$data$batch$accepted_jobs == 0L,
              before$data$batch$jobs == 2L)
  },
  `batch-submit` = {
    run <- submit_scoring_batch("batch-store")
    stopifnot(run$batch$summary$accepted_jobs == 1L)
  },
  `batch-collect` = {
    partial <- collect()
    stopifnot(partial$status == "partial", partial$data$batch$accepted_jobs == 1L,
              is.null(attr(partial, "result_reference")))
    report <- scoring_batch_coverage("batch-store", attr(partial, "bundle_id"))
    stopifnot(report$overall$planned_scores == 8L, report$overall$admitted_scores == 4L)
  },
  `batch-advance` = {
    final <- collect(TRUE)
    stopifnot(final$status == "ok", final$data$batch$accepted_jobs == 2L,
              !is.null(attr(final, "result_reference")))
    saveRDS(attr(final, "bundle_id"), "batch-cut.rds")
  },
  `batch-reopen` = {
    reopened <- scoring_batch_coverage("batch-store", readRDS("batch-cut.rds"))
    results <- reopened$results
    usage <- reopened$usage
    keys <- paste(results$item_id, results$trait_id)
    expected <- as.vector(outer(c("001", "1", "003", "4"), c("01", "02"), paste))
    scores <- c("01" = 4, "02" = 7)
    stopifnot(reopened$overall$planned_scores == 8L, reopened$overall$admitted_scores == 8L,
              nrow(results) == 8L, setequal(keys, expected),
              all(results$primary_score == unname(scores[results$trait_id])),
              all(results$explanation == "A supporting phrase."),
              nrow(usage) == 4L, !anyNA(usage$observation_id), !anyDuplicated(usage$observation_id),
              !anyDuplicated(usage$attempt_id), setequal(usage$attempt_id, results$attempt_id),
              all(usage$input_tokens == 7), all(usage$output_tokens == 3))
  },
  stop("Unknown managed CI phase: ", phase)
)
cat("Verified rubricLLM", phase, "\n")
