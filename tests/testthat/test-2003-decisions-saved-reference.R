test_that("Decisions continuation binds the saved backend reference", {
  run <- list(run_id = "0123456789ab4def8123456789abcdef", store = "/project/run",
              mode = "live", source_manifest_sha256 = strrep("a", 64L))
  reference <- list(reference_version = 1L, run_id = run$run_id, store = run$store,
                    mode = run$mode, continuation = "resume",
                    source_manifest_sha256 = run$source_manifest_sha256)
  status <- list(data = list(saved_run = reference))
  expect_identical(validate_decisions_saved_reference(status, run, "resume"), reference)
  for (field in c("run_id", "store", "mode", "continuation", "source_manifest_sha256")) {
    mismatch <- status
    mismatch$data$saved_run[[field]] <- paste0("different-", reference[[field]])
    expect_error(validate_decisions_saved_reference(mismatch, run, "resume"),
                 class = "rubricllm_run_identity_error")
  }
  expect_error(validate_decisions_saved_reference(list(data = list()), run, "resume"),
               class = "rubricllm_run_identity_error")
})

test_that("ordinary Decisions receipts require the closed receipt run ID format", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(schema_version = 1L, store = store, backend_version = "0.1.0a3",
              provider = "mock", endpoint = "synthetic", model = "offline-live", mode = "live",
              run_id = "malformed", run_status = NULL, outcome = "unknown", exit_status = NULL,
              category = NULL, retryable = NULL, counts = NULL,
              decisions_reference_version = 1L, ordinary_store_identity = list())
  write_live_handle(run, file.path(store, "run-handle.json"))
  expect_error(read_scoring_run(store), class = "rubricllm_run_storage_error")
  expect_identical(list_scoring_runs(store)$verification, "invalid_record")
})

test_that("common Decisions progress renders bounded scientific and physical counts", {
  counts <- c("planned_assessments", "planned_requests", "observed_responses", "verified_successes",
              "terminal_failures", "unresolved_requests", "untouched_requests", "admitted_results",
              "eligible_retries", "selected_retry_assessments")
  event <- list(schema_version = 1L, event = "decisions_progress", mode = "bulk_live",
                stage = "recovering", elapsed_seconds = 15L,
                local = stats::setNames(vector("list", length(counts)), counts))
  event$local$planned_assessments <- 6L
  event$local$planned_requests <- 3L
  render <- function(event) {
    bytes <- charToRaw(as.character(jsonlite::toJSON(event, auto_unbox = TRUE, null = "null")))
    scoring_progress_line(bytes, "preparing", decisions_mode = "bulk_live")
  }
  expect_match(render(event), "assessments planned 6, physical requests planned 3", fixed = TRUE)
  event$local$planned_requests <- "not a count"
  expect_null(render(event))
})
