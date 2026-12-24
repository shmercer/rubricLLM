test_that("legacy ordinary and unsealed bound Decisions fail before backend lookup", {
  run <- list(run_id = "0123456789ab4def8123456789abcdef", store = "/project/run",
              mode = "live", decisions_reference_version = 1L)
  local_mocked_bindings(scoring_run_backend = function(...) stop("Unexpected backend lookup"))
  expect_error(scoring_lifecycle_target(run, NULL), class = "rubricllm_run_identity_error")
  expect_error(scoring_lifecycle_target(run, NULL, inspect = TRUE, allow_unsealed_status = TRUE),
               class = "rubricllm_run_identity_error")
  run$decisions_reference_version <- NULL
  run$provider <- "openai"
  run$endpoint <- "decisions"
  run$schema_version <- 1L
  expect_error(scoring_lifecycle_target(run, NULL), class = "rubricllm_run_identity_error")
  expect_error(scoring_lifecycle_target(run, NULL, inspect = TRUE, allow_unsealed_status = TRUE),
               class = "rubricllm_run_identity_error")
  run$schema_version <- 2L
  expect_error(scoring_lifecycle_target(run, NULL), class = "rubricllm_run_identity_error")
})

test_that("historical Decisions capability probes share the original execution deadline", {
  deadline_expected <- scoring_deadline(20)
  backend <- list(executable = "reviewed-console")
  run <- list(provider = "openai", endpoint = "decisions", mode = "live")
  probes <- character()
  local_mocked_bindings(
    run_backend_process = function(executable, args, ..., deadline) {
      expect_identical(deadline, deadline_expected)
      probes <<- c(probes, paste(args, collapse = " "))
      list(status = 0L, stdout = "Start or recover an eligible Decisions preparation")
    },
    installed_backend_identity = function(backend, deadline) {
      expect_identical(deadline, deadline_expected)
      probes <<- c(probes, "installed identity")
      pin <- read_backend_pin(decisions_results_roles[[1L]])
      list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
    }
  )
  expect_true(grouped_decisions_can_start(run, backend, deadline_expected))
  expect_identical(probes, c("runs start --help", "installed identity"))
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
