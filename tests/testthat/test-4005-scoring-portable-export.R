test_that("portable exports only report completeness supported before publication", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  source_directory <- file.path(root, "run")
  dir.create(source_directory)
  artifact <- file.path(source_directory, "history.jsonl")
  fixture <- testthat::test_path("fixtures", "batch-results-jsonl.jsonl")
  expect_true(file.copy(fixture, artifact))
  envelope <- jsonlite::read_json(testthat::test_path("fixtures", "batch-results-jsonl-envelope.json"))
  envelope$artifacts$store <- root
  envelope$data$files[[1L]]$path <- artifact

  run <- list(mode = "live", schema_version = 1L, run_id = envelope$run_id, store = root)
  status <- list(run_status = "running", artifacts = list(run_directory = source_directory),
                 data = list(executor_active = TRUE, recovery_required = FALSE,
                             unresolved_submissions = 0L, results = 1L))
  export_stores <- character()
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    saved_run_backend = function(...) list(executable = "reviewed-console"),
    scoring_lifecycle_target = function(run, backend, inspect) {
      expect_true(inspect)
      list(backend = backend, status = status)
    },
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[1:2], c("results", "export"))
      export_stores <<- c(export_stores, args[match("--store", args) + 1L])
      list(status = 0L, stdout = rubric_encode_json(envelope))
    }
  )

  received <- function(directory) {
    files <- export_scoring_results(run, file.path(root, directory))
    read_rubric_results(files$results, export = files$export)
  }
  # The backend's output says completed, but scoring was still active at the
  # first inspection. It may have completed after choosing these rows.
  concurrent <- received("concurrent")
  expect_true(concurrent$export$data$incomplete_source)
  expect_identical(nrow(concurrent$results), envelope$data$row_count)
  expect_identical(concurrent$export$data$result_high_water_mark, envelope$data$result_high_water_mark)

  status$run_status <- "completed"
  status$data$executor_active <- FALSE
  status$data$results <- 3L
  expect_true(received("older-cut")$export$data$incomplete_source)

  status$data$results <- envelope$data$row_count
  expect_false(received("confirmed-cut")$export$data$incomplete_source)
  envelope$data$incomplete_source <- TRUE
  expect_true(received("backend-incomplete")$export$data$incomplete_source)
  expect_identical(export_stores, rep(root, 4L))

  catalog <- file.path(root, "authority")
  managed_directory <- file.path(catalog, "run")
  dir.create(managed_directory, recursive = TRUE)
  managed_artifact <- file.path(managed_directory, "history.jsonl")
  expect_true(file.copy(artifact, managed_artifact))
  run$original_live <- list(catalog = catalog)
  status$artifacts$run_directory <- managed_directory
  envelope$artifacts$store <- catalog
  envelope$data$files[[1L]]$path <- managed_artifact
  envelope$data$incomplete_source <- FALSE
  expect_false(received("managed-cut")$export$data$incomplete_source)
  expect_identical(tail(export_stores, 1L), catalog)
})

test_that("status can inspect a legacy Decisions receipt that cannot authorize export", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  backend <- list(executable = "reviewed-console")
  run <- list(mode = "live", schema_version = 1L, run_id = "0123456789ab4def8123456789abcdef",
              store = store, provider = "mock", endpoint = "synthetic")
  status <- list(run_id = run$run_id, run_status = "interrupted",
                 data = list(decisions = list(recovery_required = TRUE)))
  calls <- character()
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    saved_run_backend = function(...) backend,
    scoring_run_backend = function(...) backend,
    scoring_lifecycle_call = function(command, ...) {
      calls <<- c(calls, paste(command, collapse = " "))
      status
    },
    run_backend_process = function(...) stop("Unexpected publication without the original seal")
  )
  expect_identical(scoring_status(run, backend), status)
  directory <- file.path(store, "export")
  expect_error(export_scoring_results(run, directory, backend = backend),
               class = "rubricllm_run_identity_error")
  expect_false(dir.exists(directory))
  expect_identical(calls, rep("runs status", 2L))
})
