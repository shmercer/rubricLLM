test_that("the common backend must report a version 5 snapshot and pin its coverage", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(run_id = "007", store = store, decisions_reference_version = 1L)
  digest <- strrep("a", 64L)
  seal <- strrep("b", 64L)
  path <- file.path(store, "runs", strrep("c", 64L), decisions_object_path(digest))
  coverage <- list(planned_assessments = 6L, planned_requests = 3L, admitted_assessments = 0L,
                   unresolved_attempts = 0L, execution_settled = FALSE)
  data <- list(handoff_version = 5L, handoff_sha256 = digest, coverage = coverage,
               result_high_water_mark = 0L)
  receipt <- list(handoff_version = 5L, run_id = run$run_id, store_identity = "verified",
                  source_manifest_sha256 = seal, bundle_id = strrep("d", 64L),
                  provenance_manifest = NULL, result_high_water_mark = 0L, result_rows = 0L,
                  results = NULL, usage_high_water_mark = 0L, event_high_water_mark = 4L,
                  coverage = coverage)
  local_mocked_bindings(
    run_backend_process = function(executable, args, env, ...) {
      expect_true("--snapshot" %in% args)
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, command = "results publish-decisions", status = "ok", run_id = "007",
        run_status = NULL, artifacts = list(handoff = path), data = data, error = NULL
      )))
    },
    read_decisions_metadata = function(...) receipt
  )
  backend <- list(executable = "fixture", decisions_snapshots = TRUE)
  cut <- decisions_results_call("publish-decisions", run, backend)
  expect_identical(cut$coverage, coverage)
  expect_identical(read_decisions_handoff(cut, run)$result_rows, 0L)
  receipt$coverage$planned_assessments <- 7L
  expect_error(read_decisions_handoff(cut, run), class = "rubricllm_decisions_cut_invalid")
  receipt$coverage <- coverage
  run$source_manifest_sha256 <- strrep("e", 64L)
  expect_error(read_decisions_handoff(cut, run), class = "rubricllm_decisions_cut_invalid")
  data$coverage$execution_settled <- TRUE
  data$coverage$unresolved_attempts <- 1L
  expect_error(decisions_results_call("publish-decisions", run, backend),
               class = "rubricllm_backend_protocol_error")
})
