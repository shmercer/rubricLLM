discovery_test_run <- function(store, id = "original", outcome = "unknown") {
  dir.create(store, recursive = TRUE)
  store <- normalizePath(store, winslash = "/")
  run <- scoring_run(list(
    schema_version = 1L, store = store, backend_version = "0.1.0a3",
    provider = "mock", endpoint = "synthetic", model = "offline-live", mode = "live",
    run_id = id, run_status = NULL, outcome = outcome,
    exit_status = if (outcome == "interrupted") 130L else NULL,
    category = if (outcome == "interrupted") "interrupted" else NULL,
    retryable = if (outcome == "interrupted") TRUE else NULL, counts = NULL
  ))
  write_live_handle(run, file.path(store, "run-handle.json"))
  run
}

test_that("discovery verifies an interrupted managed generative run without advancing it", {
  project <- withr::local_tempdir()
  run <- discovery_test_run(file.path(project, "scored"), outcome = "interrupted")
  run$provider <- "openai"
  run$endpoint <- "responses"
  run$managed_backend_payload_sha256 <- strrep("a", 64L)
  run$original_live <- list(reference_version = 1L, configuration_file_sha256 = strrep("b", 64L),
                            source_manifest_sha256 = strrep("c", 64L),
                            catalog = file.path(run$store, "authority"))
  handle <- file.path(run$store, "run-handle.json")
  write_live_handle(run, handle)
  calls <- 0L
  local_mocked_bindings(
    saved_run_backend = function(...) list(version = run$backend_version, roles = managed_study_backend_roles),
    original_scoring_target = function(run, backend, ...) {
      expect_identical(run$run_id, "original")
      calls <<- calls + 1L
      list(status = list(run_status = "running", data = list(
        planned_tasks = 2L, completed_tasks = 0L, unresolved_submissions = 0L)))
    },
    run_backend_credential_process = function(...) stop("Unexpected advancement.")
  )
  row <- list_scoring_runs(project)
  expect_identical(row$run_id, "original")
  expect_identical(row$verification, "verified")
  expect_identical(row$status, "running")
  expect_true(row$interrupted)
  expect_false(row$provider_outcome_unresolved)
  expect_identical(row$completed_tasks, 0)
  expect_identical(calls, 1L)

  run$original_live$catalog <- NULL
  write_live_handle(run, handle)
  expect_identical(list_scoring_runs(project)$verification, "unverifiable")
  expect_identical(calls, 1L)
})

test_that("discovery keeps invalid and relocated records visible without backend lookup", {
  project <- withr::local_tempdir()
  empty <- file.path(project, "empty")
  dir.create(empty)
  good <- discovery_test_run(file.path(project, "first", "original"))
  copied <- file.path(project, "copy")
  fs::dir_copy(good$store, copied)
  moved <- file.path(project, "moved")
  expect_true(file.rename(good$store, moved))
  malformed <- file.path(project, "malformed")
  dir.create(malformed)
  writeLines("{", file.path(malformed, "run-handle.json"))
  historical <- file.path(project, "historical")
  dir.create(historical)
  writeLines('{"schema_version":98}', file.path(historical, "run-handle.json"))
  other <- discovery_test_run(file.path(withr::local_tempdir(), "outside"))
  if (.Platform$OS.type == "unix") expect_true(file.symlink(other$store, file.path(project, "link")))

  local_mocked_bindings(saved_run_backend = function(...) stop("Unexpected backend selection."))
  expect_equal(nrow(list_scoring_runs(empty)), 0L)
  runs <- list_scoring_runs(project)
  expect_setequal(basename(runs$location), c("copy", "historical", "malformed", "moved"))
  status <- setNames(runs$verification, basename(runs$location))
  expect_identical(unname(status[c("moved", "copy")]), rep("location_mismatch", 2L))
  expect_identical(unname(status[c("historical", "malformed")]),
                   c("incompatible", "invalid_record"))
  expect_true(all(is.na(runs$run_id)))
  expect_true(all(is.na(runs$status)))
  expect_error(read_scoring_run(moved), class = "rubricllm_run_location_mismatch")
  expect_error(resume_scoring(moved), class = "rubricllm_run_location_mismatch")
  expect_error(collect_scoring_batch(copied), class = "rubricllm_run_location_mismatch")
})

test_that("an interrupted bound run uses only the non-writing preparation proof", {
  local_direct_scoring_fixture()
  project <- withr::local_tempdir()
  interrupted <- discovery_test_run(file.path(project, "interrupted"), outcome = "interrupted")
  interrupted$schema_version <- 2L
  interrupted$preparation_identity <- "original-preparation"
  interrupted$source_manifest_sha256 <- paste(rep("a", 64L), collapse = "")
  write_live_handle(interrupted, file.path(interrupted$store, "run-handle.json"))
  proof <- c(grouped_decisions_proof_address(interrupted),
             list(source_manifest_sha256 = interrupted$source_manifest_sha256))
  writeLines(rubric_encode_json(proof), grouped_decisions_proof_path(interrupted))
  launched <- character()
  failure <- NULL
  local_mocked_bindings(
    saved_run_backend = function(backend) {
      expect_identical(backend, "chosen")
      list(version = interrupted$backend_version, roles = study_batch_backend_role)
    },
    scoring_lifecycle_call = function(command, run, backend, extra, deadline = NULL) {
      launched <<- c(launched, paste(command, collapse = " "))
      expect_identical(extra, c("--preparation-identity", interrupted$preparation_identity))
      if (!is.null(failure)) {
        stop(errorCondition("Preparation verification failed.",
                            class = "rubricllm_backend_command_error", category = failure))
      }
      list(data = list(source_manifest_sha256 = interrupted$source_manifest_sha256))
    }
  )
  row <- list_scoring_runs(project, backend = "chosen")
  expect_identical(launched, "runs preparation-proof")
  expect_identical(row$verification, "verified")
  expect_identical(row$run_id, interrupted$run_id)
  expect_true(row$interrupted)
  expect_identical(row$status, NA_character_)
  expect_identical(row$provider_outcome_unresolved, NA)
  expect_identical(row$completed_tasks, NA_real_)
  expect_identical(read_scoring_run(row$location), interrupted)

  failure <- "execution"
  row <- list_scoring_runs(project, backend = "chosen")
  expect_identical(row$verification, "unverifiable")
  expect_match(row$detail, "original storage identity or saved data integrity", fixed = TRUE)
  failure <- "validation"
  row <- list_scoring_runs(project, backend = "chosen")
  expect_identical(row$verification, "unverifiable")
  expect_match(row$detail, "original storage identity or preparation", fixed = TRUE)
})

test_that("a legacy copy at the saved path never receives original-run authority", {
  project <- withr::local_tempdir()
  run <- discovery_test_run(file.path(project, "legacy"))
  archived <- file.path(project, "archived")
  expect_true(file.rename(run$store, archived))
  fs::dir_copy(archived, run$store)
  local_mocked_bindings(saved_run_backend = function(...) stop("Unexpected backend selection."))
  rows <- list_scoring_runs(project)
  expect_identical(rows$verification[basename(rows$location) == "legacy"], "unverifiable")
  expect_true(all(is.na(rows$run_id)))
  expect_true(all(is.na(rows$status)))
})

test_that("managed Batch discovery verifies the installed runtime before reading the audit", {
  root <- withr::local_tempdir()
  run <- discovery_test_run(file.path(root, "batch"))
  run$mode <- "batch_native"
  run$batch <- list()
  backend <- list(version = run$backend_version, roles = managed_study_backend_role)
  verified <- FALSE
  local_mocked_bindings(
    verify_managed_backend = function(backend) verified <<- TRUE,
    saved_run_batch_evidence = function(run, backend, scratch) {
      expect_true(verified)
      list(scope = "including follow-up jobs", planned_tasks = 8L, completed = 3L,
           failed = 0L, cancelled = 0L, unresolved = FALSE)
    }
  )
  row <- saved_run_status_row(run, backend, root)
  expect_identical(row$planned_tasks, 8)
  expect_false(row$provider_outcome_unresolved)
  expect_true(is.na(row$run_id) && is.na(row$status))
})

test_that("a verified Batch audit reports failed jobs without probing current status", {
  run <- discovery_test_run(file.path(withr::local_tempdir(), "study-batch"))
  run$mode <- "batch_native"
  run$provider <- "gemini"
  run$batch <- list(study_jobs = 2L, manifest = file.path(run$store, "manifest.json"))
  observed <- function(seq, state, submission_id) {
    list(kind = "status", fact_seq = seq,
         record = list(state = state, submission_id = submission_id))
  }
  manifest <- list(files = list(list(name = "controls.jsonl"), list(name = "operations.jsonl")))
  combined <- FALSE
  scopes <- logical()
  local_mocked_bindings(
    saved_run_batch_bundle = function(run) "known-original",
    scoring_batch_status = function(...) stop("Unexpected status query."),
    verified_rubric_batch_schedule = function(run, backend, bundle_id, settled, scratch, schema,
                                               include_retries, read_records) {
      expect_identical(bundle_id, "known-original")
      expect_false(read_records)
      scopes <<- c(scopes, include_retries)
      if (combined && !include_retries) {
        stop(errorCondition("The audit differs from the requested retry scope.",
                            class = "rubricllm_backend_command_error", category = "validation"))
      }
      list(manifest = manifest, planned_tasks = 8L,
           cut_kind = if (include_retries) "combined" else "original")
    },
    read_audit_records = function(entry, run_dir, max_bytes) {
      if (identical(entry$name, "controls.jsonl")) {
        return(list(observed(2L, "running", "job-1"), observed(3L, "failed", "job-1"),
                    observed(4L, "failed", "job-1"), observed(1L, "cancelled", "job-2")))
      }
      list(list(intent = list(kind = "create"), receipt = list(outcome = "unresolved")))
    }
  )
  discover <- function() {
    saved_run_status_row(run, list(version = run$backend_version, roles = study_batch_backend_role),
                         root = dirname(run$store))
  }
  row <- discover()
  expect_identical(scopes, FALSE)
  expect_match(row$detail, "original jobs", fixed = TRUE)
  expect_match(row$detail, "1 failed and 1 cancelled jobs", fixed = TRUE)
  expect_true(row$provider_outcome_unresolved)
  expect_identical(row$planned_tasks, 8)
  expect_identical(row$status, NA_character_)
  expect_identical(row$run_id, NA_character_)
  expect_identical(row$verification, "unverifiable")
  combined <- TRUE
  scopes <- logical()
  row <- discover()
  expect_identical(scopes, c(FALSE, TRUE))
  expect_match(row$detail, "including follow-up jobs", fixed = TRUE)
  expect_match(row$detail, "1 failed and 1 cancelled jobs", fixed = TRUE)
})

test_that("an unbound legacy run is listed without selecting a backend candidate", {
  project <- withr::local_tempdir()
  run <- discovery_test_run(file.path(project, "unbound"), id = NULL)
  local_mocked_bindings(
    saved_run_backend = function(...) stop("Unexpected backend selection."),
    scoring_lifecycle_target = function(...) stop("Unexpected candidate lookup.")
  )
  result <- list_scoring_runs(project)
  expect_identical(result$verification, "unverifiable")
  expect_identical(result$status, NA_character_)
  expect_identical(result$run_id, NA_character_)
})

test_that("discovery leaves unreadable locations visible", {
  skip_on_os("windows")
  project <- withr::local_tempdir()
  run <- discovery_test_run(file.path(project, "unreadable"))
  withr::defer(Sys.chmod(run$store, mode = "0700"))
  Sys.chmod(run$store, mode = "0000")
  if (file.access(run$store, mode = 5L) == 0L) skip("The test process can read restricted directories.")
  result <- list_scoring_runs(project)
  expect_identical(result$location, run$store)
  expect_identical(result$verification, "unreadable")
  expect_identical(result$run_id, NA_character_)
})
test_that("a protected project is listed once with its retained release handle", {
  project <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  writeLines("retained older handle", file.path(project, "run-handle.json"))
  protected <- saved_run_row(project, "verified")
  protected$saved_original <- "original-local-id"
  local_mocked_bindings(
    scoring_project_rows = function(...) protected,
    saved_run_locator = function(...) stop("The protected original already owns this path.")
  )
  expect_identical(list_scoring_runs(project), protected)
})
