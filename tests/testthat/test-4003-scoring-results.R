test_that("an older unbound handle gives a preparation-proof diagnostic", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- scoring_run(list(
    schema_version = 1L, store = store, backend_version = "0.1.0a3",
    provider = "openai", endpoint = "decisions", model = "offline", mode = "live",
    run_id = "007", run_status = NULL, outcome = "unknown", exit_status = NULL,
    category = NULL, retryable = NULL, counts = NULL
  ))
  write_live_handle(run, file.path(store, "run-handle.json"))
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend call"))
  expect_error(publish_scoring_results(store), "saved preparation proof",
               class = "rubricllm_run_identity_error")
  expect_error(scoring_results(run, strrep("1", 64)), "saved preparation proof",
               class = "rubricllm_run_identity_error")
  expect_error(scoring_results(run, NULL), "digest from publish_scoring_results")
})

test_that("a same-version unsupported payload is refused before handoff", {
  skip_if_not(identical(unname(Sys.info()[["sysname"]]), "Linux"))
  run <- list(schema_version = 2L, source_manifest_sha256 = strrep("1", 64),
              provider = "openai", endpoint = "decisions", mode = "bulk_live", run_id = "007")
  local_mocked_bindings(
    scoring_saved_handle = identity,
    scoring_run_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(args, c("installed-identity", "--json"))
      expect_identical(unname(env["PYTHONDONTWRITEBYTECODE"]), "1")
      expect_false("OPENAI_API_KEY" %in% names(env))
      list(status = 0L, stdout = paste0(
        '{"schema_version":1,"command":"installed-identity","status":"ok",',
        '"run_id":null,"run_status":null,"artifacts":{},"error":null,',
        '"data":{"installed_identity_version":1,"package_version":"0.1.0a3",',
        '"package_payload_sha256":"', strrep("2", 64), '"}}'
      ))
    }
  )
  expect_error(scoring_results(run, strrep("1", 64)), "does not match the reviewed",
               class = "rubricllm_backend_command_error")
})

test_that("reopen refuses a substituted pin and changed committed bytes", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  original <- strrep("1", 64)
  substituted <- strrep("2", 64)
  run <- list(run_id = "007", store = store)
  local_mocked_bindings(run_backend_process = function(executable, args, env, ...) {
    expect_identical(args, c("results", "open-decisions", "--run", "007", "--store", store,
                             "--handoff-sha256", original, "--json"))
    list(status = 0L, stdout = rubric_encode_json(list(
      schema_version = 1L, status = "ok", command = "results open-decisions",
      run_id = "007", run_status = NULL, error = NULL,
      data = list(handoff_version = 1L, handoff_sha256 = substituted),
      artifacts = list(handoff = file.path(store, "cut", decisions_object_path(substituted)))
    )))
  })
  expect_error(decisions_results_call("open-decisions", run, list(executable = "fixture"),
                                      original), class = "rubricllm_backend_protocol_error")

  path <- file.path(store, "receipt.json")
  writeLines('{"handoff_version":1}', path, useBytes = TRUE)
  digest <- digest::digest(path, algo = "sha256", file = TRUE)
  expect_identical(read_decisions_metadata(path, digest, 64L)$handoff_version, 1L)
  expect_error(read_decisions_metadata(path, digest, 4L), "byte commitment")
  writeLines('{"handoff_version":2}', path, useBytes = TRUE)
  expect_error(read_decisions_metadata(path, digest, 64L), "bytes differ",
               class = "rubricllm_decisions_cut_invalid")
})

test_that("reopen binds the saved preparation identity to the sealed manifest", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  directory <- file.path(store, "retained-cut")
  dir.create(directory)
  manifest <- file.path(directory, "manifest.json")
  writeLines('{"preparation_identity":"original-preparation"}', manifest)
  seal <- digest::digest(manifest, algo = "sha256", file = TRUE)
  receipt_file <- tempfile(tmpdir = directory)
  writeLines(rubric_encode_json(list(
    handoff_version = 1L, run_id = "007", source_manifest_sha256 = seal,
    store_identity = "publication-identity", bundle_id = strrep("1", 64),
    provenance_manifest = NULL, result_high_water_mark = 1L, result_rows = 1L,
    results = NULL
  )), receipt_file)
  pin <- digest::digest(receipt_file, algo = "sha256", file = TRUE)
  handoff <- file.path(directory, decisions_object_path(pin))
  dir.create(dirname(handoff), recursive = TRUE)
  file.rename(receipt_file, handoff)

  save_fixture <- function(preparation_identity) {
    run <- scoring_run(list(
      schema_version = 2L, store = store, backend_version = "0.1.0a3",
      provider = "openai", endpoint = "decisions", model = "offline", mode = "live",
      run_id = "007", run_status = NULL, outcome = "unknown", exit_status = NULL,
      category = NULL, retryable = NULL, counts = NULL,
      preparation_identity = preparation_identity
    ))
    write_live_handle(run, file.path(store, "run-handle.json"))
    proof <- grouped_decisions_proof_address(run)
    proof$source_manifest_sha256 <- seal
    writeLines(rubric_encode_json(proof), grouped_decisions_proof_path(run))
  }
  calls <- 0L
  result_reads <- 0L
  local_mocked_bindings(
    decisions_results_backend = function(run, backend) list(executable = "fixture"),
    run_backend_process = function(executable, args, env, ...) {
      calls <<- calls + 1L
      expect_identical(args, c("results", "open-decisions", "--run", "007", "--store", store,
                               "--handoff-sha256", pin, "--json"))
      expect_false(any(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY") %in% names(env)))
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, status = "ok", command = "results open-decisions",
        run_id = "007", run_status = NULL, error = NULL,
        data = list(handoff_version = 1L, handoff_sha256 = pin),
        artifacts = list(handoff = handoff)
      )))
    },
    read_decisions_results = function(cut, receipt, run) {
      result_reads <<- result_reads + 1L
      receipt$bundle_id
    }
  )

  save_fixture("original-preparation")
  expect_identical(scoring_results(store, pin), strrep("1", 64))

  save_fixture("different-preparation")
  files <- list.files(store, recursive = TRUE, full.names = TRUE)
  snapshot <- file.info(files)[c("size", "mtime", "ctime")]
  expect_error(scoring_results(store, pin), "Saved preparation identity",
               class = "rubricllm_decisions_cut_invalid")
  expect_identical(list.files(store, recursive = TRUE, full.names = TRUE), files)
  expect_identical(file.info(files)[names(snapshot)], snapshot)
  expect_identical(calls, 2L)
  expect_identical(result_reads, 1L)
})

test_that("one exact reference is saved and explicit historical selection stays separate", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(store = store, run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  pinned <- strrep("b", 64)
  history <- strrep("c", 64)
  calls <- character()
  verified <- character()
  available <- TRUE
  local_mocked_bindings(
    decisions_results_handle = function(...) run,
    decisions_results_backend = function(...) list(executable = "fixture"),
    prove_grouped_decisions = function(run, backend, inspect) expect_true(inspect),
    sync_grouped_receipts = function(run, files) {
      expect_identical(files, "rubricllm-result-reference.json")
    },
    decisions_results_call = function(operation, run, backend, digest = NULL) {
      calls <<- c(calls, operation)
      if (identical(digest, pinned) && !available) {
        stop(errorCondition("Saved cut is unavailable.", class = "rubricllm_backend_command_error"))
      }
      list(digest = if (is.null(digest)) pinned else digest)
    },
    read_decisions_handoff = function(cut, run) cut$digest,
    verify_decisions_result_source = function(cut, receipt, run) verified <<- c(verified, receipt),
    read_decisions_results = function(cut, receipt, run) receipt
  )
  path <- decisions_result_reference_path(run)
  expect_error(scoring_results(store), "No saved", class = "rubricllm_result_reference_error")
  expect_length(calls, 0L)
  expect_identical(publish_scoring_results(store), pinned)
  expect_false(file.exists(path))
  expect_length(verified, 0L)
  expect_identical(publish_scoring_results(store, save_reference = TRUE), pinned)
  before <- readLines(path)
  expect_identical(verified, pinned)
  expect_identical(publish_scoring_results(store, save_reference = TRUE), pinned)
  expect_identical(scoring_results(store), pinned)
  expect_identical(scoring_results(store, history), history)
  expect_identical(calls, c(rep("publish-decisions", 2L), rep("open-decisions", 3L)))
  expect_error(save_decisions_result_reference(run, history), "different Decisions cut",
               class = "rubricllm_result_reference_error")
  expect_identical(readLines(path), before)
  expect_length(list.files(store, all.files = TRUE, no.. = TRUE), 1L)

  available <- FALSE
  expect_error(scoring_results(store), "unavailable", class = "rubricllm_backend_command_error")
  expect_identical(scoring_results(store, history), history)
  expect_identical(tail(calls, 2L), rep("open-decisions", 2L))
  expect_identical(readLines(path), before)
})

test_that("stale and ambiguous references fail before backend selection", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(store = store, run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  local_mocked_bindings(
    decisions_results_handle = function(...) run,
    decisions_results_backend = function(...) stop("Unexpected backend lookup")
  )
  path <- decisions_result_reference_path(run)
  document <- c(decisions_result_reference_identity(run), list(handoff_sha256 = strrep("b", 64)))
  stale <- document
  stale$preparation_identity <- "another-preparation"
  writeLines(rubric_encode_json(stale), path)
  expect_error(scoring_results(store), "disagrees with the original preparation",
               class = "rubricllm_result_reference_error")
  expect_error(publish_scoring_results(store, save_reference = TRUE), "original preparation",
               class = "rubricllm_result_reference_error")
  ambiguous <- c(document, list(handoff_sha256 = strrep("c", 64)))
  writeLines(rubric_encode_json(ambiguous), path)
  expect_error(scoring_results(store), "one valid cut", class = "rubricllm_result_reference_error")
  writeLines(strrep("a", 16L * 1024L + 1L), path)
  expect_error(scoring_results(store), "one valid cut", class = "rubricllm_result_reference_error")
})
