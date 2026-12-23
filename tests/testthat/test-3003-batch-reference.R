test_that("a saved Batch reference keeps the complete original cut identity", {
  store <- withr::local_tempdir()
  seal <- strrep("a", 64L)
  proof <- strrep("b", 64L)
  run <- list(store = store, run_id = "001", provider = "anthropic", model = "claude-haiku-5-5",
              batch = list(manifest_sha256 = seal, create_proof_sha256 = proof))
  cut <- list(schema_version = 1L, run_id = run$run_id, provider = run$provider, model = run$model,
              store_sha256 = strrep("c", 64L), source_manifest_sha256 = seal,
              create_proof_sha256 = proof, bundle_id = strrep("d", 64L),
              audit_manifest_sha256 = strrep("e", 64L))
  expect_error(read_batch_result_reference(run), "bundle_id", class = "rubricllm_result_reference_error")
  save_batch_result_reference(run, cut)
  path <- batch_result_reference_path(run)
  before <- readBin(path, "raw", n = file.size(path))
  expect_identical(read_batch_result_reference(run), cut)
  save_batch_result_reference(run, cut)
  other <- cut
  other$bundle_id <- strrep("f", 64L)
  expect_error(save_batch_result_reference(run, other), "different settled Batch reference",
               class = "rubricllm_result_reference_error")
  expect_identical(readBin(path, "raw", n = file.size(path)), before)
  for (field in c("model", "create_proof_sha256", "source_manifest_sha256", "audit_manifest_sha256")) {
    altered <- cut
    altered[[field]] <- NULL
    writeLines(rubric_encode_json(altered), path)
    expect_error(read_batch_result_reference(run), class = "rubricllm_result_reference_error")
  }
})

test_that("named settled verification requires the full echoed reference", {
  seal <- strrep("a", 64L)
  proof <- strrep("b", 64L)
  run <- list(run_id = "001", provider = "openai", model = "gpt-6.1-terra",
              batch = list(manifest_sha256 = seal, create_proof_sha256 = proof))
  cut <- list(schema_version = 1L, run_id = run$run_id, provider = run$provider, model = run$model,
              store_sha256 = strrep("c", 64L), source_manifest_sha256 = seal,
              create_proof_sha256 = proof, bundle_id = strrep("d", 64L),
              audit_manifest_sha256 = strrep("e", 64L))
  seen <- NULL
  echo <- cut
  testthat::local_mocked_bindings(
    batch_call = function(action, run, backend, extra, ...) {
      expect_identical(action, "provenance")
      seen <<- extra
      list(status = "ok", data = list(settled_cut = echo))
    },
    batch_audit_manifest = function(...) NULL,
    .package = "rubricLLM"
  )
  expect_identical(verify_batch_audit(run, NULL, cut$bundle_id, cut)$data$settled_cut, cut)
  expect_identical(seen, c("--bundle-id", cut$bundle_id, "--settled-audit-sha256",
                          cut$audit_manifest_sha256))
  echo$store_sha256 <- strrep("f", 64L)
  expect_error(verify_batch_audit(run, NULL, cut$bundle_id, cut),
               class = "rubricllm_backend_protocol_error")
  verify_batch_audit(run, NULL, cut$bundle_id)
  expect_identical(seen, c("--bundle-id", cut$bundle_id))
})

test_that("the settled Batch protocol requires a reviewed pin", {
  testthat::local_mocked_bindings(
    read_backend_pin = function(role) NULL,
    run_backend_process = function(...) stop("Unexpected backend command"),
    .package = "rubricLLM"
  )
  expect_error(check_named_batch_audit_backend(NULL, 2L, NULL, batch_settled_backend_role),
               "No reviewed JudgmentLLM pin", class = "rubricllm_scoring_batch_unsupported")
})
