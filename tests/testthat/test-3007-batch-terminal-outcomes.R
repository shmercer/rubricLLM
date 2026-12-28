test_that("terminal diagnostics are joined to original attempts at the verified cut", {
  run <- list(run_id = "run-001", provider = "gemini")
  ids <- c("001", "007", "013", "021")
  attempts <- data.frame(
    run_id = run$run_id, request_uid = c("q1", "q2", "q3", "q1"), attempt_id = ids,
    member_key = vapply(1:4, function(i) strrep(as.character(i), 64L), ""),
    original_attempt = c(TRUE, TRUE, TRUE, FALSE),
    outcome = c("terminal_failure", "acceptance_unresolved", "terminal_failure", "successful"),
    retry_eligible = c(FALSE, NA, FALSE, FALSE), provider_code = "legacy",
    provider_message = NA_character_
  )
  cut <- list(run_id = run$run_id, source_manifest_sha256 = strrep("a", 64L),
              bundle_id = strrep("b", 64L), audit_manifest_sha256 = strrep("c", 64L))
  snapshot <- list(schema_version = 1L, source_manifest_sha256 = cut$source_manifest_sha256,
                   event_high_water_mark = 36L, result_high_water_mark = 5L,
                   fact_high_water_mark = 10L, operation_count = 1L, member_receipt_count = 3L)
  schedule <- list(cut = cut, audit = list(manifest = list(cut = snapshot)))
  row <- function(index, code, diagnostic = NULL, reason = NULL) {
    c(as.list(attempts[index, c("request_uid", "attempt_id", "member_key")]),
      list(schema_version = 1L, outcome = "provider_error", provider_code = code, provider_reason = reason,
           provider_message = NULL, judgmentllm_diagnostic = diagnostic))
  }
  records <- list(row(3L, NULL), row(1L, 13L, "INTERNAL (13)"))
  change_cut <- FALSE
  change_bytes <- FALSE
  change_path <- FALSE
  link_outside <- FALSE
  local_mocked_bindings(batch_call = function(action, run, backend, extra) {
    expect_identical(action, "terminal-outcomes")
    expect_identical(extra[1L:6L], c("--source-manifest-sha256", cut$source_manifest_sha256,
                                   "--bundle-id", cut$bundle_id,
                                   "--audit-manifest-sha256", cut$audit_manifest_sha256))
    expect_identical(extra[[7L]], "--destination")
    destination <- extra[[8L]]
    lines <- vapply(records, function(record) {
      as.character(jsonlite::toJSON(record, auto_unbox = TRUE, null = "null"))
    }, "")
    bytes <- if (length(lines)) charToRaw(paste0(paste(lines, collapse = "\n"), "\n")) else raw()
    sha256 <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    relative <- paste0("objects/", substr(sha256, 1L, 2L), "/", sha256)
    path <- file.path(destination, relative)
    dir.create(dirname(path), recursive = TRUE)
    if (link_outside) {
      outside <- tempfile(tmpdir = dirname(destination))
      writeBin(bytes, outside)
      expect_true(file.symlink(outside, path))
    } else {
      writeBin(if (change_bytes) c(bytes, charToRaw(" ")) else bytes, path)
    }
    data <- list(terminal_outcomes_version = 1L, provider = run$provider, bundle_id = cut$bundle_id,
                 audit_manifest_sha256 = cut$audit_manifest_sha256, cut = snapshot,
                 row_schema = "batch-terminal-outcome-v1", row_count = length(records),
                 file = list(schema_version = 1L, sha256 = sha256, relative_path = relative,
                             media_type = "application/x-ndjson", byte_length = length(bytes)))
    if (change_cut) data$cut$fact_high_water_mark <- 11L
    reported_path <- if (change_path) file.path(dirname(destination), relative) else path
    if (.Platform$OS.type == "windows") reported_path <- chartr("/", "\\", reported_path)
    response <- list(schema_version = 1L, command = "batch", status = "ok",
                     run_id = run$run_id, run_status = NULL, error = NULL,
                     artifacts = list(terminal_outcomes = reported_path), data = data)
    batch_response(list(status = 0L, stdout = rubric_encode_json(response)),
                   "batch terminal-outcomes", run)
  })

  scratch <- withr::local_tempdir()
  if (.Platform$OS.type == "windows") scratch <- chartr("/", "\\", scratch)
  read <- function(directory = scratch) {
    read_batch_terminal_outcomes(run, NULL, schedule, attempts, directory)
  }
  ledger <- read()
  expect_identical(ledger$outcome, attempts$outcome)
  expect_identical(ledger$retry_eligible, attempts$retry_eligible)
  expect_identical(ledger$attempt_id, ids)
  expect_identical(ledger$provider_code, c(13L, NA_integer_, NA_integer_, NA_integer_))
  expect_identical(ledger$judgmentllm_diagnostic, c("INTERNAL (13)", NA, NA, NA))
  expect_identical(ledger$terminal_outcome, c("provider_error", NA, "provider_error", NA))
  expect_identical(ledger$provider_message, attempts$provider_message)

  alias <- file.path(withr::local_tempdir(), "scratch-link")
  if (isTRUE(suppressWarnings(file.symlink(scratch, alias)))) {
    withr::defer(fs::link_delete(alias))
    expect_identical(read(alias), ledger)
    link_outside <- TRUE
    expect_error(read(alias), "must resolve inside the audit run directory")
    link_outside <- FALSE
  }
  change_path <- TRUE
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  change_path <- FALSE
  change_cut <- TRUE
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  change_cut <- FALSE
  change_bytes <- TRUE
  expect_error(read(), "published byte length or SHA-256")
  change_bytes <- FALSE
  records <- list(row(4L, 14L))
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  records <- rep(list(row(1L, 13L)), 2L)
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  records <- list(row(1L, "13"))
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  records <- list(row(1L, 13L))
  records[[1L]]$schema_version <- 2L
  expect_error(read(), class = "rubricllm_backend_protocol_error")
  records <- list()
  expect_identical(read()$provider_code, rep(NA_integer_, 4L))

  run$provider <- "anthropic"
  records <- list(row(1L, "api_error", reason = "errored"))
  expect_identical(read()$provider_code, c("api_error", NA, NA, NA))
  expect_identical(read()$provider_reason, c("errored", NA, NA, NA))
})
