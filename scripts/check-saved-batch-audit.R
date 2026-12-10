# The existing installed-backend launcher supplies a clean, socket-isolated
# environment and the synthetic fixture helper from the exact backend source.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 6L) {
  console <- args[[1L]]
  python <- args[[2L]]
  fixture <- args[[3L]]
  root <- args[[4L]]
  run_cli <- function(command, arguments, expected = 0L, env = character()) {
    reply <- processx::run(command, arguments, error_on_status = FALSE, timeout = 60000,
                           env = c("current", env))
    if (reply$status != expected) stop(reply$stdout, reply$stderr, call. = FALSE)
    if (nzchar(reply$stdout)) jsonlite::parse_json(reply$stdout)
  }
  fixture_cuts <- function(directory, failure = FALSE) {
    run_cli(python, c(fixture, "create", directory))
    case <- file.path(directory, "openai-batch-responses-full")
    store <- file.path(case, "store")
    selection <- c("--run", "001", "--store", store, "--json")
    local_cli <- function(...) run_cli(console, c(..., selection))
    fixture_cli <- function(..., expected = 0L) {
      run_cli(python, c(fixture, "cli", case, console, ..., selection), expected)
    }
    local_cli("batch", "prepare", "--config", file.path(case, "config.json"))
    run_cli(python, c(fixture, "configure", case))
    submitted <- fixture_cli("batch", "submit")

    # Capture the R receipt from the public submission and provenance reports.
    receipt <- local_cli("results", "provenance")$data
    submitted_audit <- read_rubric_audit(receipt$manifest_path)
    job <- submitted_audit$jobs[[1L]]
    manifest_path <- submitted$artifacts$manifest
    run <- list(
      schema_version = 1L, store = store, backend_version = "0.1.0a3",
      provider = "openai", endpoint = "responses", model = "gpt-6-luna",
      mode = "batch_native", run_id = submitted$run_id, run_status = submitted$run_status,
      outcome = "submitted", exit_status = 0L, category = NULL, retryable = NULL, counts = NULL,
      batch = list(manifest = manifest_path, manifest_sha256 = digest::digest(manifest_path,
                       algo = "sha256", file = TRUE), summary = submitted$data$batch,
                   accepted_jobs = list(list(shard_id = job$preparation$shard_id,
                                             submission_id = job$submission_id,
                                             remote_id = job$remote_id)))
    )
    jsonlite::write_json(run, file.path(store, "run-handle.json"), auto_unbox = TRUE, null = "null")

    if (failure) {
      # Change only the pinned fixture service's files, before source binding.
      run_cli(python, c("-c", r"(
import json, runpy, sys
from pathlib import Path
service = runpy.run_path(sys.argv[1])["Service"](Path(sys.argv[2]) / "service.sqlite")
data, _ = service.file("file-output_1")
success, failure = map(json.loads, data.splitlines())
success["response"]["body"]["usage"]["input_tokens_details"]["cached_tokens"] = 0
failure.update(response=None, error={"code": "batch_expired", "message": "Synthetic expiry"})
output = (json.dumps(success) + "\n").encode()
error = (json.dumps(failure) + "\n").encode() * 2
service.file("file-output_1", body=output, declared=len(output))
service.file("file-error_1", body=error, declared=len(error))
)", fixture, case))
    }

    fixture_cli("batch", "status", "--refresh")
    fixture_cli("batch", "collect", "--max-result-rows", "1", expected = 3L)
    partial <- local_cli("results", "provenance")$data
    fixture_cli("batch", "resume", expected = if (failure) 0L else 3L)
    if (!failure) fixture_cli("batch", "resume")
    final <- local_cli("results", "provenance")$data
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
    invisible(processx::run(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", script, console, store, partial$manifest_path, final$manifest_path,
        partial$manifest$bundle_id, final$manifest$bundle_id, if (failure) "failure" else "reopen"),
      echo = TRUE, timeout = 120000
    ))
  }
  fixture_cuts(root)
  failure_dir <- file.path(root, "failure")
  dir.create(failure_dir)
  fixture_cuts(failure_dir, failure = TRUE)
  source(args[[6L]], local = TRUE)
  check_study_ledger(console, python, fixture, root, args[[5L]], run_cli)
} else {
  stopifnot(length(args) == 7L, args[[7L]] %in% c("reopen", "failure"))
  failure <- args[[7L]] == "failure"
  console <- args[[1L]]
  store <- args[[2L]]
  receipt_path <- file.path(store, "run-handle.json")
  fingerprint <- function(path) digest::digest(path, algo = "sha256", file = TRUE)
  paths <- c(receipt_path, args[3:4])
  old_bytes <- vapply(paths, fingerprint, "")
  saved <- read_scoring_run(store)
  partial <- read_rubric_audit(args[[3L]])
  final <- read_rubric_audit(args[[4L]])
  audit_dir <- dirname(args[[3L]])
  saved_cuts <- list.files(audit_dir)
  options(rubricllm.backend = console)
  other_console <- Sys.getenv("RUBRICLLM_TEST_OTHER_AUDIT_CONSOLE")
  if (nzchar(other_console)) {
    stopifnot(identical(rubricllm_backend(other_console)$version, rubricllm_backend()$version))
    Sys.setenv(RUBRICLLM_BACKEND = console)
    options(rubricllm.backend = other_console)
    incompatible <- tryCatch(scoring_batch_usage(saved, args[[5L]]), error = identity)
    stopifnot(inherits(incompatible, "rubricllm_scoring_batch_unsupported"),
              grepl("named_batch_audit_backend", conditionMessage(incompatible), fixed = TRUE))
    # An explicit selection takes precedence over the incompatible option.
  }
  finished <- scoring_batch_provenance(store, args[[6L]], backend = rubricllm_backend(console))
  options(rubricllm.backend = console)
  verified <- scoring_batch_provenance(saved, args[[5L]])
  stopifnot(
    identical(partial$verification, "not_verified"), identical(verified$verification, "verified"),
    identical(finished$verification, "verified"),
    identical(verified$manifest$bundle_id, partial$manifest$bundle_id),
    identical(finished$manifest$bundle_id, final$manifest$bundle_id),
    identical(verified$manifest$cut[names(partial$manifest$cut)], partial$manifest$cut),
    identical(verified$members, partial$members), identical(verified$results, partial$results),
    identical(verified$provenance$run_status, if (failure) "partial" else "completed"),
    identical(verified$manifest$run_id, "001"), nrow(verified$results) == 2L,
    identical(verified$results$item_id, rep("002", 2)),
    identical(verified$results$trait_id, c("01", "02")), nrow(finished$results) == 4L,
    identical(verified$jobs[[1L]]$submission_id, saved$batch$accepted_jobs[[1L]]$submission_id),
    identical(verified$jobs[[1L]]$remote_id, saved$batch$accepted_jobs[[1L]]$remote_id)
  )
  missing <- Filter(function(member) is.null(member$evidence), verified$members)
  reported <- Filter(function(member) !is.null(member$evidence), verified$members)
  stopifnot(length(missing) == 1L, length(missing[[1L]]$result_ids) == 0L,
            length(reported) == 1L, identical(reported[[1L]]$evidence$disposition, "exact"),
            length(reported[[1L]]$result_ids) == 2L,
            identical(vapply(paths, fingerprint, ""), old_bytes))

  partial_usage <- scoring_batch_usage(saved, args[[5L]])
  final_usage <- scoring_batch_usage(store, args[[6L]])
  stopifnot(identical(partial_usage, scoring_batch_usage(saved, args[[5L]], backend = console)))
  stopifnot(
    nrow(partial_usage) == 2L, nrow(final_usage) == 2L,
    identical(partial_usage$attempt_id, final_usage$attempt_id),
    length(unique(final_usage$attempt_id)) == 2L,
    identical(partial_usage$run_id, rep(saved$run_id, 2L)),
    identical(partial_usage$bundle_id, rep(args[[5L]], 2L)),
    identical(final_usage$bundle_id, rep(args[[6L]], 2L)),
    identical(final_usage$source_manifest_sha256, rep(saved$batch$manifest_sha256, 2L)),
    identical(final_usage$submission_id, rep(saved$batch$accepted_jobs[[1L]]$submission_id, 2L)),
    identical(partial_usage$member_state, c("pending", "response")),
    identical(partial_usage$n_results, c(0L, 2L)),
    identical(partial_usage$total_tokens, c(NA_real_, 30)),
    identical(final_usage$n_results, c(2L, 2L)),
    identical(final_usage$member_state, c(if (failure) "provider_error" else "response", "response")),
    identical(final_usage$total_tokens, c(if (failure) NA_real_ else 30, 30)),
    identical(final_usage$cache_read_tokens, if (failure) c(NA_real_, 0) else c(3, 3)),
    all(is.na(final_usage$reported_cost_amount)),
    all(is.na(final_usage$parent_receipt_sha256)),
    identical(vapply(paths, fingerprint, ""), old_bytes)
  )
  if (failure) {
    stopifnot(sum(finished$results$status == "errored") == 2L,
              verified$manifest$cut$member_receipt_count == 1L,
              finished$manifest$cut$member_receipt_count == 2L)
  }

  # A file-only copy of the historical partial cut has no registry entry.
  unregistered <- partial$manifest
  unregistered$bundle_id <- strrep("0", 64)
  unregistered_path <- file.path(audit_dir, paste0(unregistered$bundle_id, ".json"))
  jsonlite::write_json(unregistered, unregistered_path, auto_unbox = TRUE, null = "null")
  detached <- read_rubric_audit(unregistered_path)
  unregistered_bytes <- fingerprint(unregistered_path)
  unknown <- tryCatch(scoring_batch_usage(store, unregistered$bundle_id), error = identity)
  stopifnot(identical(detached$verification, "not_verified"),
            identical(detached$results, partial$results),
            inherits(unknown, "rubricllm_backend_command_error"),
            identical(fingerprint(unregistered_path), unregistered_bytes))
  unlink(unregistered_path)
  entry <- Filter(function(file) file$name == "members.jsonl", partial$manifest$files)[[1L]]
  path <- file.path(dirname(saved$batch$manifest), entry$artifact$relative_path)
  bytes <- readBin(path, "raw", n = entry$artifact$byte_length)
  writeBin(c(bytes, bytes), path)
  rejected <- tryCatch(scoring_batch_usage(store, partial$manifest$bundle_id, console),
                       error = identity, finally = writeBin(bytes, path))
  stopifnot(inherits(rejected, "rubricllm_backend_command_error"),
            identical(list.files(audit_dir), saved_cuts),
            identical(vapply(paths, fingerprint, ""), old_bytes))
  cat("Installed Batch usage reconciled partial and final cuts and rejected an unregistered cut and duplicated companion.\n")
}
