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
  run_cli(python, c(fixture, "create", root))
  case <- file.path(root, "openai-batch-responses-full")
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
  # The upstream fixture controls the synthetic transport for this setup.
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

  fixture_cli("batch", "status", "--refresh")
  fixture_cli("batch", "collect", "--max-result-rows", "1", expected = 3L)
  partial <- local_cli("results", "provenance")$data
  fixture_cli("batch", "resume", expected = 3L)
  fixture_cli("batch", "resume")
  final <- local_cli("results", "provenance")$data
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  invisible(processx::run(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, console, store, partial$manifest_path, final$manifest_path,
      partial$manifest$bundle_id, final$manifest$bundle_id, "reopen"),
    echo = TRUE, timeout = 120000
  ))
  source(args[[6L]], local = TRUE)
  check_study_ledger(console, python, fixture, root, args[[5L]], run_cli)
} else {
  stopifnot(length(args) == 7L, args[[7L]] == "reopen")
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
  unspecified <- tryCatch(scoring_batch_provenance(saved, args[[5L]]), error = identity)
  stopifnot(inherits(unspecified, "rubricllm_scoring_batch_unsupported"),
            grepl("saved_batch_audit_backend", conditionMessage(unspecified), fixed = TRUE))
  verified <- scoring_batch_provenance(saved, args[[5L]], backend = console)
  finished <- scoring_batch_provenance(store, args[[6L]], backend = rubricllm_backend(console))
  stopifnot(
    identical(partial$verification, "not_verified"), identical(verified$verification, "verified"),
    identical(finished$verification, "verified"),
    identical(verified$manifest$bundle_id, partial$manifest$bundle_id),
    identical(finished$manifest$bundle_id, final$manifest$bundle_id),
    identical(verified$manifest$cut[names(partial$manifest$cut)], partial$manifest$cut),
    identical(verified$members, partial$members), identical(verified$results, partial$results),
    identical(verified$provenance$run_status, "completed"),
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

  unknown <- tryCatch(scoring_batch_provenance(store, strrep("0", 64), console), error = identity)
  stopifnot(inherits(unknown, "rubricllm_backend_command_error"))
  entry <- Filter(function(file) file$name == "members.jsonl", partial$manifest$files)[[1L]]
  path <- file.path(dirname(saved$batch$manifest), entry$artifact$relative_path)
  bytes <- readBin(path, "raw", n = entry$artifact$byte_length)
  writeBin(c(bytes, as.raw(32)), path)
  rejected <- tryCatch(scoring_batch_provenance(store, partial$manifest$bundle_id, console),
                       error = identity, finally = writeBin(bytes, path))
  stopifnot(inherits(rejected, "rubricllm_backend_command_error"),
            identical(list.files(audit_dir), saved_cuts),
            identical(vapply(paths, fingerprint, ""), old_bytes))
  cat("Installed named verification preserved the original partial cut and rejected unknown and altered evidence.\n")
}
