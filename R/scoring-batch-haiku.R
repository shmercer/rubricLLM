batch_ordinary_haiku <- function(run) {
  identical(run$provider, "anthropic") && identical(run$endpoint, "messages") &&
    identical(run$model, "claude-haiku-5-5")
}

check_haiku_batch_scope <- function(run) {
  path <- run$batch$manifest
  invalid <- function() batch_protocol_error("Batch manifest", run)
  if (!isTRUE(file.size(path) <= scoring_handle_max_bytes)) invalid()
  manifest <- tryCatch(jsonlite::read_json(path), error = function(e) invalid())
  execution <- manifest[["execution"]]
  settings <- manifest[["generation"]][["settings"]]
  if (!identical(manifest[["schema_version"]], 14L) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["task_kind"]], "rubric") ||
      length(manifest[["traits"]]) != 1L ||
      !identical(manifest[["batch_member_count"]], 1L) ||
      !identical(manifest[["batch_shard_count"]], 1L) ||
      !identical(execution[["grouping"]], "independent") ||
      !identical(execution[["explanations"]], FALSE) ||
      !identical(execution[["cache_policy"]], "off") ||
      !is.null(settings[["reasoning"]]) ||
      !result_count(settings[["max_output_tokens"]]) ||
      settings[["max_output_tokens"]] < 1L || settings[["max_output_tokens"]] > 2048L) {
    batch_unsupported(paste("Haiku Batch requires one response and one independent score-only criterion with",
                            "cache off, omitted reasoning and an explicit cap up to 2,048 tokens."), run)
  }
  # JudgmentLLM verifies the original native schema and prepared request before dispatch.
}

haiku_create_receipt <- function(receipt) {
  fields <- c("schema_version", "instance_id", "intent_sha256", "outcome",
              "remote_id", "fence", "created_at", "expires_at")
  result_has_fields(receipt, fields) && identical(receipt$schema_version, 1L) &&
    identical(receipt$outcome, "accepted") && is.null(receipt$fence) &&
    result_sha256(receipt$instance_id) && result_sha256(receipt$intent_sha256) &&
    live_run_identity(receipt$remote_id, NULL) && !is.null(receipt$remote_id) &&
    all(vapply(receipt[c("created_at", "expires_at")], function(value) {
      result_string(value) && nzchar(value)
    }, logical(1)))
}

check_haiku_audit_receipt <- function(run, jobs, operations, invalid) {
  receipt <- run$batch$create_receipt
  if (length(jobs) != 1L || length(operations) != 1L) invalid()
  job <- jobs[[1L]]
  operation <- operations[[1L]]
  intent <- operation[["intent"]]
  observed <- operation[["receipt"]]
  if (!identical(job$submission_id, receipt$instance_id) ||
      !identical(job$remote_id, receipt$remote_id) ||
      !identical(intent[["kind"]], "create") ||
      !identical(intent[["instance_id"]], receipt$instance_id) ||
      !identical(intent[["run_id"]], run$run_id) ||
      !identical(intent[["shard_id"]], job$shard_id) ||
      !identical(intent[["manifest_sha256"]], run$batch$manifest_sha256) ||
      !haiku_create_receipt(observed) || !identical(observed[names(receipt)], receipt)) invalid()
}

haiku_batch_audit <- function(run, backend, bundle_id = NULL) {
  if (is.null(bundle_id)) {
    published <- batch_call("provenance", run, backend)
    if (published$status == "error") batch_command_error(published, run)
    bundle_id <- batch_audit_manifest(published, run)$bundle_id
  }
  verified <- verify_batch_audit(run, backend, bundle_id)
  invalid <- function() batch_protocol_error("results provenance", run, attr(verified, "exit_status"))
  manifest <- verified$data$manifest
  rows <- batch_audit_records(manifest, "jobs.jsonl", run, invalid)
  jobs <- batch_audit_job_ids(rows, run, invalid)
  operations <- batch_audit_records(manifest, "operations.jsonl", run, invalid)
  check_haiku_audit_receipt(run, jobs, operations, invalid)
  if (length(rows) != 1L ||
      (!is.null(run$batch$accepted_jobs) && !identical(run$batch$accepted_jobs, jobs))) invalid()
  list(bundle_id = bundle_id, jobs = jobs)
}

bind_haiku_batch_jobs <- function(run, backend) {
  audit <- haiku_batch_audit(run, backend)
  run$batch$accepted_jobs <- audit$jobs
  run$batch$accepted_bundle_id <- audit$bundle_id
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  run
}
