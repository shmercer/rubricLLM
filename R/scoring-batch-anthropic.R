batch_ordinary_haiku <- function(run) {
  identical(run$provider, "anthropic") && identical(run$endpoint, "messages") &&
    identical(run$model, "claude-haiku-5-5")
}

batch_ordinary_sonnet <- function(run) {
  identical(run$provider, "anthropic") && identical(run$endpoint, "messages") &&
    identical(run$model, "claude-sonnet-5-5")
}

batch_ordinary_anthropic <- function(run) batch_ordinary_haiku(run) || batch_ordinary_sonnet(run)

check_anthropic_batch_scope <- function(run) {
  path <- run$batch$manifest
  invalid <- function() batch_protocol_error("Batch manifest", run)
  if (!isTRUE(file.size(path) <= scoring_handle_max_bytes)) invalid()
  manifest <- tryCatch(jsonlite::read_json(path), error = function(e) invalid())
  execution <- manifest[["execution"]]
  generation <- manifest[["generation"]]
  settings <- generation[["settings"]]
  cap <- settings[["max_output_tokens"]]
  if (!identical(manifest[["schema_version"]], 14L) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["task_kind"]], "rubric") ||
      !identical(generation[["provider"]], run$provider) ||
      !identical(generation[["endpoint"]], run$endpoint) ||
      !identical(generation[["model"]], run$model) ||
      !identical(execution[["mode"]], run$mode) ||
      !identical(manifest[["batch_shard_count"]], 1L) ||
      !identical(execution[["cache_policy"]], "off") ||
      !result_count(cap) || cap < 1L) {
    batch_unsupported("Ordinary Anthropic Batch requires one cache-off V14 rubric shard with an explicit output cap.", run)
  }
  if (batch_ordinary_sonnet(run)) {
    members <- manifest[["batch_member_count"]]
    if (!result_count(members) || members < 1L || members > 128L || cap > 8192L) {
      batch_unsupported("Sonnet Batch allows up to 128 members and an explicit cap up to 8,192 tokens.", run)
    }
  } else if (length(manifest[["traits"]]) != 1L ||
      !identical(manifest[["batch_member_count"]], 1L) ||
      !identical(execution[["grouping"]], "independent") ||
      !identical(execution[["explanations"]], FALSE) ||
      !is.null(settings[["reasoning"]]) || cap > 2048L) {
    batch_unsupported(paste("Haiku Batch requires one response and one independent score-only criterion with",
                            "cache off, omitted reasoning and an explicit cap up to 2,048 tokens."), run)
  }
  # JudgmentLLM verifies the original native schema and prepared request before dispatch.
}

anthropic_create_receipt <- function(receipt) {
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

check_anthropic_audit_receipt <- function(run, jobs, operations, invalid) {
  if (length(jobs) != 1L || length(operations) != 1L) invalid()
  job <- jobs[[1L]]
  operation <- operations[[1L]]
  intent <- operation[["intent"]]
  observed <- operation[["receipt"]]
  original <- run$batch$create_receipt
  if (!anthropic_create_receipt(observed) ||
      (!is.null(original) && !identical(observed[names(original)], original)) ||
      !identical(job$submission_id, observed$instance_id) ||
      !identical(job$remote_id, observed$remote_id) ||
      !identical(intent[["kind"]], "create") ||
      !identical(intent[["instance_id"]], observed$instance_id) ||
      !identical(intent[["run_id"]], run$run_id) ||
      !identical(intent[["shard_id"]], job$shard_id) ||
      !identical(intent[["manifest_sha256"]], run$batch$manifest_sha256)) invalid()
  original %||% observed
}

haiku_batch_audit_backend <- function(run, backend) {
  required <- function() {
    batch_unsupported(paste0(
      "Use the reviewed `ordinary_haiku_batch_backend` console for Haiku Batch recovery. ",
      "Its `results provenance --help` must list `--bundle-id`."
    ), run)
  }
  if (is.null(backend)) required()
  backend <- scoring_run_backend(run, backend)
  help <- run_backend_process(
    backend$executable, c("results", "provenance", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "120"), timeout = 5
  )
  if (!identical(help$status, 0L) || !grepl("--bundle-id", help$stdout, fixed = TRUE)) required()
  backend
}

haiku_batch_audit <- function(run, backend, bundle_id = NULL, recovering = FALSE) {
  if (is.null(bundle_id)) {
    published <- batch_call("provenance", run, backend)
    if (published$status == "error") batch_command_error(published, run)
    bundle_id <- batch_audit_manifest(published, run)$bundle_id
  }
  backend <- haiku_batch_audit_backend(run, backend)
  verified <- verify_batch_audit(run, backend, bundle_id)
  invalid <- function() batch_protocol_error("results provenance", run, attr(verified, "exit_status"))
  manifest <- verified$data$manifest
  rows <- batch_audit_records(manifest, "jobs.jsonl", run, invalid)
  jobs <- batch_audit_job_ids(rows, run, invalid)
  operations <- batch_audit_records(manifest, "operations.jsonl", run, invalid)
  receipt <- check_anthropic_audit_receipt(run, jobs, operations, invalid)
  recorded <- run$batch$accepted_jobs
  # A submit error can save an empty snapshot before acceptance is projected.
  unbound <- recovering && identical(recorded, list()) &&
    is.null(run$batch$create_receipt) && is.null(run$batch$accepted_bundle_id)
  if (length(rows) != 1L ||
      (!is.null(recorded) && !unbound && !identical(recorded, jobs))) invalid()
  list(bundle_id = bundle_id, jobs = jobs, receipt = receipt)
}

bind_haiku_batch_jobs <- function(run, backend, recovered = NULL) {
  audit <- haiku_batch_audit(run, backend, recovering = !is.null(recovered))
  run$batch$accepted_jobs <- audit$jobs
  run$batch$accepted_bundle_id <- audit$bundle_id
  if (!is.null(recovered)) {
    run$batch$summary <- recovered$data$batch
    run$batch$create_receipt <- audit$receipt
    return(save_batch_handle(run, recovered, "submitted"))
  }
  write_live_handle(run, file.path(run$store, "run-handle.json"))
  run
}

recover_haiku_batch_acknowledgment <- function(run, backend, api_key, bounds) {
  unavailable <- function() {
    stop(errorCondition("Haiku collection requires a verified original acceptance. Inspect the original store with scoring_status().",
                        class = "rubricllm_run_identity_error", run = run))
  }
  check_seal <- function(status) {
    if (!identical(status$data$source_manifest_sha256, run$batch$manifest_sha256)) {
      batch_protocol_error("batch status", run, attr(status, "exit_status"))
    }
  }
  if (!dir.exists(batch_submit_claim(run))) unavailable()
  status <- scoring_batch_status(run, backend, checked = TRUE)
  check_seal(status)
  batch <- status$data$batch
  if (batch$accepted_jobs == 0L && batch$unresolved_operations == 1L) {
    # Ordinary refresh can project committed acceptance and retrieve that job.
    # With no committed acknowledgment it exits partial before provider I/O.
    status <- batch_call("haiku_refresh", run, backend, bounds, api_key = api_key,
                         env = backend_credential_env("anthropic", api_key), timeout = 60)
    if (status$status == "error") batch_command_error(status, run)
    check_seal(status)
    batch <- status$data$batch
  }
  if (batch$jobs != 1L || batch$accepted_jobs != 1L ||
      batch$unresolved_operations != 0L || batch$conflicts != 0L) unavailable()
  bind_haiku_batch_jobs(run, backend, recovered = status)
}

# The proof is issued offline by the same pinned console that owns collection.
sonnet_batch_create_proof <- function(run, backend) {
  response <- batch_call("create-proof", run, backend,
                         c("--manifest-sha256", run$batch$manifest_sha256))
  if (response$status == "error") batch_command_error(response, run)
  invalid <- function() batch_protocol_error("batch create-proof", run, attr(response, "exit_status"))
  mismatch <- function() {
    stop(errorCondition(paste("Sonnet Batch collection requires the verified original create receipt",
                              "and job identities. Inspect the original store with scoring_status()."),
                        class = "rubricllm_run_identity_error", run = run))
  }
  proof <- response$data
  fields <- c("proof_version", "source_manifest_sha256", "state", "acceptance", "create_proof_sha256")
  if (!identical(response$run_id, run$run_id) || !result_has_fields(proof, fields) ||
      !identical(proof$proof_version, 1L) ||
      !result_sha256(proof$source_manifest_sha256) ||
      !credential_choice(proof$state, c("accepted", "unresolved", "mismatch"))) invalid()
  if (proof$state != "accepted") {
    if (!is.null(proof$acceptance) || !is.null(proof$create_proof_sha256)) invalid()
    mismatch()
  }

  accepted <- proof$acceptance
  fields <- c("schema_version", "run_id", "source_manifest_sha256", "shard_id",
              "submission_id", "create_receipt")
  if (!result_has_fields(accepted, fields) || !identical(accepted$schema_version, 1L) ||
      !identical(proof$source_manifest_sha256, run$batch$manifest_sha256) ||
      !identical(accepted$source_manifest_sha256, run$batch$manifest_sha256) ||
      !identical(accepted$run_id, run$run_id) ||
      !result_sha256(proof$create_proof_sha256) ||
      !anthropic_create_receipt(accepted$create_receipt) ||
      !identical(accepted$submission_id, accepted$create_receipt$instance_id)) invalid()

  receipt <- accepted$create_receipt
  jobs <- list(list(shard_id = accepted$shard_id, submission_id = accepted$submission_id,
                    remote_id = receipt$remote_id))
  if (!batch_job_identities(jobs)) invalid()
  saved <- run$batch$create_receipt
  if ((!is.null(saved) && !identical(receipt[names(saved)], saved)) ||
      (length(run$batch$accepted_jobs) && !identical(jobs, run$batch$accepted_jobs))) mismatch()
  list(receipt = saved %||% receipt, jobs = jobs, sha256 = proof$create_proof_sha256)
}
