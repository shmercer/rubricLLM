batch_ordinary_haiku <- function(run) {
  identical(run$provider, "anthropic") && identical(run$endpoint, "messages") &&
    identical(run$model, "claude-haiku-5-5")
}

batch_ordinary_sonnet <- function(run) {
  identical(run$provider, "anthropic") && identical(run$endpoint, "messages") &&
    identical(run$model, "claude-sonnet-5-5")
}

batch_ordinary_anthropic <- function(run) {
  (batch_study_waves(run) && identical(run$provider, "anthropic") &&
   identical(run$endpoint, "messages")) || batch_ordinary_haiku(run) || batch_ordinary_sonnet(run)
}

# The current Messages wheel covers both models. Keep the reviewed Sonnet-only
# wheel compatible with Sonnet stores and existing installations.
anthropic_direct_batch_roles <- function(model) {
  c("ordinary_anthropic_batch_backend", anthropic_retry_backend_role, anthropic_wave_backend_role,
    if (identical(model, "claude-sonnet-5-5")) "ordinary_sonnet_batch_backend")
}

read_anthropic_batch_preparation <- function(run) {
  path <- run$batch$manifest
  invalid <- function() batch_protocol_error("Batch manifest", run)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (!isTRUE(info$type == "file") ||
      !identical(tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE),
                          error = function(e) NULL), path)) invalid()
  bytes <- tryCatch(readBin(path, "raw", n = scoring_handle_max_bytes + 1L),
                    error = function(e) invalid())
  if (length(bytes) > scoring_handle_max_bytes ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE),
                 run$batch$manifest_sha256)) invalid()
  manifest <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) invalid())
  if (!live_object(manifest) || !identical(manifest[["schema_version"]], 14L) ||
      !identical(manifest[["run_id"]], run$run_id)) invalid()
  generation <- manifest[["generation"]]
  context <- manifest[["batch_context"]]
  execution <- manifest[["execution"]]
  if (!live_object(generation) || !live_object(context) || !live_object(execution) ||
      !identical(generation[["provider"]], "anthropic") ||
      !identical(generation[["provider"]], run$provider) ||
      !identical(generation[["endpoint"]], run$endpoint) ||
      !identical(generation[["endpoint"]], context[["endpoint"]]) ||
      !identical(generation[["model"]], run$model) ||
      !identical(generation[["model"]], context[["model"]]) ||
      !identical(execution[["mode"]], run$mode)) invalid()
  manifest
}

# Returns TRUE for historical score-only Haiku and FALSE for direct scope.
# Audit readers can also inspect named cuts outside ordinary dispatch scope.
check_anthropic_batch_scope <- function(run, allow_audit_only = FALSE,
                                        manifest = read_anthropic_batch_preparation(run)) {
  execution <- manifest[["execution"]]
  generation <- manifest[["generation"]]
  settings <- generation[["settings"]]
  cap <- settings[["max_output_tokens"]]
  if (!identical(manifest[["task_kind"]], "rubric") ||
      !identical(manifest[["batch_shard_count"]], 1L) ||
      !is.null(manifest[["ordinary_partition"]]) ||
      !identical(execution[["cache_policy"]], "off") ||
      !result_count(cap) || cap < 1L) {
    if (allow_audit_only) return(NULL)
    batch_unsupported("Ordinary Anthropic Batch requires one cache-off V14 rubric shard with an explicit output cap.", run)
  }
  members <- manifest[["batch_member_count"]]
  if (!result_count(members) || members < 1L || members > 128L || cap > 8192L) {
    if (allow_audit_only) return(NULL)
    batch_unsupported("Ordinary Anthropic Batch allows up to 128 members and an explicit cap up to 8,192 tokens.", run)
  }
  # JudgmentLLM verifies the original native schema and prepared request before dispatch.
  identical(generation[["model"]], "claude-haiku-5-5") && identical(members, 1L) &&
    identical(execution[["grouping"]], "independent") &&
    identical(execution[["explanations"]], FALSE) &&
    is.null(settings[["reasoning"]]) && cap <= 2048L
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
  observed <- check_anthropic_create_operation(run, jobs[[1L]], operations[[1L]], invalid)
  original <- run$batch$create_receipt
  if (!is.null(original) && !identical(observed[names(original)], original)) invalid()
  original %||% observed
}

check_anthropic_create_operation <- function(run, job, operation, invalid) {
  intent <- operation[["intent"]]
  observed <- operation[["receipt"]]
  if (!anthropic_create_receipt(observed) ||
      !identical(job$submission_id, observed$instance_id) ||
      !identical(job$remote_id, observed$remote_id) ||
      !identical(intent[["kind"]], "create") ||
      !identical(intent[["instance_id"]], observed$instance_id) ||
      !identical(intent[["run_id"]], run$run_id) ||
      !identical(intent[["shard_id"]], job$shard_id) ||
      !identical(intent[["manifest_sha256"]], run$batch$manifest_sha256)) invalid()
  observed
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

anthropic_retry_backend_role <- c("anthropic_batch_retry_backend", anthropic_wave_retry_backend_role)

anthropic_retry_limit_refusals <- c(
  "Anthropic Batch retry selection exceeds the sealed job request limit. Select fewer request UIDs.",
  "Anthropic Batch retry must fit one sealed job. Select fewer request UIDs."
)

anthropic_retry_refusals <- c(
  "Haiku Batch requires its original ANTHROPIC_API_KEY" = "Configure the original Anthropic key and repeat the same retry call.",
  "Sonnet Batch requires its original ANTHROPIC_API_KEY" = "Configure the original Anthropic key and repeat the same retry call.",
  "Collect and verify all original Anthropic Batch jobs before retrying" =
    "Finish the original jobs and collect with save_reference = TRUE before retrying.",
  "Anthropic Batch retry original create proofs do not match" =
    "The original Anthropic receipts differ from the saved retry selection. Check the original store.",
  stats::setNames(rep("Select fewer essays with `item_ids` so the retry fits in one saved Batch job.",
                      length(anthropic_retry_limit_refusals)), anthropic_retry_limit_refusals),
  "Anthropic Batch retry slot already belongs to a different retry command" =
    "The single Anthropic retry slot is already used. Collect the accepted retry or repeat the original selection to recover it.",
  "Retry wait requires a registered multi-job retry selection" =
    "Retry wait requires a registered multi-job selection. Register it first with the same retry_scoring_batch() call without wait_seconds. Use an untimed retry for a single follow-up job.",
  "Retry wait requires a registered multi-job retry selection or an explicit registered selection on an expanded Anthropic wave seal" =
    "Register the explicit selection with the reviewed untimed retry wheel before continuing the same saved retry.",
  "Anthropic Batch retry requires verified expiration for every selected request" =
    "Inspect the original run with retry_scoring_batch(inspect = TRUE) and select essays with verified expirations."
)

anthropic_retry_pending <- paste(
  "Anthropic retry acceptance is unresolved.",
  "Keep the original store and repeat the same retry call with the original key and selection.",
  "If the acknowledgment is unavailable, the retry remains unresolved."
)

anthropic_retry_backend <- function(run, backend, waiting = FALSE, reading = FALSE) {
  waves <- batch_anthropic_waves(run)
  if (!identical(run$mode, "batch_native") || !batch_ordinary_anthropic(run) ||
      is.null(run$batch) ||
      (!waves && !identical(check_anthropic_batch_scope(run, allow_audit_only = TRUE), FALSE))) {
    batch_unsupported("Anthropic retry requires one ordinary direct Haiku 5.5 or Sonnet 5.5 Messages Batch run.", run)
  }
  if (batch_study_waves(run)) {
    return(study_retry_backend(run, scoring_run_backend(run, backend)))
  }
  large <- FALSE
  if (waves) {
    manifest <- read_anthropic_batch_preparation(run)
    check_anthropic_wave_preparation(run, manifest)
    large <- manifest$ordinary_partition$max_input_bytes > anthropic_historical_wave_input_bytes
  } else if (!anthropic_create_receipt(run$batch$create_receipt) || length(run$batch$accepted_jobs) != 1L) {
    batch_result_reference_error("Retry requires the original verified Anthropic create receipt. Collect the original job first.", run)
  }
  backend <- scoring_run_backend(run, backend)
  single_wait <- waiting && large
  roles <- if (single_wait) anthropic_large_input_retry_wait_role else if (waiting) {
    anthropic_retry_wait_role
  } else if (waves) anthropic_retry_wave_roles(manifest, reading = reading) else anthropic_retry_backend_role
  identity <- check_named_batch_audit_backend(backend, 3L, run, roles)
  backend$anthropic_large_input_retry_wait <- single_wait || (large && reading &&
    backend_identity_matches(identity, read_backend_pin(anthropic_large_input_retry_wait_role)))
  partitioned_roles <- if (large) roles else anthropic_partitioned_retry_roles
  backend$anthropic_partitioned_retry <- waves &&
    batch_partitioned_retry_identity(identity, partitioned_roles)
  if (backend$anthropic_partitioned_retry) {
    groups <- manifest$trait_groups
    if (!is.list(groups) || !is.null(names(groups)) || !length(groups) || any(lengths(groups) == 0L)) {
      batch_protocol_error("Batch manifest", run)
    }
    members <- manifest$batch_member_count
    # The V14 rubric plan emits one request per sealed group for each essay.
    # Bound the compact inspection envelope by its hash IDs, keys and reason
    # per member, plus the task IDs committed by the groups.
    tasks <- ceiling(members / length(groups)) * sum(lengths(groups))
    backend$anthropic_retry_members <- members
    backend$anthropic_retry_inspection_bytes <- min(.Machine$integer.max - 1L,
                                                    4096 + 384 * members + 80 * tasks)
  }
  if (!scoring_progress_capability(backend, "anthropic-messages-expiration-retry-v1")) {
    batch_unsupported("The reviewed JudgmentLLM console must advertise Anthropic expiration retry support.", run)
  }
  if (waiting && !scoring_progress_capability(backend, "anthropic-messages-wave-retry-wait-v1")) {
    batch_unsupported("The reviewed JudgmentLLM console must advertise Anthropic retry wait support.", run)
  }
  backend
}
