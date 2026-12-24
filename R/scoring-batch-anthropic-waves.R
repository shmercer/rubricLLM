anthropic_large_input_wave_role <- "anthropic_large_input_original_wave_backend"
anthropic_large_input_retry_role <- "anthropic_large_input_retry_backend"
anthropic_large_input_retry_wait_role <- "anthropic_large_input_retry_wait_backend"
anthropic_historical_wave_input_bytes <- 4 * 1024^2

anthropic_retry_wait_role <- "anthropic_retry_wait_backend"
anthropic_partitioned_retry_roles <- c("anthropic_verified_original_wave_wait_backend",
                                       "anthropic_partitioned_retry_backend", anthropic_retry_wait_role)
anthropic_wave_retry_backend_role <- c("anthropic_wave_retry_backend", anthropic_partitioned_retry_roles,
                                       batch_retry_file_role)
anthropic_expanded_wave_backend_role <- c("anthropic_expanded_original_wave_backend",
                                         anthropic_wave_retry_backend_role)
anthropic_wave_backend_role <- c("anthropic_original_wave_wait_backend",
                                 anthropic_expanded_wave_backend_role)

batch_anthropic_waves <- function(run) batch_original_waves(run) && batch_ordinary_anthropic(run)

anthropic_retry_wave_roles <- function(manifest, reading = FALSE) {
  if (manifest$ordinary_partition$max_input_bytes > anthropic_historical_wave_input_bytes) {
    c(anthropic_large_input_retry_role, if (reading) anthropic_large_input_retry_wait_role)
  } else anthropic_wave_retry_backend_role
}

check_anthropic_wave_backend <- function(run, backend, reading = FALSE, deadline = NULL) {
  manifest <- read_anthropic_batch_preparation(run)
  expanded <- check_anthropic_wave_preparation(run, manifest)
  roles <- if (manifest$ordinary_partition$max_input_bytes > anthropic_historical_wave_input_bytes) {
    c(anthropic_large_input_wave_role, if (reading) anthropic_large_input_retry_wait_role)
  } else if (expanded) anthropic_expanded_wave_backend_role else anthropic_wave_backend_role
  identity <- check_named_batch_audit_backend(backend, 3L, run, roles, deadline = deadline)
  if (!scoring_progress_capability(backend, "anthropic-messages-original-wave-wait-v1", deadline)) {
    batch_unsupported("The installed JudgmentLLM console must advertise original Anthropic wave advancement.", run)
  }
  invisible(identity)
}

check_anthropic_wave_preparation <- function(run, manifest = read_anthropic_batch_preparation(run)) {
  partition <- manifest[["ordinary_partition"]]
  count <- manifest[["batch_shard_count"]]
  members <- manifest[["batch_member_count"]]
  jobs <- if (batch_anthropic_waves(run)) length(run$batch$original_shards) else run$batch$summary$jobs
  if (!live_object(partition)) batch_protocol_error("Batch manifest", run)
  requests <- partition[["max_requests"]]
  input_bytes <- partition[["max_input_bytes"]]
  source_bytes <- partition[["max_result_source_bytes"]]
  expanded <- !is.null(source_bytes)
  if (!identical(manifest[["task_kind"]], "rubric") ||
      !identical(manifest[["capture"]], "full") ||
      !identical(manifest[["execution"]][["cache_policy"]], "off") ||
      !identical(count, jobs) || !count %in% 1:32 ||
      !result_count(requests) || requests < 1L ||
      !result_count(input_bytes) || input_bytes < 1L ||
      !result_count(members) || members < count || members > count * requests) {
    batch_protocol_error("Batch manifest", run)
  }
  if (expanded) {
    if (requests > 512L || input_bytes > 32 * 1024^2 ||
        !result_count(source_bytes) || source_bytes < requests * 65536L ||
        source_bytes > 32 * 1024^2) batch_protocol_error("Batch manifest", run)
  } else if (count < 2L || requests > 128L || input_bytes > 100000L) {
    batch_protocol_error("Batch manifest", run)
  }
  expanded
}

check_anthropic_large_retry_jobs <- function(run, jobs) {
  if (jobs != length(run$batch$original_shards) + 1L) {
    batch_unsupported(paste("This console requires one registered Anthropic follow-up job on the saved run.",
                            "Register the explicit selection first with the reviewed untimed retry wheel."), run)
  }
}

anthropic_wave_jobs <- function(response, run) {
  data <- response$data
  jobs <- data[["original_jobs"]]
  invalid <- function() batch_protocol_error(response$command, run, attr(response, "exit_status"))
  fields <- c("schema_version", "ordinal", "shard_id", "state", "acceptance", "create_proof_sha256")
  if (!is.list(jobs) || !is.null(names(jobs)) || !length(jobs) %in% 1:32 ||
      !identical(data$source_manifest_sha256, run$batch$manifest_sha256) ||
      !all(vapply(jobs, function(job) {
        result_has_fields(job, fields) && identical(job$schema_version, 1L) &&
          is.integer(job$ordinal) && result_count(job$ordinal) &&
          credential_choice(job$state, c("ready", "capacity_waiting", "acceptance_uncertain", "accepted")) &&
          if (job$state == "accepted") {
            !is.null(job$acceptance) && result_sha256(job$create_proof_sha256)
          } else is.null(job$acceptance) && is.null(job$create_proof_sha256)
      }, logical(1)))) invalid()

  retry_jobs <- data$batch$jobs - length(jobs)
  if (retry_jobs < 0L || (retry_jobs > 0L && !batch_anthropic_waves(run))) invalid()
  shards <- lapply(jobs, `[[`, "shard_id")
  if (!batch_wave_shards(shards) ||
      !identical(vapply(jobs, `[[`, 0L, "ordinal"), seq_along(jobs) - 1L) ||
      (batch_anthropic_waves(run) && !identical(shards, run$batch$original_shards))) invalid()

  accepted <- Filter(function(job) job$state == "accepted", jobs)
  identities <- lapply(accepted, function(job) {
    receipt <- job$acceptance
    if (!live_object(receipt) || !identical(receipt$schema_version, 1L) ||
        !identical(receipt$run_id, run$run_id) ||
        !identical(receipt$source_manifest_sha256, data$source_manifest_sha256) ||
        !identical(receipt$shard_id, job$shard_id) ||
        !anthropic_create_receipt(receipt$create_receipt) ||
        !identical(receipt$submission_id, receipt$create_receipt$instance_id)) invalid()
    list(shard_id = job$shard_id, submission_id = receipt$submission_id,
         remote_id = receipt$create_receipt$remote_id)
  })
  # A retained acknowledgment can precede projection into the Batch count.
  if (!batch_job_identities(identities) ||
      (retry_jobs > 0L && length(identities) != length(jobs)) ||
      length(identities) + retry_jobs < data$batch$accepted_jobs ||
      anyDuplicated(vapply(accepted, `[[`, "", "create_proof_sha256"))) invalid()
  list(shards = shards, accepted = identities)
}

check_anthropic_wave_audit <- function(run, audit, jobs, invalid) {
  creates <- Filter(function(op) identical(op$intent$kind, "create") &&
                      identical(op$receipt$outcome, "accepted"), audit$operations)
  submissions <- vapply(creates, function(op) {
    if (!anthropic_create_receipt(op$receipt)) invalid()
    op$receipt$instance_id
  }, character(1))
  if (anyDuplicated(submissions)) invalid()
  for (job in jobs) {
    index <- match(job$submission_id, submissions)
    if (is.na(index)) invalid()
    check_anthropic_create_operation(run, job, creates[[index]], invalid)
  }
}
