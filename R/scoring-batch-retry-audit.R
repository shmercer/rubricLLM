collect_batch_retry_audit <- function(run, backend, response, save_reference) {
  published <- batch_call("provenance", run, backend)
  if (published$status == "error") batch_command_error(published, run)
  id <- batch_audit_manifest(published, run)$bundle_id
  audit <- read_batch_retry_audit(run, backend, id)
  attr(response, "bundle_id") <- id
  attr(response, "cut_kind") <- "combined"
  batch <- response$data$batch
  settled <- response$status == "ok" ||
    (isTRUE(backend$managed_native_retry) && identical(response$status, "partial") &&
      batch$missing_members == 0L && batch$unresolved_operations == 0L)
  if (save_reference && settled && length(audit$jobs) == batch$accepted_jobs &&
      batch$jobs == batch$accepted_jobs && !batch$recovery_required &&
      batch$conflicts == 0L &&
      all(vapply(audit$jobs, function(job) !is.null(job$submission_id), logical(1))) &&
      all(vapply(audit$members, function(member) !is.null(member$evidence), logical(1)))) {
    candidate <- batch_retry_cut(audit, run)
    if (isTRUE(backend$managed_native_retry)) {
      attr(response, "result_reference") <- candidate
    } else {
      path <- file.path(batch_retry_directory(run), paste0("cut-", candidate$jobs, ".json"))
      saved <- write_batch_retry_document(candidate, path, run)
      if (!identical(candidate, saved)) read_batch_retry_audit(run, backend, saved$bundle_id, saved)
      attr(response, "result_reference") <- saved
    }
  }
  response
}

batch_retry_cut <- function(audit, run) {
  bundle_id <- audit$manifest$bundle_id
  path <- batch_audit_manifest_path(run, bundle_id)
  bytes <- read_audit_manifest_bytes(path)
  ordered <- function(value) {
    if (!is.list(value)) return(value)
    if (!is.null(names(value))) value <- value[order(names(value), method = "radix")]
    lapply(value, ordered)
  }
  recorded <- result_json(rubric_decode_text(bytes, "Audit"), "Audit manifest")
  if (!identical(ordered(recorded), ordered(audit$manifest))) {
    batch_result_reference_error("The verified retry audit manifest changed during the read.", run)
  }
  list(schema_version = 1L, run_id = run$run_id,
       source_manifest_sha256 = run$batch$manifest_sha256, bundle_id = bundle_id,
       audit_manifest_sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
       jobs = length(audit$jobs))
}

read_batch_retry_cut <- function(run) {
  directory <- batch_retry_directory(run)
  files <- list.files(directory, pattern = "^cut-[1-9][0-9]*[.]json$")
  if (!length(files)) {
    batch_result_reference_error(
      "No saved combined Batch retry cut. Collect with save_reference = TRUE after retry acceptance.",
      run
    )
  }
  # Each accepted retry adds a job. A late writer of an earlier cut cannot
  # displace a cut with more settled retry jobs.
  jobs <- as.numeric(sub("^cut-([0-9]+)[.]json$", "\\1", files))
  saved <- read_batch_retry_document(file.path(directory, files[[which.max(jobs)]]), run)
  if (!identical(as.numeric(saved$jobs), max(jobs))) {
    batch_result_reference_error("Invalid saved combined Batch retry cut.", run)
  }
  saved
}

read_batch_retry_audit <- function(run, backend, bundle_id, reference = NULL) {
  if (!result_sha256(bundle_id)) batch_result_reference_error("Invalid Batch retry audit ID.", run)
  waves <- batch_original_waves(run)
  managed <- isTRUE(backend$managed_native_retry)
  if (managed) {
    original <- read_managed_retry_scope(run, backend, "original")
    original_audit <- read_batch_wave_audit(run, backend, original$bundle_id)
    cut <- batch_wave_reference(run, original_audit)
  } else {
    cut <- read_retry_original(run)
    original_audit <- if (waves) {
      read_batch_wave_audit(run, backend, cut$bundle_id, cut)
    } else {
      original <- verify_batch_audit(run, backend, cut$bundle_id, cut)
      read_audit_bundle(original$data$manifest, batch_path(original$data$manifest_path))
    }
  }
  reply <- verify_batch_audit(run, backend, bundle_id)
  audit <- read_audit_bundle(reply$data$manifest, batch_path(reply$data$manifest_path))
  anthropic <- identical(run$provider, "anthropic")
  invalid <- function() batch_protocol_error("results provenance", run, attr(reply, "exit_status"))
  original_jobs <- batch_audit_job_ids(original_audit$jobs, run, invalid)
  if (!waves) {
    verify_original <- if (anthropic) check_anthropic_audit_receipt else check_openai_audit_receipt
    verify_original(run, original_jobs, original_audit$operations, invalid)
    if (!identical(original_jobs, run$batch$accepted_jobs)) invalid()
  }
  jobs <- batch_audit_job_ids(audit$jobs, run, invalid)
  if (length(audit$jobs) <= length(original_audit$jobs) ||
      (!managed && anthropic && (!isTRUE(backend$anthropic_partitioned_retry) ||
        isTRUE(backend$anthropic_large_input_retry_wait)) &&
       length(audit$jobs) != length(original_audit$jobs) + 1L) ||
      !all(audit$results$model %in% run$model) ||
      !all(audit$results$provider %in% run$provider) || !all(audit$results$endpoint %in% run$endpoint) ||
      !all(audit$results$mode %in% run$mode) ||
      !all(audit$results$manifest_sha256 %in% run$batch$manifest_sha256)) invalid()

  usage <- batch_usage_rows(audit)
  original_members <- is.na(usage$parent_receipt_sha256)
  if (!identical(audit$members[original_members], original_audit$members)) invalid()
  base <- original_audit$results
  results <- audit$results
  prior <- match(analysis_key(base, analysis_attempt_fields), analysis_key(results, analysis_attempt_fields))
  if (anyNA(prior) || anyDuplicated(results[analysis_attempt_fields])) invalid()
  for (field in names(base)) {
    if (!identical(base[[field]], results[[field]][prior])) invalid()
  }
  children <- usage[!original_members, ]
  parent <- match(children$request_uid, usage$request_uid[original_members])
  if (anyNA(parent) || anyDuplicated(children$request_uid) ||
      any(children$request_uid %in% base$request_uid[base$status == "complete"])) invalid()
  parent_members <- audit$members[original_members][parent]
  child_members <- audit$members[!original_members]
  if (!identical(lapply(parent_members, function(x) x$preparation$payload),
                 lapply(child_members, function(x) x$preparation$payload))) invalid()
  new <- results[setdiff(seq_len(nrow(results)), prior), ]
  task <- match(new$task_id, base$task_id)
  new_member <- match(new$attempt_id, children$attempt_id)
  if (anyNA(task) || anyNA(new_member) ||
      !identical(new$request_uid, children$request_uid[new_member]) ||
      !all(vapply(c("item_id", "trait_id", "request_uid"), function(field) {
        identical(new[[field]], base[[field]][task])
      }, logical(1)))) invalid()

  receipts <- if (!managed && !anthropic) {
    files <- list.files(batch_retry_directory(run), pattern = "^accepted-[a-f0-9]{64}[.]json$",
                        full.names = TRUE)
    lapply(files, read_batch_retry_document, run = run)
  }
  creates <- Filter(function(op) identical(op$intent$kind, "create") &&
                      identical(op$receipt$outcome, "accepted"), audit$operations)
  if (length(creates) != length(jobs)) invalid()
  original_shards <- vapply(original_jobs, `[[`, "", "shard_id")
  job_shards <- vapply(jobs, `[[`, "", "shard_id")
  if (!identical(jobs[match(original_shards, job_shards)], original_jobs)) invalid()
  if (!managed && anthropic) {
    prepared_shards <- vapply(audit$jobs, function(job) job$preparation$shard_id, "")
    if (!setequal(children$shard_id, setdiff(prepared_shards, original_shards))) invalid()
    pending <- Filter(function(op) is.null(op$receipt), audit$operations)
    if (length(creates) + length(pending) != length(audit$operations) ||
        length(pending) > 1L) invalid()
    if (length(pending)) {
      intent <- pending[[1L]]$intent
      if (!isTRUE(backend$anthropic_partitioned_retry) || !identical(intent$kind, "create") ||
          !identical(intent$run_id, run$run_id) ||
          !identical(intent$manifest_sha256, run$batch$manifest_sha256) ||
          !result_sha256(intent$instance_id) || !result_string(intent$shard_id) ||
          intent$instance_id %in% vapply(jobs, `[[`, "", "submission_id") ||
          !intent$shard_id %in% setdiff(prepared_shards, job_shards)) invalid()
    }
  }
  for (job in jobs) {
    operation <- Filter(function(op) identical(op$intent$shard_id, job$shard_id), creates)
    if (length(operation) != 1L) invalid()
    if (managed) {
      checked <- operation[[1L]]
      if (!identical(checked$intent$run_id, run$run_id) ||
          !identical(checked$intent$manifest_sha256, run$batch$manifest_sha256) ||
          !identical(checked$receipt$instance_id, job$submission_id) ||
          !identical(checked$receipt$remote_id, job$remote_id)) invalid()
    }
    if (job$shard_id %in% original_shards) {
      original_create <- Filter(function(op) identical(op$intent$kind, "create") &&
                                  identical(op$intent$shard_id, job$shard_id),
                                original_audit$operations)
      if (!identical(operation, original_create)) invalid()
      receipt <- original_create[[1L]]$receipt
    } else if (!managed && !anthropic) {
      accepted <- Filter(function(record) identical(record$retry_shard_id, job$shard_id), receipts)
      # A wave audit is attested by JudgmentLLM using the retry journal and
      # per-job receipts. Collection can project an acknowledgment that R
      # never received. An R acknowledgment, when present, must still match.
      if (waves && !length(accepted)) {
        check_openai_create_operation(run, job, operation[[1L]], operation[[1L]]$receipt, invalid)
        next
      }
      if (length(accepted) != 1L) {
        batch_result_reference_error(
          "A retry receipt is missing from R. Repeat the same retry call before reopening this cut.",
          run
        )
      }
      accepted <- accepted[[1L]]
      receipt <- accepted$create_receipt
      if (!identical(accepted$schema_version, 1L) || !identical(accepted$original, cut) ||
          !result_sha256(accepted$retry_id) || !openai_create_receipt(receipt) ||
          !retry_identity_list(accepted$request_uids) ||
          !setequal(unlist(accepted$request_uids), children$request_uid[children$shard_id == job$shard_id])) {
        invalid()
      }
    }
    if (managed) next
    if (anthropic) {
      check_anthropic_create_operation(run, job, operation[[1L]], invalid)
    } else {
      check_openai_create_operation(run, job, operation[[1L]], receipt, invalid)
    }
  }
  if (!is.null(reference) &&
      (!identical(reference, batch_retry_cut(audit, run)) ||
       length(jobs) != length(audit$jobs) || anyNA(usage$observation_id))) {
    batch_result_reference_error("The named retry audit differs from the saved combined cut.", run)
  }
  audit$verification <- "verified"
  audit$provenance <- reply
  audit$includes_retries <- TRUE
  structure(audit, class = "rubric_batch_audit")
}


read_managed_retry_scope <- function(run, backend, scope) {
  reply <- batch_call("result-cut", run, backend, paste0("--scope=", scope), timeout = Inf)
  if (reply$status == "error") batch_command_error(reply, run)
  batch_audit_manifest(reply, run)
}
