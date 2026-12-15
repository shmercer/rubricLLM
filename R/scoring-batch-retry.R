#' Retry verified expired requests from a saved Responses Batch run
#'
#' @inheritParams submit_scoring_batch
#' @param item_ids Optional character vector of original essay IDs. Each
#'   selected essay contributes all its eligible requests. A grouped request
#'   includes every trait in that request. Omit to retry all eligible requests.
#' @param inspect Return a credential-free eligibility table instead of
#'   authorizing a retry. Inspection always reports every original request.
#' @param timeout Maximum time in seconds to wait for the retry subprocess.
#' @param progress Show redacted retry progress on POSIX. Defaults to
#'   the interactive setting on POSIX and `FALSE` elsewhere.
#' @return For inspection, a data frame with one row per original physical
#'   request, its essay and traits, eligibility and the backend reason.
#'   For dispatch or recovery, the backend response with counts for eligible,
#'   selected, retried, successful and remaining requests. A partial response
#'   means that acceptance still needs reconciliation.
#' @details Use the JudgmentLLM #247 wheel recorded as
#'   `ordinary_openai_multi_job_backend` in `compatibility.json`. Retry here
#'   supports the ordinary single-job Luna and Terra Responses route.
#'   First collect and save the original settled cut with
#'   `collect_scoring_batch(save_reference = TRUE)`. Use the original OpenAI
#'   key for retry and keep the original store and inputs.
#'
#'   Repeat the same call with the same essay selection after interruption,
#'   timeout or unresolved acceptance. The saved selection and retry identity
#'   are reused. JudgmentLLM verifies the original account, receipts and
#'   eligibility and reconciles any previous upload or create intent.
#'   If JudgmentLLM refuses the original credential before a first dispatch,
#'   a later call can check eligibility again. A credential refusal during
#'   recovery leaves the saved selection available for the original key.
#'   A verified expiration is the evidence for replay. Pending, disputed
#'   and successful requests have no retry authority.
#'
#'   Once the retry is accepted, collect from the original saved run.
#'   `collect_scoring_batch(save_reference = TRUE)` saves a combined cut
#'   after collection settles. Reopen it with
#'   `scoring_batch_provenance(include_retries = TRUE)`.
#' @seealso [collect_scoring_batch()], [scoring_batch_usage()]
#' @export
retry_scoring_batch <- function(run, item_ids = NULL, backend = NULL, api_key = NULL,
                                inspect = FALSE, timeout = 60, progress = NULL) {
  if (!live_flag(inspect)) stop("`inspect` must be TRUE or FALSE.", call. = FALSE)
  if (inspect && (!is.null(item_ids) || !is.null(api_key))) {
    stop("Omit `item_ids` and `api_key` for offline retry inspection.", call. = FALSE)
  }
  if (!is.null(item_ids)) {
    item_ids <- assessment_text(item_ids, "item_ids", kind = "id")
    if (!length(item_ids)) stop("`item_ids` must contain at least one essay ID.", call. = FALSE)
    assessment_unique(item_ids, "item_ids")
  }
  item_ids <- as.list(sort(unname(item_ids %||% character()), method = "radix"))
  unix <- .Platform$OS.type == "unix"
  progress <- progress %||% (unix && rubric_interactive())
  if (!live_flag(progress)) stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  if (progress && !unix) stop("Use `progress = FALSE` outside POSIX R.", call. = FALSE)
  live_timeout(timeout)

  run <- scoring_saved_handle(run)
  backend <- openai_retry_backend(run, backend)
  cut <- read_openai_retry_original(run)
  batch_create_proof(run, backend, openai_create_receipt)
  bundle <- c("--bundle-id", cut$bundle_id)
  if (inspect) return(openai_retry_inspect(run, backend, cut, bundle)$requests)

  manifest <- jsonlite::read_json(run$batch$manifest)
  config <- if (identical(manifest$capture, "minimal")) {
    path <- file.path(run$store, "scoring.json")
    if (!isTRUE(fs::file_info(path, follow = FALSE, fail = FALSE)$type == "file")) {
      batch_result_reference_error("Retry with minimal capture requires the original scoring.json.", run)
    }
    c("--config", path)
  }
  env <- backend_credential_env(run$provider, api_key)
  pending <- openai_retry_selection(run, backend, cut, bundle, item_ids)
  plan <- pending$plan
  response <- batch_call("retry", run, backend,
                         c(bundle, "--retry-id", plan$retry_id,
                           paste0("--request-uid=", unlist(plan$request_uids)), config),
                         api_key = api_key, env = env, timeout = timeout, progress = progress)
  if (response$status == "error") {
    # This exact pinned account refusal precedes registration in this call.
    # An earlier launch can already have registered the same retry ID.
    if (pending$first && identical(response$run_id, run$run_id) &&
        identical(attr(response, "exit_status"), 2L) && is.null(response$run_status) &&
        identical(response$error$category, "retry_account_unverified") &&
        identical(response$error$retryable, FALSE)) {
      write_openai_retry_document(retry_decision(plan, "account_refused"), pending$decision_path, run)
    }
    batch_command_error(response, run)
  }
  check_openai_retry_dispatch(response, run, plan, openai_retry_directory(run))
  response
}

openai_retry_selection <- function(run, backend, cut, bundle, item_ids) {
  directory <- openai_retry_directory(run)
  key <- retry_digest(list(cut, item_ids))
  slot <- 1L
  repeat {
    suffix <- if (slot == 1L) "" else paste0("-", slot)
    path <- file.path(directory, paste0("selection-", key, suffix, ".json"))
    decision_path <- paste0(path, ".decision")
    plan <- read_openai_retry_document(path, run)
    first <- FALSE
    if (is.null(plan)) {
      selection <- openai_retry_inspect(run, backend, cut, bundle)
      keep <- selection$requests$eligible
      selected_items <- unlist(item_ids)
      if (length(item_ids)) keep <- keep & selection$requests$item_id %in% selected_items
      if (any(keep) && all(selected_items %in% selection$requests$item_id[keep])) {
        requests <- as.list(sort(selection$request_uids[keep], method = "radix"))
        candidate <- list(schema_version = 1L, original = cut, item_ids = item_ids,
                          request_uids = requests, retry_id = retry_digest(list(key, requests)))
        dir.create(directory, showWarnings = FALSE, mode = "0700")
        saved <- write_openai_retry_document(candidate, path, run, claim = TRUE)
        plan <- saved$document
        first <- saved$created
      } else {
        # A racing caller may already have saved this selection and claimed it.
        plan <- read_openai_retry_document(path, run)
        if (is.null(plan)) {
          reason <- if (length(item_ids)) "Every selected essay must have a verified eligible request." else
            "No original requests have a verified eligible failure."
          stop(errorCondition(paste(reason,
                                    "Inspect the original run with retry_scoring_batch(inspect = TRUE)."),
                              class = "rubricllm_batch_retry_selection_error", run = run))
        }
      }
    }
    requests <- plan[["request_uids"]]
    if (!identical(plan[["schema_version"]], 1L) || !identical(plan[["original"]], cut) ||
        !identical(plan[["item_ids"]], item_ids) || !retry_identity_list(requests) ||
        !identical(plan[["retry_id"]], retry_digest(list(key, requests)))) {
      batch_result_reference_error("Invalid or mismatched saved Batch retry selection.", run)
    }

    # Reopening must commit to this selection before launching the backend.
    # If it races the first caller's refusal, both observe the same winner.
    preserve <- retry_decision(plan, "preserve")
    decision <- if (first) preserve else write_openai_retry_document(preserve, decision_path, run)
    if (identical(decision, preserve)) {
      return(list(plan = plan, first = first, decision_path = decision_path))
    }
    if (!identical(decision, retry_decision(plan, "account_refused"))) {
      batch_result_reference_error("Invalid saved Batch retry selection decision.", run)
    }
    slot <- slot + 1L
  }
}

retry_decision <- function(plan, decision) {
  list(schema_version = 1L, retry_id = plan$retry_id, decision = decision)
}

openai_retry_directory <- function(run) file.path(run$store, ".rubricllm-openai-retry")

read_openai_retry_original <- function(run) {
  read_batch_result_reference(
    run, "Collect the original job with collect_scoring_batch(save_reference = TRUE) before retrying."
  )
}

openai_retry_backend <- function(run, backend) {
  if (!batch_ordinary_openai(run) || batch_openai_waves(run)) {
    batch_unsupported("Retry requires ordinary single-job Luna or Terra OpenAI Responses Batch.", run)
  }
  if (!openai_create_receipt(run$batch$create_receipt) ||
      !result_sha256(run$batch$create_proof_sha256) || length(run$batch$accepted_jobs) != 1L) {
    batch_result_reference_error("Retry requires the original verified create receipt. Collect the original job first.", run)
  }
  backend <- scoring_run_backend(run, backend)
  check_named_batch_audit_backend(backend, 2L, run, openai_wave_backend_role)
  backend
}

retry_digest <- function(value) digest::digest(rubric_encode_json(value), algo = "sha256",
                                                serialize = FALSE)

retry_identity_list <- function(value) {
  is.list(value) && is.null(names(value)) && length(value) > 0L &&
    all(vapply(value, function(id) result_string(id) && nzchar(id), logical(1))) &&
    !anyDuplicated(value)
}

read_openai_retry_document <- function(path, run) {
  directory <- dirname(path)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$type)) return(NULL)
  invalid <- function() batch_result_reference_error("Invalid saved Batch retry document.", run)
  limit <- 1048576L
  if (!identical(normalizePath(directory, winslash = "/", mustWork = FALSE), directory) ||
      !isTRUE(info$type == "file") || !result_count(info$size) || info$size > limit) invalid()
  document <- tryCatch({
    bytes <- readBin(path, "raw", n = limit + 1L)
    if (length(bytes) != info$size) invalid()
    jsonlite::parse_json(rawToChar(bytes))
  }, error = function(e) invalid(), warning = function(w) invalid())
  if (!live_object(document) || !length(document)) invalid()
  document
}

write_openai_retry_document <- function(document, path, run, claim = FALSE) {
  directory <- dirname(path)
  if (!identical(normalizePath(directory, winslash = "/", mustWork = FALSE), directory) ||
      !isTRUE(fs::file_info(directory, follow = FALSE, fail = FALSE)$type == "directory")) {
    batch_result_reference_error("The saved Batch retry directory is unavailable.", run)
  }
  # A racing caller must reuse the already published document. No partially
  # written selection or receipt can replace an earlier one.
  created <- FALSE
  if (is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
    staged <- tempfile(".new-", tmpdir = directory)
    on.exit(unlink(staged))
    write_live_document(rubric_encode_json(document), staged, run)
    created <- isTRUE(suppressWarnings(file.link(staged, path)))
  }
  saved <- read_openai_retry_document(path, run)
  if (is.null(saved)) batch_result_reference_error("Could not save the Batch retry document.", run)
  if (claim) list(document = saved, created = created) else saved
}

openai_retry_inspect <- function(run, backend, cut, args) {
  scratch <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  if (identical(scratch, run$store) || fs::path_has_parent(scratch, run$store)) {
    stop("Use an R temporary directory outside the original Batch store.", call. = FALSE)
  }
  schedule <- verified_rubric_batch_schedule(run, backend, cut$bundle_id, cut, scratch, 2L)
  usage <- batch_usage_rows(schedule$audit)
  assessments <- rubric_batch_assessments(schedule$rows, schedule$audit, usage, run)
  response <- batch_call("retry", run, backend, c(args, "--inspect"))
  if (response$status == "error") batch_command_error(response, run)
  data <- response$data
  invalid <- function() batch_protocol_error("batch retry", run, attr(response, "exit_status"))
  rows <- data[["requests"]]
  hashes <- c("bundle_id", "audit_manifest_sha256", "source_manifest_sha256")
  if (!identical(response$run_id, run$run_id) ||
      !result_has_fields(data, c(hashes, "requests")) || !identical(data[hashes], cut[hashes]) ||
      !is.list(rows) || !is.null(names(rows)) || length(rows) != nrow(usage)) invalid()

  ids <- c("request_uid", "original_attempt_id", "member_key", "shard_id", "submission_id")
  reasons <- c("verified_expiration", "successful", "response_received", "superseded",
               "stopped", "missing_member_evidence", "failure_unverified_or_disputed",
               "invalid_json_line", "failure_not_normalized_at_cut",
               "original_job_or_sources_unverified")
  if (!all(vapply(rows, function(row) {
    result_has_fields(row, c("schema_version", ids, "task_ids", "reason", "failure_category")) &&
      identical(row$schema_version, 1L) && retry_identity_list(row$task_ids) &&
      all(vapply(row[ids], result_string, logical(1))) &&
      credential_choice(row$reason, reasons) &&
      (row$reason != "verified_expiration" || identical(row$failure_category, "batch_expired"))
  }, logical(1)))) invalid()
  requests <- vapply(rows, `[[`, "", "request_uid")
  if (anyDuplicated(requests) || !setequal(requests, usage$request_uid)) invalid()
  usage <- usage[match(requests, usage$request_uid), ]
  for (field in ids) {
    expected <- if (field == "original_attempt_id") usage$attempt_id else usage[[field]]
    if (!identical(vapply(rows, `[[`, "", field), expected)) invalid()
  }
  tasks <- split(assessments, assessments$request_uid)[requests]
  items <- vapply(seq_along(rows), function(i) {
    task <- tasks[[i]]
    item <- unique(task$item_id)
    if (length(item) != 1L || !setequal(task$task_id, unlist(rows[[i]]$task_ids))) invalid()
    item
  }, character(1))
  reason <- vapply(rows, `[[`, "", "reason")
  report <- data.frame(item_id = items, eligible = reason == "verified_expiration", reason = reason)
  report$trait_ids <- unname(lapply(tasks, `[[`, "trait_id"))
  list(requests = report, request_uids = requests)
}

check_openai_retry_dispatch <- function(response, run, plan, directory) {
  invalid <- function() batch_protocol_error("batch retry", run, attr(response, "exit_status"))
  data <- response$data
  counts <- c("eligible_requests", "selected_requests", "retried_requests",
              "successful_requests", "remaining_failed_requests")
  hashes <- c("bundle_id", "audit_manifest_sha256", "source_manifest_sha256")
  accepted <- response$status == "ok"
  retried <- if (accepted) data[["selected_requests"]] else 0L
  receipt <- data[["create_receipt"]]
  if (!identical(response$run_id, run$run_id) ||
      !all(c(hashes, counts, "retry_id", "retry_shard_id") %in% names(data)) ||
      !identical(data[hashes], plan$original[hashes]) ||
      !identical(data$retry_id, plan$retry_id) ||
      !result_string(data$retry_shard_id) || !nzchar(data$retry_shard_id) ||
      !all(vapply(data[counts], result_count, logical(1))) ||
      data$selected_requests != length(plan$request_uids) ||
      data$eligible_requests < data$selected_requests ||
      data$retried_requests != retried) invalid()
  if (data$successful_requests + data$remaining_failed_requests != data$selected_requests ||
      (accepted && (!openai_create_receipt(receipt) || data$batch$accepted_jobs < 2L ||
                    identical(receipt$instance_id, run$batch$create_receipt$instance_id))) ||
      (!accepted && !is.null(receipt))) invalid()
  if (accepted) {
    acknowledgment <- list(schema_version = 1L, original = plan$original, retry_id = plan$retry_id,
                           retry_shard_id = data$retry_shard_id, create_receipt = receipt,
                           request_uids = plan$request_uids)
    path <- file.path(directory, paste0("accepted-", plan$retry_id, ".json"))
    if (!identical(write_openai_retry_document(acknowledgment, path, run), acknowledgment)) {
      batch_result_reference_error("Saved retry acceptance differs from the verified receipt.", run)
    }
  }
}
