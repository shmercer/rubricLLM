#' Report verified provider Batch member usage offline
#'
#' @inheritParams scoring_batch_provenance
#' @return A data frame with one row per prepared rubric member attempt in
#'   audit order. `source_manifest_sha256`, `run_id` and `bundle_id` identify
#'   the saved cut. The member, request, attempt, shard, submission and
#'   observation IDs link to the audit records. `n_results` and the
#'   `result_ids` list column describe the committed logical results at
#'   that cut. Grouped trait results share a single usage row. Token counts
#'   preserve reported zeros and use `NA` for unavailable values.
#'   Reported cost retains the decimal string, currency and source when
#'   supplied. Retained estimates have separate amount, currency, source, and date.
#'   Unavailable cost fields are `NA_character_`. Messages write counters for the
#'   observed 5-minute and 1-hour classes are separate columns within the
#'   aggregate. Use them for pricing rather than adding them to the aggregate.
#' @details Omit `bundle_id` to reopen the exact settled reference saved by
#'   `collect_scoring_batch(save_reference = TRUE)`. A missing or
#'   unverifiable settled reference raises an error. Supply an explicit ID
#'   to select a historical OpenAI Batch v2, Anthropic Messages Batch v3
#'   or Gemini Developer Batch v4 or v5 cut, including a partial cut.
#'   With a compatible managed backend, when no settled reference exists,
#'   this function reopens the sole verified saved cut. If several cuts
#'   are available, supply the ID of the cut you want.
#'   [scoring_batch_provenance()] verifies the cut with the reviewed console
#'   in the original store using the original receipt. Reopening is local
#'   and requires no provider credentials. Use one cut per run for accounting.
#'   Detached files can be inspected with [read_rubric_audit()].
#'
#'   `member_state` is `"pending"` for a member of an accepted job whose
#'   receipt is missing at the cut, and `"no_accepted_job"` when the cut has
#'   neither an accepted job for that shard nor a member receipt. Otherwise
#'   it is the receipt's kind, including `"provider_error"` for a retained
#'   provider failure. `provider_outcome` comes from the receipt's usage
#'   record. Use the normalized results to inspect logical assessment
#'   failures, including invalid scores from an observed response.
#'
#'   A nonmissing `parent_receipt_sha256` identifies a prepared retry
#'   member. The separate row carries its own attempt ID and only its own
#'   receipt evidence. Use `include_retries = TRUE` to read the combined cut
#'   saved after [retry_scoring_batch()]. Token totals and costs are reported
#'   only when present.
#'   Cache and reasoning counters can be included in the reported parent
#'   counts. Keep missing counters visible when aggregating.
#'   Use [summary()][summary.rubric_batch_audit] on an audit already in memory
#'   for usage totals and coverage.
#' @seealso [scoring_batch_provenance()], [scoring_usage()]
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
scoring_batch_usage <- function(run, bundle_id = NULL, backend = NULL, include_retries = FALSE,
                                progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Batch usage")
  if (missing(bundle_id) && !include_retries) {
    run <- scoring_saved_handle(run, backend)
    if (batch_study_waves(run) && !file.exists(batch_result_reference_path(run)) &&
        managed_saved_cut_payload(run$managed_backend_payload_sha256)) {
      bundle_id <- scoring_single_named_batch_cut(run, backend)
      if (is.null(bundle_id)) {
        batch_result_reference_error("Collect the original Batch before selecting a result cut.", run)
      }
    }
  }
  audit <- if (missing(bundle_id)) {
    scoring_batch_provenance(run, backend = backend, include_retries = include_retries,
                             progress = progress)
  } else {
    scoring_batch_provenance(run, bundle_id = bundle_id, backend = backend,
                             include_retries = include_retries, progress = progress)
  }
  if (!is.null(report_progress)) report_progress("Aggregating physical usage")
  usage <- batch_usage_rows(audit)
  if (!is.null(report_progress)) report_progress("Verified usage ready")
  usage
}

batch_usage_counters <- c("input_tokens", "output_tokens", "total_tokens", "cache_read_tokens",
                          "cache_write_tokens", "reasoning_tokens")

batch_usage_rows <- function(audit) {
  manifest <- audit$manifest
  invalid <- function(detail) {
    stop("Invalid verified Batch usage evidence: ", detail, ".", call. = FALSE)
  }
  text_field <- function(records, field) {
    vapply(records, function(record) {
      value <- record[[field]]
      if (is.null(value)) return(NA_character_)
      if (!result_string(value) || !nzchar(value)) invalid(field)
      value
    }, character(1))
  }

  members <- lapply(audit$members, `[[`, "preparation")
  jobs <- lapply(audit$jobs, `[[`, "preparation")
  member_key <- text_field(members, "member_key")
  request_uid <- text_field(members, "request_uid")
  attempt_id <- text_field(members, "attempt_id")
  shard_id <- text_field(members, "shard_id")
  job_shards <- text_field(jobs, "shard_id")
  job_index <- match(shard_id, job_shards)
  if (anyNA(c(member_key, request_uid, attempt_id, shard_id, job_shards, job_index)) ||
      anyDuplicated(member_key) || anyDuplicated(attempt_id) || anyDuplicated(job_shards)) {
    invalid("missing, mismatched or duplicate member or shard identity")
  }
  submission_id <- text_field(audit$jobs, "submission_id")[job_index]
  parent <- text_field(members, "parent_receipt_sha256")
  if (!all(vapply(members, function(member) "parent_receipt_sha256" %in% names(member), logical(1))) ||
      !all(vapply(parent[!is.na(parent)], result_sha256, logical(1)))) {
    invalid("retry lineage")
  }

  evidence <- lapply(audit$members, `[[`, "evidence")
  observed <- !vapply(evidence, is.null, logical(1))
  identity <- lapply(evidence, `[[`, "identity")
  observation_id <- text_field(identity, "observation_id")
  kind <- text_field(evidence, "kind")
  if (sum(observed) != manifest$cut$member_receipt_count ||
      anyNA(c(observation_id[observed], kind[observed], submission_id[observed])) ||
      anyDuplicated(observation_id[observed]) ||
      !identical(text_field(evidence[observed], "member_key"), member_key[observed])) {
    invalid("missing, mismatched or duplicate member receipt")
  }
  expected <- list(run_id = rep(manifest$run_id, sum(observed)), request_uid = request_uid[observed],
                   attempt_id = attempt_id[observed], submission_id = submission_id[observed])
  for (field in names(expected)) {
    if (!identical(text_field(identity[observed], field), expected[[field]])) {
      invalid(paste("receipt", field))
    }
  }

  usage <- lapply(evidence, `[[`, "usage")
  reported <- !vapply(usage, is.null, logical(1))
  usage_identity <- c(names(expected), "observation_id")
  for (field in usage_identity) {
    if (!identical(text_field(usage[reported], field), text_field(identity[reported], field))) {
      invalid(paste("usage", field))
    }
  }
  counts <- stats::setNames(lapply(batch_usage_counters, function(field) {
    vapply(usage, function(record) {
      if (is.null(record)) return(NA_real_)
      if (!field %in% names(record)) invalid(field)
      value <- record[[field]]
      if (is.null(value)) return(NA_real_)
      if (!result_count(value)) invalid(field)
      value
    }, numeric(1))
  }), batch_usage_counters)
  for (minutes in c("5m", "1h")) {
    field <- paste0("cache_creation.ephemeral_", minutes, "_input_tokens")
    counts[[paste0("cache_write_", minutes, "_tokens")]] <- vapply(usage, function(record) {
      if (!identical(record[["usage_source"]], "anthropic.messages.usage")) return(NA_real_)
      rows <- Filter(function(row) identical(row[["field"]], field), record[["breakdown"]])
      if (!length(rows)) return(NA_real_)
      value <- rows[[1L]][["value"]]
      if (length(rows) != 1L || !result_count(value) ||
          (!is.null(record[["cache_write_tokens"]]) && value > record[["cache_write_tokens"]])) {
        invalid(field)
      }
      as.numeric(value)
    }, numeric(1))
  }
  cost <- lapply(usage, `[[`, "reported_cost")
  estimates <- lapply(usage, `[[`, "estimated_cost")
  result_ids <- lapply(audit$members, function(member) {
    vapply(member[["result_ids"]], function(id) {
      if (!result_count(id) || id < 1 || id > manifest$cut$result_high_water_mark) {
        invalid("result identity")
      }
      id
    }, numeric(1))
  })
  n_results <- lengths(result_ids)
  result_member <- match(audit$results$attempt_id, attempt_id)
  if (any(n_results[!observed] > 0L) || anyDuplicated(unlist(result_ids, use.names = FALSE)) ||
      anyNA(result_member) || !identical(audit$results$request_uid, request_uid[result_member]) ||
      !identical(tabulate(result_member, nbins = length(members)), n_results)) {
    invalid("member result identities")
  }

  member_state <- kind
  member_state[!observed] <- ifelse(is.na(submission_id[!observed]), "no_accepted_job", "pending")
  data.frame(
    source_manifest_sha256 = rep(manifest$cut$source_manifest_sha256, length(members)),
    run_id = rep(manifest$run_id, length(members)), bundle_id = rep(manifest$bundle_id, length(members)),
    member_key = member_key, request_uid = request_uid, attempt_id = attempt_id,
    shard_id = shard_id, submission_id = submission_id, observation_id = observation_id,
    parent_receipt_sha256 = parent, member_state = member_state,
    n_results = n_results, result_ids = I(result_ids),
    provider_outcome = text_field(usage, "provider_outcome"),
    usage_provider = text_field(usage, "provider"),
    usage_endpoint = text_field(usage, "endpoint"),
    requested_model = text_field(usage, "requested_model"),
    usage_source = text_field(usage, "usage_source"),
    usage_semantics_version = vapply(usage, function(record) {
      version <- record[["semantics_version"]]
      if (is.null(version)) return(NA_integer_)
      if (!version %in% c(1L, 2L)) invalid("usage semantics")
      as.integer(version)
    }, integer(1)),
    as.data.frame(counts),
    reported_cost_amount = text_field(cost, "amount"),
    reported_cost_currency = text_field(cost, "currency"),
    reported_cost_source = text_field(cost, "source"),
    estimated_cost_amount = text_field(estimates, "amount"),
    estimated_cost_currency = text_field(estimates, "currency"),
    estimated_cost_source = text_field(estimates, "pricing_source"),
    estimated_cost_pricing_date = text_field(estimates, "pricing_date")
  )
}
