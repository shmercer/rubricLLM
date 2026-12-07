# The pinned fixture owns the synthetic job. This process uses the ordinary
# installed console to reopen its registered cuts from the original store.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
console <- args[[1L]]
submitted <- jsonlite::read_json(args[[2L]])
paths <- args[3:4]
fingerprint <- function(path) digest::digest(path, algo = "sha256", file = TRUE)
cut_hashes <- vapply(paths, fingerprint, "")
partial <- read_rubric_audit(paths[[1L]])
settled <- read_rubric_audit(paths[[2L]])
stopifnot(
  identical(partial$verification, "not_verified"),
  identical(settled$verification, "not_verified"),
  identical(partial$manifest$schema_version, 3L),
  identical(settled$manifest$schema_version, 3L),
  identical(partial$manifest$normalized_result_schema, 1L),
  identical(settled$manifest$normalized_result_schema, 1L),
  length(partial$jobs) == 1L, identical(partial$jobs, settled$jobs),
  identical(partial$manifest$cut$member_receipt_count, 1L),
  identical(settled$manifest$cut$member_receipt_count, 2L)
)

# Capture the R receipt from the genuine submit envelope and the public
# audit's accepted job. The fixture controls never run through R.
store <- submitted$artifacts$store
manifest <- submitted$artifacts$manifest
job <- partial$jobs[[1L]]
receipt <- list(schema_version = 1L, store = store, backend_version = "0.1.0a3",
                provider = "anthropic", endpoint = "messages", model = "claude-sonnet-4-6",
                mode = "batch_native", run_id = submitted$run_id, run_status = submitted$run_status,
                outcome = "submitted", exit_status = 0L, category = NULL, retryable = NULL, counts = NULL,
                batch = list(manifest = manifest, manifest_sha256 = fingerprint(manifest),
                             summary = submitted$data$batch,
                             accepted_jobs = list(list(shard_id = job$preparation$shard_id,
                                                       submission_id = job$submission_id,
                                                       remote_id = job$remote_id))))
receipt_path <- file.path(store, "run-handle.json")
jsonlite::write_json(receipt, receipt_path, auto_unbox = TRUE, null = "null")
receipt_hash <- fingerprint(receipt_path)
run <- read_scoring_run(store)
partial_id <- partial$manifest$bundle_id
settled_id <- settled$manifest$bundle_id
stopifnot(!identical(partial_id, settled_id))
for (cut in list(partial, settled)) {
  id <- cut$manifest$bundle_id
  reopened <- scoring_batch_provenance(run, id, backend = console)
  stopifnot(
    identical(reopened$verification, "verified"),
    identical(reopened$manifest$bundle_id, id),
    identical(reopened$manifest$cut[names(cut$manifest$cut)], cut$manifest$cut),
    identical(reopened$jobs, cut$jobs), identical(reopened$members, cut$members),
    identical(reopened$results, cut$results),
    identical(reopened$provenance$run_status, "partial")
  )
}

earlier_usage <- scoring_batch_usage(run, partial_id, backend = console)
later_usage <- scoring_batch_usage(store, settled_id, backend = console)
results <- settled$results
member <- match(results$attempt_id, later_usage$attempt_id)
scale <- data.frame(label = c("001", "middle", "top"), numeric_value = c(1, 2, 7))
stopifnot(
  nrow(partial$results) == 2L, nrow(results) == 4L,
  length(unique(results$task_id)) == 4L,
  nrow(earlier_usage) == 2L, nrow(later_usage) == 2L,
  length(unique(later_usage$request_uid)) == 2L, length(unique(later_usage$attempt_id)) == 2L,
  identical(earlier_usage$attempt_id, later_usage$attempt_id),
  identical(earlier_usage$bundle_id, rep(partial_id, 2L)),
  identical(later_usage$bundle_id, rep(settled_id, 2L)),
  identical(later_usage$source_manifest_sha256, rep(run$batch$manifest_sha256, 2L)),
  identical(later_usage$submission_id, rep(job$submission_id, 2L)),
  is.na(earlier_usage$observation_id[[1L]]),
  all(!is.na(later_usage$observation_id)), length(unique(later_usage$observation_id)) == 2L,
  identical(earlier_usage$observation_id[[2L]], later_usage$observation_id[[2L]]),
  identical(earlier_usage$member_state, c("pending", "response")),
  identical(later_usage$member_state, c("provider_error", "response")),
  identical(earlier_usage$n_results, c(0L, 2L)), identical(later_usage$n_results, c(2L, 2L)),
  identical(results$request_uid, later_usage$request_uid[member]),
  identical(earlier_usage$input_tokens, c(NA_real_, 7)),
  identical(earlier_usage$output_tokens, c(NA_real_, 3)),
  identical(later_usage$input_tokens, earlier_usage$input_tokens),
  identical(later_usage$output_tokens, earlier_usage$output_tokens),
  identical(later_usage$provider_outcome, c("provider_failure", "completed")),
  identical(later_usage$usage_source, c("unknown", "anthropic.messages.usage")),
  all(is.na(later_usage[c("total_tokens", "cache_read_tokens", "cache_write_tokens",
                          "reasoning_tokens", "reported_cost_amount", "reported_cost_currency",
                          "reported_cost_source")])),
  all(is.na(results$input_tokens)), all(is.na(results$output_tokens)),
  identical(results$item_id, rep(c("002", "001"), each = 2L)),
  identical(results$trait_id, rep(c("01", "02"), 2L)),
  identical(results$status, rep(c("complete", "errored"), each = 2L)),
  identical(results$category_label, rep(c("middle", NA_character_), each = 2L)),
  identical(results$numeric_category_value, rep(c(2, NA_real_), each = 2L)),
  identical(results$primary_score_kind, rep(c("category_code", NA_character_), each = 2L)),
  all(vapply(results$resolved_levels, identical, logical(1), scale)),
  all(vapply(results$probabilities, is.null, logical(1))),
  all(is.na(results$modal_category_label)), all(is.na(results$expected_value)),
  identical(vapply(paths, fingerprint, ""), cut_hashes), identical(fingerprint(receipt_path), receipt_hash)
)
cat("Installed Anthropic V3 usage reconciled two member attempts with two earlier and four later trait results.\n")
