# The pinned fixture sets up the run. The installed R package reads the saved
# cuts through the ordinary credential-free console in this separate process.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
console <- args[[1L]]
submitted <- jsonlite::read_json(args[[2L]])
paths <- args[3:4]
fingerprint <- function(path) digest::digest(path, algo = "sha256", file = TRUE)
cut_hashes <- vapply(paths, fingerprint, "")
partial <- read_rubric_audit(paths[[1L]])
final <- read_rubric_audit(paths[[2L]])
stopifnot(identical(partial$verification, "not_verified"),
          identical(final$verification, "not_verified"),
          identical(partial$manifest$schema_version, 4L),
          identical(final$manifest$schema_version, 4L),
          identical(final$manifest$normalized_result_schema, 1L),
          length(partial$jobs) == 1L, identical(partial$jobs, final$jobs))

# Save the original accepted job as the R receipt, using the public CLI and
# V4 job record because the synthetic admission is owned by the fixture.
store <- submitted$artifacts$store
manifest <- submitted$artifacts$manifest
job <- partial$jobs[[1L]]
receipt <- list(schema_version = 1L, store = store, backend_version = "0.1.0a3",
                provider = "gemini", endpoint = "models.generate_content", model = "gemini-3.8-flash",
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
final_id <- final$manifest$bundle_id
verified <- scoring_batch_provenance(run, partial_id, backend = console)
stopifnot(identical(verified$verification, "verified"),
          identical(verified$manifest$bundle_id, partial_id),
          identical(verified$manifest$cut[names(partial$manifest$cut)], partial$manifest$cut),
          identical(verified$members, partial$members), identical(verified$results, partial$results),
          identical(partial$manifest$cut$member_receipt_count, 1L),
          identical(final$manifest$cut$member_receipt_count, 2L))

pending <- scoring_batch_usage(run, partial_id, backend = console)
settled <- scoring_batch_usage(store, final_id, backend = console)
results <- final$results
member <- match(results$attempt_id, settled$attempt_id)
scale <- data.frame(label = c("001", "middle", "top"), numeric_value = c(1, 2, 7))
stopifnot(
  nrow(pending) == 2L, nrow(settled) == 2L, nrow(results) == 4L,
  length(unique(results$task_id)) == 4L,
  length(unique(settled$request_uid)) == 2L, length(unique(settled$attempt_id)) == 2L,
  identical(pending$attempt_id, settled$attempt_id),
  identical(pending$observation_id[[2L]], settled$observation_id[[2L]]),
  identical(settled$submission_id, rep(job$submission_id, 2L)),
  identical(pending$member_state, c("pending", "response")),
  identical(settled$member_state, c("provider_error", "response")),
  identical(pending$n_results, c(0L, 2L)), identical(settled$n_results, c(2L, 2L)),
  identical(results$request_uid, settled$request_uid[member]),
  identical(pending$input_tokens, c(NA_real_, 7)), identical(settled$input_tokens, pending$input_tokens),
  identical(pending$output_tokens, c(NA_real_, 3)), identical(settled$output_tokens, pending$output_tokens),
  identical(settled$usage_source, c("unknown", "gemini.generate_content.usageMetadata")),
  all(is.na(settled$total_tokens)), all(is.na(settled$cache_read_tokens)),
  all(is.na(settled$reported_cost_amount)), all(is.na(results$input_tokens)),
  identical(results$item_id, rep(c("002", "001"), each = 2L)),
  identical(results$trait_id, rep(c("01", "02"), 2L)),
  identical(results$status, rep(c("complete", "errored"), each = 2L)),
  identical(results$category_label, c("top", "001", NA_character_, NA_character_)),
  identical(results$numeric_category_value, c(7, 1, NA_real_, NA_real_)),
  identical(results$primary_score_kind, c(rep("category_code", 2L), rep(NA_character_, 2L))),
  all(vapply(results$resolved_levels, identical, logical(1), scale)),
  all(vapply(results$probabilities, is.null, logical(1))),
  all(is.na(results$modal_category_label)), all(is.na(results$expected_value)),
  identical(vapply(paths, fingerprint, ""), cut_hashes), identical(fingerprint(receipt_path), receipt_hash)
)
cat("Installed Gemini V4 usage reconciled two member attempts with two partial and four final trait results.\n")
