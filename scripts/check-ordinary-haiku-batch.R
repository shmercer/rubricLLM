# Run with the installed R package, the pinned console, and the upstream
# synthetic transport inside the installed-backend socket guard.
library(rubricLLM)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
study <- args[[2L]]
phase <- args[[3L]]
root <- args[[4L]]
audit_console <- args[[5L]]
case <- basename(root)
store <- file.path(root, "store")
receipt_hashes <- file.path(root, "receipt-hashes.txt")
stopifnot(!interactive(), Sys.getenv("ANTHROPIC_API_KEY") == "")
backend <- rubricllm_backend(console)

Sys.setenv(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key",
           OPENAI_API_KEY = "synthetic-haiku-unrelated")

original_hashes <- function(run) {
  receipt <- list.files(file.path(dirname(run$batch$manifest), "batch", "operations"),
                        pattern = "\\.json$", full.names = TRUE)
  stopifnot(length(receipt) == 1L,
            identical(jsonlite::read_json(receipt)[names(run$batch$create_receipt)],
                      run$batch$create_receipt))
  vapply(c(file.path(store, "run-handle.json"), receipt), digest::digest,
         "", algo = "sha256", file = TRUE, USE.NAMES = FALSE)
}

check_changed_identity <- function(check) {
  path <- file.path(store, "run-handle.json")
  original <- readBin(path, "raw", n = file.size(path))
  on.exit(writeBin(original, path))
  changed_receipt <- changed_job <- jsonlite::read_json(path)
  changed_receipt$batch$create_receipt$created_at <- "2030-01-01T00:00:00Z"
  changed_job$batch$accepted_jobs[[1L]]$shard_id <- "different-shard"
  for (changed in list(changed_receipt, changed_job)) {
    jsonlite::write_json(changed, path, auto_unbox = TRUE, null = "null")
    stopifnot(inherits(tryCatch(check(), error = identity), "rubricllm_backend_protocol_error"))
  }
}

trait_id <- "introductory_sentence"
if (phase == "submit") {
  fixture <- read_study_rubric(study)
  original <- fixture$rubric
  rubric <- rubric_spec(original$rubric_id, original$name,
                        original$traits[fixture$traits == trait_id], original$description)
  spec <- function(model = "claude-haiku-5-5", cap = 2048L, output = "native") {
    scoring_spec("anthropic", "messages", model,
      file.path(fixture$sources, "responses_demo.csv"), rubric, capture = "full",
      prompt = prompt_spec(file = file.path(fixture$sources, "prompts", "one_trait_score_only.txt"),
        structured_output = output, native_mechanism = "anthropic.messages.output_config.format",
        output_order = "together"),
      execution = execution_spec("batch_native", grouping = "independent",
        explanations = FALSE, cache_policy = "off"),
      generation = generation_spec(max_output_tokens = cap))
  }
  unsupported <- function(prepared) {
    stopifnot(inherits(tryCatch(submit_scoring_batch(prepared, backend), error = identity),
                      "rubricllm_scoring_batch_unsupported"))
  }
  if (case == "normal") {
    unsupported(prepare_scoring_batch(spec("claude-sonnet-5-5"), file.path(root, "sonnet"), backend))
    unsupported(prepare_scoring_batch(spec(cap = 2049L), file.path(root, "over-cap"), backend))
    unsupported(prepare_scoring_batch(spec(output = "text"), file.path(root, "text"), backend))
  }

  prepared <- prepare_scoring_batch(spec(), store, backend)
  stopifnot(identical(prepared$outcome, "prepared"), !length(prepared$batch$accepted_jobs),
            scoring_status(prepared, backend)$data$batch$accepted_jobs == 0L,
            inherits(tryCatch(collect_scoring_batch(prepared, backend), error = identity),
                     "rubricllm_run_identity_error"))
  run <- tryCatch(submit_scoring_batch(prepared, backend), error = identity)
  if (case != "normal") {
    saved <- read_scoring_run(store)
    snapshot <- scoring_status(store, backend)$data$batch
    stopifnot(identical(saved$run_id, prepared$run_id),
              identical(saved$batch$manifest_sha256, prepared$batch$manifest_sha256),
              is.null(saved$batch$create_receipt),
              snapshot$accepted_jobs == as.integer(case == "projected"))
    if (case == "unknown") {
      stopifnot(identical(saved, run), identical(saved$outcome, "partial"),
                snapshot$unresolved_operations == 1L)
    } else if (case == "publication_error") {
      stopifnot(inherits(run, "rubricllm_backend_command_error"),
                identical(run$exit_status, 1L), identical(run$category, "execution"),
                identical(run$response$data$batch$accepted_jobs, 0L),
                identical(run$run, saved), identical(saved$outcome, "failed"),
                identical(saved$batch$accepted_jobs, list()),
                is.null(saved$batch$accepted_bundle_id),
                snapshot$unresolved_operations == 1L)
      cat("Submit returned a typed storage error and saved an empty job list.\n")
    } else {
      stopifnot(inherits(run, "rubricllm_backend_protocol_error"),
                identical(run$exit_status, 77L), identical(saved$outcome, "unknown"))
    }
    quit(save = "no")
  }
  if (inherits(run, "error")) stop(run)
  receipt <- run$batch$create_receipt
  job <- run$batch$accepted_jobs[[1L]]
  stopifnot(identical(run, read_scoring_run(store)), identical(run$outcome, "submitted"),
            identical(run$run_id, prepared$run_id),
            identical(run$batch$manifest_sha256, prepared$batch$manifest_sha256),
            identical(job$submission_id, receipt$instance_id),
            identical(job$remote_id, receipt$remote_id), identical(receipt$outcome, "accepted"))
  writeLines(original_hashes(run), receipt_hashes)
  cat("Installed public R preserved the accepted Haiku create acknowledgment and v3 job identity.\n")
} else {
  run <- read_scoring_run(store)
  stopifnot(inherits(tryCatch(submit_scoring_batch(store, backend), error = identity),
                     "rubricllm_batch_submission_state_error"))
  if (case == "unknown") {
    refused <- tryCatch(collect_scoring_batch(store, backend, progress = FALSE), error = identity)
    snapshot <- scoring_status(store, backend)$data$batch
    stopifnot(inherits(refused, "rubricllm_run_identity_error"),
              identical(read_scoring_run(store), run), is.null(run$batch$create_receipt),
              snapshot$unresolved_operations == 1L, snapshot$accepted_jobs == 0L)
    cat("Fresh R kept unknown acceptance blocked.\n")
    quit(save = "no")
  }
  if (case == "normal") {
    stopifnot(identical(original_hashes(run), readLines(receipt_hashes)),
              scoring_status(store, backend)$data$batch$accepted_jobs == 1L,
              inherits(tryCatch(collect_scoring_batch(store, backend, max_result_rows = 129L),
                                error = identity), "rubricllm_scoring_batch_unsupported"))
    wrong_key <- tryCatch(collect_scoring_batch(store, backend, api_key = "synthetic-replaced-key",
                                               progress = FALSE), error = identity)
    stopifnot(inherits(wrong_key, "rubricllm_backend_command_error"),
              identical(wrong_key$category, "validation"))
    check_changed_identity(function() collect_scoring_batch(store, backend))
    pending <- collect_scoring_batch(store, backend, max_result_rows = 1L, progress = FALSE)
    stopifnot(identical(pending$status, "partial"), identical(attr(pending, "exit_status"), 3L),
              identical(attr(pending, "run"), run), pending$data$batch$accepted_jobs == 1L)
    finished <- collect_scoring_batch(store, backend, max_result_rows = 1L, progress = FALSE)
    stopifnot(identical(original_hashes(run), readLines(receipt_hashes)))
  } else {
    finished <- collect_scoring_batch(store, backend, progress = FALSE)
    recovered <- attr(finished, "run")
    stopifnot(identical(run$run_id, recovered$run_id),
              identical(run$batch$manifest_sha256, recovered$batch$manifest_sha256),
              is.null(run$batch$create_receipt),
              identical(recovered$outcome, "submitted"))
    run <- recovered
    original_hashes(run)
  }
  receipt <- run$batch$create_receipt
  job <- run$batch$accepted_jobs[[1L]]
  stopifnot(identical(finished$status, "ok"), identical(finished$run_status, "completed"),
            identical(attr(finished, "run"), run), finished$data$batch$missing_members == 0L,
            identical(read_scoring_run(store), run))

  bundle_id <- attr(finished, "bundle_id")
  options(rubricllm.backend = audit_console)
  if (case == "normal") {
    incompatible <- tryCatch(scoring_batch_provenance(store, bundle_id, backend), error = identity)
    stopifnot(inherits(incompatible, "rubricllm_scoring_batch_unsupported"),
              grepl("installed build identity", conditionMessage(incompatible), fixed = TRUE))
    check_changed_identity(function() scoring_batch_provenance(store, bundle_id))
    stopifnot(identical(original_hashes(run), readLines(receipt_hashes)))
  }
  audit <- scoring_batch_provenance(store, bundle_id)
  usage <- scoring_batch_usage(store, bundle_id, audit_console)
  result <- audit$results
  stopifnot(identical(audit$verification, "verified"), audit$manifest$schema_version == 3L,
            identical(audit$manifest$cut$source_manifest_sha256, run$batch$manifest_sha256),
            identical(audit$jobs[[1L]]$submission_id, job$submission_id),
            identical(audit$jobs[[1L]]$remote_id, job$remote_id),
            identical(audit$operations[[1L]]$receipt[names(receipt)], receipt),
            nrow(result) == 1L, identical(result$run_id, run$run_id),
            identical(result$item_id, "essay_demo_001"), identical(result$trait_id, trait_id),
            identical(result$category_label, "2"), result$primary_score == 2,
            identical(result$primary_score_kind, "category_code"),
            is.null(result$probabilities[[1L]]), is.na(result$expected_value),
            nrow(usage) == 1L, identical(usage$submission_id, job$submission_id),
            identical(usage$attempt_id, result$attempt_id), usage$n_results == 1L,
            usage$input_tokens == 7, usage$output_tokens == 3, is.na(usage$total_tokens),
            is.na(usage$reported_cost_amount))
  cat(case, "fresh R collected the original Haiku job and verified its exact receipt, score and usage.\n")
}
