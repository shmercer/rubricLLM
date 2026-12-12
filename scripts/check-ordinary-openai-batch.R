# Each phase runs in a fresh R session with the installed package.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "check-settled-batch.R"))
args <- commandArgs(trailingOnly = TRUE)
options(rubricllm.backend = args[[1L]])
root <- args[[2L]]
phase <- args[[3L]]
settled <- phase == "collect" && identical(args[4L], "settled")
case <- basename(root)
store <- file.path(root, "store")
prepared <- jsonlite::read_json(file.path(root, "prepared.json"))
run <- read_scoring_run(store)
stopifnot(identical(run$run_id, prepared$run_id), identical(run$batch$manifest_sha256, prepared$seal),
          !nzchar(Sys.getenv("OPENAI_API_KEY")))

fails_as <- function(expr, class) {
  failure <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(failure, class))
  invisible(failure)
}

if (phase %in% c("submit", "mismatch", "collect")) {
  Sys.setenv(OPENAI_API_KEY = "synthetic-batch-key", ANTHROPIC_API_KEY = "synthetic-unrelated")
}
if (phase == "submit-bounds") {
  claim <- file.path(store, ".batch-submit-attempted")
  for (bounds in list(list(deadline_seconds = 31), list(max_io_steps = 1025L))) {
    fails_as(do.call(submit_scoring_batch, c(list(run = run), bounds)),
             "rubricllm_scoring_batch_unsupported")
    stopifnot(!file.exists(claim), identical(read_scoring_run(store), run))
  }
} else if (phase == "changed-output") {
  path <- file.path(store, "scoring.json")
  changed <- jsonlite::read_json(path)
  stopifnot(identical(changed$prompt$structured_output, "native"))
  changed$prompt$structured_output <- "text"
  jsonlite::write_json(changed, path, auto_unbox = TRUE, null = "null")
  failure <- fails_as(submit_scoring_batch(run), "rubricllm_backend_protocol_error")
  stopifnot(identical(failure$command, "Batch configuration"),
            !file.exists(file.path(store, ".batch-submit-attempted")),
            identical(read_scoring_run(store), run))
} else if (phase == "submit") {
  if (case == "luna") {
    error <- fails_as(submit_scoring_batch(run), "rubricllm_backend_protocol_error")
    stopifnot(error$exit_status == 77L, identical(read_scoring_run(store)$outcome, "unknown"))
  } else {
    submitted <- submit_scoring_batch(run)
    stopifnot(identical(submitted, read_scoring_run(store)),
              identical(submitted$outcome, if (case == "terra") "submitted" else "partial"))
    if (case == "terra") {
      stopifnot(identical(submitted$batch$create_receipt$remote_id, "batch_1"),
                nchar(submitted$batch$create_proof_sha256) == 64L)
    }
  }
} else if (phase == "mismatch") {
  path <- file.path(store, "run-handle.json")
  original <- readBin(path, "raw", n = file.size(path))
  record <- jsonlite::read_json(path)
  record$batch$create_receipt$remote_id <- "batch_other"
  record$batch$accepted_jobs[[1L]]$remote_id <- "batch_other"
  changed_digest <- jsonlite::parse_json(rawToChar(original))
  changed_digest$batch$create_proof_sha256 <- strrep("0", 64L)
  tryCatch({
    for (tampered in list(record, changed_digest)) {
      jsonlite::write_json(tampered, path, auto_unbox = TRUE, null = "null")
      fails_as(collect_scoring_batch(store, api_key = 1L, progress = FALSE),
               "rubricllm_run_identity_error")
    }
  }, finally = writeBin(original, path))
  stopifnot(identical(read_scoring_run(store), run))
} else if (phase == "collect") {
  fails_as(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
  if (case == "unresolved") {
    fails_as(collect_scoring_batch(store, api_key = 1L, progress = FALSE),
             "rubricllm_run_identity_error")
    local <- scoring_status(store)$data$batch
    stopifnot(local$accepted_jobs == 0L, local$unresolved_operations == 1L,
              identical(read_scoring_run(store), run))
  } else {
    local <- scoring_status(store)$data$batch
    stopifnot(local$accepted_jobs == if (case == "luna") 0L else 1L)
    pending <- collect_scoring_batch(store, max_result_rows = 1L, progress = FALSE,
                                     save_reference = settled)
    stopifnot(identical(pending$status, "partial"))
    if (settled) check_partial_batch_reference(root, store, pending)
    result <- collect_scoring_batch(store, progress = FALSE, save_reference = settled)
    check_collected_batch_reference(store, result, settled)
    saved <- read_scoring_run(store)
    receipt <- saved$batch$create_receipt
    stopifnot(identical(result$status, "ok"), identical(result$run_status, "completed"),
              identical(result$data$create_proof_sha256, saved$batch$create_proof_sha256),
              identical(pending$data$create_proof_sha256, saved$batch$create_proof_sha256),
              identical(attr(result, "run"), saved), identical(saved$run_id, run$run_id),
              identical(saved$batch$manifest_sha256, run$batch$manifest_sha256),
              identical(saved$batch$accepted_jobs[[1L]]$remote_id, receipt$remote_id),
              identical(saved$batch$accepted_jobs[[1L]]$submission_id, receipt$instance_id),
              is.null(attr(result, "bundle_id")), is.null(saved$batch$accepted_bundle_id))
    if (case == "terra") stopifnot(identical(saved, run))
  }
} else if (phase == "settled-audit") {
  check_saved_batch_reference(root, store, args[[4L]], rows = 1L, input = 20, output = 10)
} else {
  stopifnot(phase == "audit")
  bundle_id <- args[[4L]]
  audit <- scoring_batch_provenance(run, bundle_id)
  usage <- scoring_batch_usage(run, bundle_id)
  expected <- prepared$outputs[[1L]]
  traits <- vapply(expected$scores, `[[`, "", "trait_id")
  labels <- vapply(expected$scores, `[[`, "", "category_label")
  explanations <- vapply(expected$explanations, `[[`, "", "text")
  rows <- audit$results
  order <- match(traits, rows$trait_id)
  receipt <- run$batch$create_receipt
  create <- Filter(function(x) identical(x$intent$kind, "create"), audit$operations)
  job <- run$batch$accepted_jobs[[1L]]
  stopifnot(identical(audit$verification, "verified"), audit$manifest$schema_version == 2L,
            identical(audit$manifest$bundle_id, bundle_id),
            identical(audit$manifest$cut$source_manifest_sha256, prepared$seal),
            length(audit$operations) == 2L, length(create) == 1L,
            identical(create[[1L]]$receipt[names(receipt)], receipt),
            nrow(rows) == length(traits), !anyNA(order), all(rows$status == "complete"),
            all(rows$model == run$model), all(rows$item_id == "essay_demo_001"),
            all(rows$run_id == run$run_id), all(rows$manifest_sha256 == prepared$seal),
            identical(rows$category_label[order], labels),
            identical(rows$numeric_category_value[order], as.numeric(labels)),
            identical(rows$explanation[order], explanations),
            all(vapply(rows$resolved_levels, function(levels) {
              identical(levels$label, c("0", "1", "2")) &&
                identical(levels$numeric_value, c(0, 1, 2))
            }, logical(1))),
            all(rows$primary_score_kind == "category_code"), all(is.na(rows$expected_value)),
            all(vapply(rows$probabilities, is.null, logical(1))),
            nrow(usage) == 1L, usage$n_results == length(traits), usage$member_state == "response",
            identical(usage$submission_id, job$submission_id),
            identical(unique(rows$attempt_id), usage$attempt_id),
            identical(unique(rows$request_uid), usage$request_uid),
            usage$input_tokens == 20, usage$output_tokens == 10, usage$total_tokens == 30,
            usage$reasoning_tokens == 2, is.na(usage$reported_cost_amount))
  cat(case, "verified", nrow(rows), "categorical results and one physical usage record\n")
}
if (phase %in% c("submit", "mismatch", "collect")) {
  stopifnot(Sys.getenv("OPENAI_API_KEY") == "synthetic-batch-key",
            Sys.getenv("ANTHROPIC_API_KEY") == "synthetic-unrelated")
}
