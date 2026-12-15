library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
phase <- args[[2L]]
store <- "run"
key <- "synthetic-gemini-developer-original"

if (phase == "prepare") {
  model <- args[[3L]]
  items <- lapply(sprintf("%03d", 1:3), function(id) {
    jsonlite::toJSON(list(schema_version = 1L, item_id = id, text = "Synthetic passage."),
                     auto_unbox = TRUE)
  })
  writeLines(unlist(items), "items.jsonl")
  rubric <- rubric_spec("001", "Fixture", lapply(c("01", "02"), function(id) {
    rubric_trait(id, paste("Trait", id), "Evidence",
                 list(rubric_level("00", "Basic", 1), rubric_level("01", "Strong", 7)))
  }))
  spec <- scoring_spec(
    "gemini", "models.generate_content", model, "items.jsonl", rubric,
    prompt = prompt_spec(structured_output = "native",
                         native_mechanism = "gemini.generate_content.response_json_schema"),
    generation = generation_spec(max_output_tokens = 2048L),
    execution = execution_spec(mode = "batch_native", grouping = "grouped", explanations = TRUE),
    capture = "full"
  )
  run <- prepare_scoring_batch(spec, store, gemini_stream_result_file = TRUE)
  sealed <- jsonlite::read_json(run$batch$manifest)
  stopifnot(identical(sealed$schema_version, 19L),
            identical(sealed$max_result_file_bytes, 8388608L),
            identical(sealed$batch_member_count, 3L),
            identical(scoring_status(store)$data$batch$accepted_jobs, 0L))
} else if (phase == "submit") {
  prepared <- read_scoring_run(store)
  run <- submit_scoring_batch(store, api_key = key)
  stopifnot(length(run$batch$accepted_jobs) == 1L,
            identical(run$batch$manifest_sha256, prepared$batch$manifest_sha256))
  jsonlite::write_json(run$batch$accepted_jobs, "original-jobs.json", auto_unbox = TRUE)
} else if (phase == "interrupted") {
  error <- tryCatch(collect_scoring_batch(store, api_key = key,
                                        gemini_retry_download = args[[3L]] == "explicit"),
                    error = identity)
  stopifnot(inherits(error, "rubricllm_backend_protocol_error"),
            identical(error$exit_status, 73L), error$command == "batch collect",
            identical(error$run$batch$accepted_jobs, jsonlite::read_json("original-jobs.json")))
} else if (phase == "paused") {
  invalid <- tryCatch(
    collect_scoring_batch(store, api_key = key, gemini_retry_download = TRUE, wait_seconds = 1),
    error = identity
  )
  stopifnot(grepl("one collection pass", conditionMessage(invalid), fixed = TRUE))
  result <- collect_scoring_batch(store, api_key = key, save_reference = TRUE)
  stopifnot(result$status == "partial",
            "collection_retry_download_required" %in% result$data$collection$codes,
            grepl("gemini_retry_download = TRUE", result$error$message, fixed = TRUE),
            is.null(attr(result, "result_reference")),
            !file.exists(file.path(store, "rubricllm-batch-result-reference.json")))
  bundle <- attr(result, "bundle_id")
  stopifnot(is.character(bundle), nchar(bundle) == 64L)
  if (!file.exists("original-cut.txt")) writeLines(bundle, "original-cut.txt")
} else if (phase == "denied") {
  result <- tryCatch(collect_scoring_batch(
    store, api_key = if (args[[3L]] == "credential") "synthetic-replacement" else key,
    gemini_retry_download = TRUE
  ), error = identity)
  stopifnot(inherits(result, "rubricllm_backend_command_error"),
            result$category == "validation")
} else if (phase == "budget") {
  result <- collect_scoring_batch(store, api_key = key, gemini_retry_download = TRUE,
                                  max_io_steps = 20L)
  stopifnot(result$status == "partial",
            "collection_budget_unfit" %in% result$data$collection$codes)
} else if (phase == "recover") {
  result <- collect_scoring_batch(store, api_key = key, gemini_retry_download = TRUE,
                                  save_reference = TRUE)
  stopifnot(result$status == "ok", identical(result$data$collection$pending_sources, 0L),
            identical(attr(result, "run")$batch$accepted_jobs,
                      jsonlite::read_json("original-jobs.json")),
            identical(attr(result, "result_reference")$bundle_id, attr(result, "bundle_id")))
  writeLines(attr(result, "bundle_id"), "final-cut.txt")
} else if (phase == "reopen") {
  original <- scoring_batch_provenance(store, readLines("original-cut.txt"))
  audit <- scoring_batch_provenance(store)
  reopened <- scoring_batch_provenance(store, readLines("final-cut.txt"))
  usage <- scoring_batch_usage(store)
  scores <- as_score_table(audit)
  stopifnot(!nzchar(Sys.getenv("GOOGLE_API_KEY")), !nzchar(Sys.getenv("GEMINI_API_KEY")),
            nrow(original$results) == 0L, all(scoring_batch_usage(store,
              readLines("original-cut.txt"))$member_state == "pending"),
            identical(audit$results, reopened$results),
            identical(audit$manifest, reopened$manifest),
            nrow(audit$results) == 6L, nrow(scores) == 6L,
            setequal(audit$results$item_id, c("001", "002", "003")),
            all(audit$results$status == "complete"),
            all(audit$results$primary_score[audit$results$trait_id == "01"] == 7),
            all(audit$results$primary_score[audit$results$trait_id == "02"] == 1),
            all(grepl("Synthetic evidence", audit$results$explanation, fixed = TRUE)),
            nrow(usage) == 3L, anyDuplicated(usage$observation_id) == 0L,
            all(usage$n_results == 2L), sum(usage$total_tokens) == 3780L,
            identical(sort(usage$cache_read_tokens, na.last = TRUE), c(0, 0, NA_real_)))
  print(summary(audit))
} else {
  stop("Unknown acceptance phase")
}
