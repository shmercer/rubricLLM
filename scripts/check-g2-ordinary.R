# Run separate phases against the installed backend and a network-isolated
# synthetic provider transport supplied by the managed R test driver.
stopifnot(identical(Sys.getenv("G2_OFFLINE_R_FIXTURE"), "true"))
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, args[[1L]] %in% c("prepare", "execute", "reopen"))
library(rubricLLM)
console <- normalizePath(Sys.getenv("MANAGED_R_CONSOLE"), mustWork = TRUE)
stopifnot(basename(console) == if (.Platform$OS.type == "windows") "judgmentllm.exe" else "judgmentllm")
options(rubricllm.backend = NULL)
Sys.unsetenv("RUBRICLLM_BACKEND")
fallback <- Sys.getenv("G2_FIXTURE_FALLBACK_CONSOLE")
paths <- c(if (nzchar(fallback)) dirname(normalizePath(fallback, mustWork = TRUE)),
           dirname(console), Sys.getenv("PATH"))
Sys.setenv(PATH = paste(paths, collapse = .Platform$path.sep))
stopifnot(identical(rubricllm_backend(managed = TRUE)$executable, console))
setup <- check_setup(quiet = TRUE, details = TRUE)
stopifnot(identical(setup$build$status, "verified"),
          identical(normalizePath(setup$backend$executable), console))
phase <- args[[1L]]
store <- "g2-score-run"
gemini_mode <- Sys.getenv("G2_FIXTURE_GEMINI_MODE")
stopifnot(gemini_mode %in% c("", "live", "bulk_live", "batch_native"))
gemini <- nzchar(gemini_mode)
batch <- identical(gemini_mode, "batch_native")
model <- if (gemini) "gemini-compatible-synthetic-vnext" else Sys.getenv("G2_FIXTURE_OPENAI_MODEL")
stopifnot(nzchar(model))

check_cache <- function(status) {
  cache <- status$data$gemini_cache_usage
  stopifnot(cache$create_intents == 1L, cache$confirmed_resources == 1L,
            cache$unresolved_creates == 0L, cache$rejected_creates == 0L,
            is.null(cache$actual_charge_usd))
}

if (phase == "prepare") {
  data <- data.frame(id = c("0042", "0081"), essay = c("Add a bench by the entrance.",
                                                   "Plant a tree near the path."))
  inputs <- rubric_responses(data, id = "id", text = "essay")
  rubric <- rubric_spec("change", "Park proposals", list(
    rubric_trait("01", "Clarity", "Name a specific change.", c(low = 0, middle = 4, top = 6)),
    rubric_trait("02", "Support", "Assess its stated reason.", c(low = 0, middle = 7, "001" = 9))
  ))
  provider <- if (gemini) "gemini" else "openai"
  endpoint <- if (gemini) "models.generate_content" else "responses"
  native <- if (gemini) "gemini.generate_content.response_json_schema" else "openai.responses.text.format"
  mode <- if (gemini) gemini_mode else "bulk_live"
  prompt <- if (gemini) {
    prompt_spec(structured_output = "native", native_mechanism = native,
                cache_breakpoints = list(list(after = "assessment")),
                gemini_cache_ttl_seconds = if (batch) 93600L else 3600L,
                gemini_cache_max_creates = 1L)
  } else {
    prompt_spec(structured_output = "native", native_mechanism = native,
                cache_breakpoints = list(list(after = "output_instructions")))
  }
  execution <- if (mode == "bulk_live") {
    execution_spec(mode, cache_policy = "explicit", grouping = "grouped",
                   explanations = FALSE, concurrency = 1L)
  } else execution_spec(mode, cache_policy = "explicit", grouping = "grouped", explanations = FALSE)
  spec <- scoring_spec(provider, endpoint, model, inputs, rubric, capture = "full",
    execution = execution, generation = generation_spec(max_output_tokens = 500L), prompt = prompt)
  checked <- validate_scoring(spec, progress = TRUE)
  stopifnot(checked$data$valid)
  run <- if (batch) prepare_scoring_batch(spec, store, max_job_requests = 1L, progress = TRUE) else
    prepare_scoring_live(spec, store, progress = TRUE)
  stopifnot(identical(run$model, model))
  preview <- if (batch) preview_scoring(spec, "0042", prepared = TRUE, progress = TRUE)$data else
    preview_scoring_live(run, "0042", progress = TRUE)
  stopifnot(identical(preview$availability, "exact"), identical(preview$model, model))
  if (gemini) {
    stopifnot(length(preview$requests) == 1L,
              identical(preview$requests[[1L]]$gemini_named_cache$final_provider_wire,
                        "deferred_until_cache_binding"))
  } else {
    stopifnot(grepl("prompt_cache_breakpoint", preview$requests[[1L]]$payload_text, fixed = TRUE))
  }
  if (batch) stopifnot(scoring_status(run)$data$batch$accepted_jobs == 0L)
} else if (phase == "execute") {
  original <- read_scoring_run(store)
  if (batch) {
    submitted <- submit_scoring_batch(original, progress = TRUE)
    stopifnot(identical(submitted$run_id, original$run_id), scoring_status(store)$data$batch$accepted_jobs == 2L)
    final <- collect_scoring_batch(store, wait_seconds = 10, save_reference = TRUE, progress = TRUE)
  } else {
    first <- resume_scoring(original, max_new_requests = 1L, progress = TRUE)
    stopifnot(identical(first$run_id, original$run_id), identical(first$status, "partial"),
              identical(first$data$untouched_original_requests, 1L),
              identical(first$data$unresolved_submissions, 0L))
    final <- resume_scoring(store, progress = TRUE)
  }
  stopifnot(identical(final$run_id, original$run_id), identical(final$run_status, "completed"))
  if (gemini) check_cache(scoring_status(store))
} else {
  Sys.unsetenv(c("OPENAI_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY"))
  paths <- list_scoring_runs(".", progress = TRUE)
  store <- normalizePath(store, winslash = "/", mustWork = TRUE)
  stopifnot(store %in% paths$location)
  if (gemini) check_cache(scoring_status(store))
  if (batch) {
    results <- scoring_batch_coverage(store, progress = TRUE)
    usage <- results$usage
  } else {
    results <- read_scoring_live_results(store, progress = TRUE)
    usage <- scoring_usage(results)
  }
  stopifnot(identical(sort(results$results$item_id), rep(c("0042", "0081"), each = 2L)),
            identical(unique(results$results$model), model), nrow(usage) == 2L,
            !anyDuplicated(usage$attempt_id))
  if (!batch) {
    files <- export_scoring_results(store, "g2-score-export", progress = TRUE)
    exported <- read_rubric_results(files$results, files$export, progress = TRUE)
    stopifnot(identical(exported$results, results$results))
  }
}
cat("Verified installed G2 rubric workflow phase", phase, "\n")
