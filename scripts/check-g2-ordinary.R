# Run separate phases against the installed backend and a network-isolated
# synthetic OpenAI transport supplied by the managed R test driver.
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
phase <- args[[1L]]
store <- "g2-score-run"
model <- Sys.getenv("G2_FIXTURE_OPENAI_MODEL")
stopifnot(nzchar(model))
if (phase == "prepare") {
  data <- data.frame(id = c("0042", "0081"), essay = c("Add a bench by the entrance.",
                                                   "Plant a tree near the path."))
  inputs <- rubric_responses(data, id = "id", text = "essay")
  rubric <- rubric_spec("change", "Park proposals", list(
    rubric_trait("01", "Clarity", "Name a specific change.", c(low = 0, middle = 4)),
    rubric_trait("02", "Support", "Assess its stated reason.", c(low = 0, middle = 7))
  ))
  spec <- scoring_spec("openai", "responses", model, inputs, rubric, capture = "full",
    execution = execution_spec("bulk_live", cache_policy = "explicit", grouping = "grouped",
                               explanations = FALSE, concurrency = 1L),
    generation = generation_spec(max_output_tokens = 500L),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format",
                         cache_breakpoints = list(list(after = "output_instructions"))))
  checked <- validate_scoring(spec, progress = TRUE)
  stopifnot(checked$data$valid)
  run <- prepare_scoring_live(spec, store, progress = TRUE)
  stopifnot(identical(run$model, model))
  preview <- preview_scoring_live(run, "0042", progress = TRUE)
  stopifnot(identical(preview$availability, "exact"),
            identical(preview$model, model),
            any(vapply(preview$requests, function(request) {
              grepl("prompt_cache_breakpoint", request$payload_text, fixed = TRUE)
            }, logical(1))))
} else if (phase == "execute") {
  original <- read_scoring_run(store)
  first <- resume_scoring(original, max_new_requests = 1L, progress = TRUE)
  stopifnot(identical(first$run_id, original$run_id), identical(first$status, "partial"),
            identical(first$data$untouched_original_requests, 1L),
            identical(first$data$unresolved_submissions, 0L))
  final <- resume_scoring(store, progress = TRUE)
  stopifnot(identical(final$run_id, original$run_id), identical(final$run_status, "completed"))
} else {
  Sys.unsetenv("OPENAI_API_KEY")
  paths <- list_scoring_runs(".", progress = TRUE)
  store <- normalizePath(store, winslash = "/", mustWork = TRUE)
  stopifnot(store %in% paths$location)
  results <- read_scoring_live_results(store, progress = TRUE)
  usage <- scoring_usage(results)
  stopifnot(identical(sort(results$results$item_id), rep(c("0042", "0081"), each = 2L)),
            identical(unique(results$results$model), model), nrow(usage) == 2L,
            !anyDuplicated(usage$attempt_id))
  files <- export_scoring_results(store, "g2-score-export", progress = TRUE)
  exported <- read_rubric_results(files$results, files$export, progress = TRUE)
  stopifnot(identical(exported$results, results$results))
}
cat("Verified installed G2 rubric workflow phase", phase, "\n")
