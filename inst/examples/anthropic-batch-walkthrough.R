# Anthropic Messages Batch in R or RStudio
# Open vignette("batch-workflows", package = "rubricLLM") for setup.
# Work in a private project and reopen that same project after restarting R.
# Source this file to load your essays and settings. Run the lines inside
# each relevant section separately. Sourcing makes no backend calls.
library(rubricLLM)

store <- "schoolyard-messages-batch"
coverage_backend <- NULL # One job uses the execution console. See the guide for waves.
advance_original_waves <- FALSE # Set TRUE for a wave run if you intend to submit later original jobs.
essays <- rubric_responses(data.frame(
  ID = c("001", "002", "003", "004"),
  text = c(
    "The puddle in the shade lasted longer. At lunch the puddle in the sun had dried.",
    "The soil by the fence was darker. I think it stayed damp because it got less sun.",
    "Some places in the schoolyard were wet.",
    "The ground near the drain dried first. We checked it twice before lunch."
  )
))
evidence_levels <- list(
  rubric_level("absent", "Gives no observation that supports the claim.", 0),
  rubric_level("emerging", "Gives a relevant observation with little detail.", 1),
  rubric_level("clear", "Gives a specific observation that supports the claim.", 2)
)
reasoning_levels <- list(
  rubric_level("absent", "Gives no link between the observation and claim.", 0),
  rubric_level("emerging", "Suggests a link but leaves part of it implicit.", 1),
  rubric_level("clear", "Explains how the observation supports the claim.", 2)
)
rubric <- rubric_spec("schoolyard", "Explain a schoolyard observation", list(
  rubric_trait("01", "Evidence", "Support the claim with a specific observation.", evidence_levels),
  rubric_trait("02", "Reasoning", "Explain how the observation supports the claim.", reasoning_levels)
))
spec <- scoring_spec(
  "anthropic", "messages", "claude-haiku-5-5", essays, rubric, capture = "full",
  generation = generation_spec(max_output_tokens = 4096L),
  execution = execution_spec("batch_native", grouping = "grouped",
                             explanations = TRUE, cache_policy = "off"),
  prompt = prompt_spec(structured_output = "native",
                       native_mechanism = "anthropic.messages.output_config.format")
)

## Plan, preview and prepare locally with the execution console
if (FALSE) {
  print_scoring_preflight(validate_scoring(spec))
  print_scoring_preflight(plan_scoring(spec))
  preview <- preview_scoring(spec, item_id = essays$ID[[1L]])
  cat(preview$data$text, "\n", sep = "") # Rendered prompt preview
  prepared <- prepare_scoring_batch(spec, store)
  print(prepared$batch$summary)
}

## Submit once with the original Anthropic account
if (FALSE) {
  # Sends the essays to Anthropic and can incur charges.
  submit_scoring_batch(store)
}

## Check status and collect from the same run
if (FALSE) {
  run <- read_scoring_run(store)
  print(scoring_status(run)$data$batch)
  # Contacts Anthropic to collect existing jobs. Repeat if still pending.
  collected <- collect_scoring_batch(run, wait_seconds = 1800, poll_interval_seconds = 60,
                                     advance_waves = advance_original_waves,
                                     save_reference = TRUE, progress = .Platform$OS.type == "unix")
  print(collected$data$batch)
  if (identical(collected$status, "partial")) {
    partial_ref <- attr(collected, "bundle_id")
    if (!is.null(partial_ref)) saveRDS(partial_ref, "schoolyard-original-partial.rds")
  }
}

## Review the settled original offline
if (FALSE) {
  run <- read_scoring_run(store)
  original <- scoring_batch_coverage(run, backend = coverage_backend)
  print(original$overall)
  print(original$by_trait)
  print(original$assessments[c("item_id", "trait_id", "primary_score", "explanation_available")])
  print(data.frame(planned_requests = original$planned_requests,
                   observed_attempts = original$usage_summary$n_observed_attempts))
  print(original$usage_summary$tokens, na.print = "unavailable")
}

## Optional timed retry for a selection that spans several follow-up jobs
# Use the JudgmentLLM #273 console listed as anthropic_retry_wait_backend in
# compatibility.json. Finish the original jobs and save the settled original
# cut before inspecting eligibility. Keep the store and original Anthropic key.
if (FALSE) {
  eligibility <- retry_scoring_batch(store, inspect = TRUE)
  print(eligibility)
  # Choose the intended eligible essays. This example selects all eligible essays.
  retry_ids <- unique(eligibility$item_id[eligibility$dispatch_ready])
  stopifnot(length(retry_ids) > 0L)
  saveRDS(retry_ids, "schoolyard-retry-essays.rds")

  # Authorizes new attempts that can incur charges. Run once to register.
  started <- retry_scoring_batch(store, item_ids = retry_ids)
  print(started$next_action)
}

if (FALSE) {
  # Reopen the saved IDs after restarting R. Use this timed step if the
  # registered selection spans several retry jobs. One job uses untimed retry.
  retry_ids <- readRDS("schoolyard-retry-essays.rds")
  waited <- retry_scoring_batch(store, item_ids = retry_ids, wait_seconds = 1800)
  print(waited$next_action)
  print(waited$data[c("selected_requests", "retried_requests", "successful_requests")])
  # 'retried_requests' counts accepted requests. 'ok' means terminal collection,
  # and 'successful_requests' can be lower than that accepted count.
  # Repeat the same timed call after a partial wait to continue the selection.
}

if (FALSE) {
  # Plain collection reads accepted jobs. Save the cut ID for offline reporting.
  combined <- collect_scoring_batch(store, save_reference = TRUE)
  combined_id <- attr(combined, "bundle_id")
  if (!is.null(combined_id)) saveRDS(combined_id, "schoolyard-combined-cut.rds")
}

if (FALSE) {
  original <- scoring_batch_coverage(store)
  combined_id <- readRDS("schoolyard-combined-cut.rds")
  cumulative <- scoring_batch_coverage(store, combined_id, include_retries = TRUE)
  print(original$overall)
  print(cumulative$overall)
  print(cumulative$usage_summary$tokens, na.print = "unavailable")
}
