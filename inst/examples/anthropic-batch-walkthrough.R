# Anthropic Messages Batch in R or RStudio
# Open vignette("batch-workflows", package = "rubricLLM") for setup.
# Work in a private project and reopen that same project after restarting R.
# Source this file to load your essays and settings. Run the lines inside
# each relevant section separately. Sourcing makes no backend calls.
library(rubricLLM)

store <- "rain-garden-messages-batch"
original_file <- paste0(store, "-original.rds")
selection_file <- paste0(store, "-retry-essays.rds")
cumulative_file <- paste0(store, "-cumulative.rds")
essays <- rubric_responses(data.frame(
  ID = c("001", "002", "003", "004"),
  text = c(
    "The planted basin slowed the runoff. After the same rain, the path beside it had half as much standing water as the path by the paved lot.",
    "Water collected in the basin for twenty minutes. I think the loose soil gave it time to soak in.",
    "The rain garden was wet after the storm.",
    "There was less water at the curb past the basin than at the curb before it. We measured both spots five minutes after the rain stopped."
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
rubric <- rubric_spec("rain_garden", "Use observations to explain what happened to runoff", list(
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

## Submit once with the configured Anthropic API key
if (FALSE) {
  # Sends the essays to Anthropic and can incur charges.
  submit_scoring_batch(store)
}

## Collect the original jobs with the API key used to submit them
if (FALSE) {
  run <- read_scoring_run(store)
  print(scoring_status(run)$data$batch)
  # Leave FALSE for this one-job study. For a larger wave run, TRUE authorizes
  # submission of later original jobs.
  # Advancing can send essays and incur charges.
  advance_original_waves <- FALSE
  collected <- collect_scoring_batch(
    run, advance_waves = advance_original_waves, save_reference = TRUE
  )
  print(collected$data$batch)
  print(collected$next_action)
}

## Save and review the verified settled original cut offline
if (FALSE) {
  run <- read_scoring_run(store)
  # This read requires a saved settled original cut from collection.
  original <- scoring_batch_coverage(run)
  stopifnot(identical(original$cut$selection, "saved_settled"))
  saveRDS(list(run_id = run$run_id, bundle_id = original$cut$bundle_id), original_file)
  print(original$overall)
  missing_scores <- original$assessments[is.na(original$assessments$primary_score), ]
  print(missing_scores[c("item_id", "trait_id")])
}

## Inspect verified expirations offline
if (FALSE) {
  run <- read_scoring_run(store)
  saved <- readRDS(original_file)
  stopifnot(identical(run$run_id, saved$run_id))
  eligibility <- retry_scoring_batch(run, inspect = TRUE)
  ready <- unique(eligibility$item_id[
    eligibility$reason == "verified_expiration" & eligibility$dispatch_ready
  ])
  print(eligibility[c("item_id", "reason", "dispatch_ready")])
}

## Save your choice offline after running the inspection section
if (FALSE) {
  if (!file.exists(selection_file)) {
    # Replace character() with the printed IDs you choose, for example c("001").
    retry_ids <- character()
    if (length(retry_ids)) {
      stopifnot(is.character(retry_ids), !anyDuplicated(retry_ids), all(retry_ids %in% ready))
      saveRDS(list(original = saved, item_ids = retry_ids), selection_file)
    }
  }
  if (file.exists(selection_file)) print(readRDS(selection_file)$item_ids)
}

## Explicitly retry the saved selection with the original Anthropic API key
if (FALSE) {
  run <- read_scoring_run(store)
  selection <- readRDS(selection_file)
  stopifnot(identical(run$run_id, selection$original$run_id))
  if (length(selection$item_ids)) {
    # Sends selected essays and can incur charges.
    retry <- retry_scoring_batch(run, item_ids = selection$item_ids)
    print(retry$next_action)
  }
}

## Collect the retry with the original API key and save the cumulative cut
if (FALSE) {
  run <- read_scoring_run(store)
  selection <- readRDS(selection_file)
  stopifnot(identical(run$run_id, selection$original$run_id))
  if (length(selection$item_ids)) {
    collected <- collect_scoring_batch(run, save_reference = TRUE)
    print(collected$next_action)
    combined <- attr(collected, "result_reference")
    if (identical(collected$status, "ok") && !is.null(combined) &&
        !identical(combined$bundle_id, selection$original$bundle_id)) {
      saveRDS(list(run_id = run$run_id, bundle_id = combined$bundle_id), cumulative_file)
    }
  }
}

## Reopen the saved cuts offline in a fresh R session
if (FALSE) {
  run <- read_scoring_run(store)
  saved <- readRDS(original_file)
  stopifnot(identical(run$run_id, saved$run_id))
  original <- scoring_batch_coverage(run, bundle_id = saved$bundle_id)
  original_audit <- scoring_batch_provenance(run, bundle_id = saved$bundle_id)
  original_scores <- as_score_table(original_audit, layout = "wide", value = "primary_score")
  print(original_scores)
  print(original$overall)
  print(original$usage_summary$n_observed_attempts)
  print(original$usage_summary$tokens, na.print = "unavailable")

  if (file.exists(cumulative_file)) {
    saved <- readRDS(cumulative_file)
    stopifnot(identical(run$run_id, saved$run_id))
    cumulative_audit <- scoring_batch_provenance(
      run, bundle_id = saved$bundle_id, include_retries = TRUE
    )
    cumulative_scores <- as_score_table(cumulative_audit, layout = "wide", value = "primary_score")
    print(cumulative_scores)
    # Use task-level cumulative coverage for a supported multi-job wave run.
    review_wave_coverage <- FALSE
    if (review_wave_coverage) {
      cumulative <- scoring_batch_coverage(run, bundle_id = saved$bundle_id, include_retries = TRUE)
      print(cumulative$overall)
    } else {
      attempts <- as_score_table(cumulative_audit)
      admitted <- attempts[attempts$selected_attempt & !is.na(attempts$primary_score), ]
      has_explanation <- !is.na(admitted$explanation) & nzchar(trimws(admitted$explanation))
      print(data.frame(planned_scores = original$overall$planned_scores,
                       admitted_scores = nrow(admitted),
                       missing_scores = original$overall$planned_scores - nrow(admitted),
                       requested_explanations = original$overall$requested_explanations,
                       available_explanations = sum(has_explanation)))
    }
    print(summary(cumulative_audit))
  }
}
