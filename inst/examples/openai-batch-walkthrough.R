# An invented assessment: proposals for a school garden.
# Run each section in order. Keep the garden-batch directory between sessions.
# A compatible installed JudgmentLLM backend and the original account's
# configured OpenAI credential are needed for submission and advancement.
# Provider submission can incur charges; inspect your inputs and authorization.

## setup
library(rubricLLM)
store <- "garden-batch"
responses <- rubric_responses(data.frame(
  ID = c("g01", "g02", "g03", "g04"),
  text = c("Plant herbs near the entrance.",
           "Add a rain barrel so plants can be watered in dry weather.",
           "Make a garden path.",
           "Place a bench in the shade so visitors can rest.")
))
rubric <- rubric_spec("garden", "Garden proposal", list(
  rubric_trait("01", "Clarity", "Is the proposal clear?", c(low = 0, high = 5)),
  rubric_trait("02", "Reason", "Does the proposal give a reason?", c(low = 0, high = 5))
))
reference <- rubric_exemplar("example-01", "Add a water tap so gardeners can water seedlings.",
                            scores = c("01" = "high", "02" = "high"))
examples <- rubric_exemplars(list(reference), rubric, responses = responses)
spec <- scoring_spec(
  "openai", "responses", "gpt-6-luna", responses, rubric, exemplars = examples,
  capture = "full", generation = generation_spec(max_output_tokens = 300L),
  execution = execution_spec(mode = "batch_native", grouping = "grouped", cache_policy = "off"),
  prompt = prompt_spec(structured_output = "native",
                       native_mechanism = "openai.responses.text.format")
)
print_scoring_preflight(validate_scoring(spec))
print_scoring_preflight(plan_scoring(spec))
prepared <- prepare_scoring_batch(spec, store)
prepared$batch$summary

## submit
library(rubricLLM)
store <- "garden-batch"
submitted <- submit_scoring_batch(store)
scoring_status(store)

## partial
library(rubricLLM)
store <- "garden-batch"
partial <- collect_scoring_batch(store, wait_seconds = 3, poll_interval_seconds = 0.1,
                                 save_reference = TRUE, progress = TRUE)
partial_id <- attr(partial, "bundle_id")
# A wave collection can return a named cut. A single-job collection may not.
# Save the actual value, including NULL, for a later session.
saveRDS(partial_id, "garden-partial-id.rds")
if (!is.null(partial_id)) {
  summary(scoring_batch_provenance(store, partial_id))
} else {
  partial$status  # Keep collecting the original job until it settles.
}

## advance
library(rubricLLM)
store <- "garden-batch"
# Explicitly allow a bounded amount of work, including starting a later job.
resume_scoring_batch(store, max_io_steps = 256L)
scoring_status(store)

## collect_original
library(rubricLLM)
store <- "garden-batch"
original <- collect_scoring_batch(store, wait_seconds = 3, poll_interval_seconds = 0.1,
                                  save_reference = TRUE, progress = TRUE)

## select_retry
library(rubricLLM)
store <- "garden-batch"
# Inspect eligibility only after all original waves have settled and been saved.
eligibility <- retry_scoring_batch(store, inspect = TRUE)
eligibility
# Select an eligible essay, not a missing score. Repeat only after collection.
selected <- eligibility$item_id[eligibility$eligible][1L]
if (!is.na(selected)) saveRDS(selected, "garden-selected.rds")

## retry
library(rubricLLM)
store <- "garden-batch"
# After interruption, repeat this section with the same saved selection.
selected <- readRDS("garden-selected.rds")
retry_result <- retry_scoring_batch(store, item_ids = selected, progress = TRUE)
retry_result

## collect_retry
library(rubricLLM)
store <- "garden-batch"
resume_scoring_batch(store, max_io_steps = 256L)
collected <- collect_scoring_batch(store, wait_seconds = 3, poll_interval_seconds = 0.1,
                                  save_reference = TRUE, progress = TRUE)

## reopen
library(rubricLLM)
store <- "garden-batch"
run <- read_scoring_run(store)
scoring_status(run)
partial_id <- readRDS("garden-partial-id.rds")
if (!is.null(partial_id)) summary(scoring_batch_provenance(store, partial_id))
# This is the original settled cut, whether or not you chose to retry.
original <- scoring_batch_provenance(store)
original_scores <- as_score_table(original, layout = "wide", value = "primary_score")
original_usage <- scoring_batch_usage(store)
original_scores
summary(original)
original_usage

## coverage_single
# Optional: only for a supported single-original-job run. This describes the
# original settled cut; it does not reconcile any later retries.
library(rubricLLM)
store <- "garden-batch"
coverage <- scoring_batch_coverage(store)
coverage$overall

## reopen_retries
# Optional: only after collecting and saving a combined retry cut.
library(rubricLLM)
store <- "garden-batch"
final <- scoring_batch_provenance(store, include_retries = TRUE)
scores <- as_score_table(final, layout = "wide", value = "primary_score")
usage <- scoring_batch_usage(store, include_retries = TRUE)
scores
summary(final)
usage
