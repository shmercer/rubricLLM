# Work through these sections in RStudio after installing the shared backend.
# The data are invented. Only send material approved for your provider account.
# Full capture retains prompts and responses locally. Keep those files private.

## ---- materials
task <- "Should our town keep the footbridge? State a position and give a reason."
responses <- data.frame(
  item_id = c("010", "001"),
  text = c("Keep the bridge. Pupils cross it to get to school.",
           "Keep the bridge. It is good for our town.")
)
# For your data, import the ID and text columns as character. Leading zeros matter.
input <- rubricLLM::rubric_responses(responses, id = "item_id")
levels <- list(
  rubricLLM::rubric_level("Missing", "Gives no reason.", 0),
  rubricLLM::rubric_level("General", "Gives a vague reason.", 1),
  rubricLLM::rubric_level("Specific", "Identifies a concrete benefit.", 2)
)
reason <- rubricLLM::rubric_trait("reason", "Supporting reason",
                                  paste(task, "Judge the specificity of the reason."), levels)
rubric <- rubricLLM::rubric_spec("bridge", "Footbridge proposal", list(reason))
rubricLLM::as_rubric_table(rubric)

## ---- design
# Add a second trait, or subset responses and traits here to run a pilot.
# position <- rubricLLM::rubric_trait("position", "Position",
#   "Is the change stated clearly?", c(Unclear = 0, Clear = 1))
# rubric <- rubricLLM::add_rubric_trait(rubric, position)
# Use grouping = "grouped" in execution_spec() to score both traits together.
# input <- rubricLLM::rubric_responses(responses[1L, , drop = FALSE], id = "item_id")
# With grouped scoring, several traits share one model request.
reference <- rubricLLM::rubric_exemplar(
  "reference-01", "Keep the bridge so people can walk to the clinic.",
  scores = c(reason = "Specific"), rationales = c(reason = "Names a specific destination.")
)
examples <- rubricLLM::rubric_exemplars(list(reference), rubric, responses = input)
mode <- "live" # For a separate study, use "bulk_live" or "batch_native".
run_dir <- paste0("bridge-scores-", mode)
spec <- rubricLLM::scoring_spec(
  "openai", "responses", "gpt-6-luna", input, rubric,
  prompt = rubricLLM::prompt_spec(structured_output = "native"),
  execution = rubricLLM::execution_spec(mode, grouping = "independent",
                                        explanations = TRUE, cache_policy = "off"),
  generation = rubricLLM::generation_spec(effort = "low", max_output_tokens = 4096L),
  exemplars = examples, capture = "full"
)
summary(input)
spec

## ---- prepare
# Local only. For live or bulk-live, inspect the exact saved request.
# run <- rubricLLM::prepare_scoring_live(spec, run_dir = run_dir)
# utils::write.csv(data.frame(prompt_id = "bridge", run_id = run$run_id, reference = run$store),
#                  "bridge-prompt-map.csv", row.names = FALSE)
# rubricLLM::preview_scoring_live(run, item_id = "010", trait = "reason")$requests[[1]]$payload_text
#
# For Batch, set mode to batch_native above and prepare the separate study.
# preview <- rubricLLM::preview_scoring(spec, item_id = "010", prepared = TRUE)
# preview$data$requests[[1]]$body
# run <- rubricLLM::prepare_scoring_batch(spec, run_dir = run_dir)
#
# Expect one assessment per response and trait. Read the actual request
# for the task instructions, rubric, rated example, and output fields.

## ---- execute
# Paid, deliberately uncomment only the selected execution call.
# rubricLLM::resume_scoring(run)          # Live or managed bulk-live
# rubricLLM::submit_scoring_batch(run)    # Native Batch, asynchronous
#
# Local status after restart:
# rubricLLM::list_scoring_runs(path = getwd())
# rubricLLM::scoring_status(run_dir)
#
# Provider reads of accepted Batch work. This call submits no new originals.
# collected <- rubricLLM::collect_scoring_batch(run_dir, wait_seconds = 30,
#                                               save_reference = TRUE)
# attr(collected, "bundle_id")
# Wave advancement and eligible retries can send new paid work. Keep default
# collection for accepted jobs and inspect eligible groups before a retry.
# rubricLLM::retry_scoring_batch(run_dir, inspect = TRUE)
#
# In a fresh session reopen the same exact cut. Keep its ID in study records.
# scores <- rubricLLM::read_scoring_live_results(run_dir, bundle_id = saved_bundle_id)
# scores <- rubricLLM::scoring_batch_coverage(run_dir, bundle_id = saved_bundle_id)
# if (inherits(scores, "rubric_batch_coverage")) scores$overall else scores$coverage$overall
# long <- rubricLLM::as_score_table(scores)
# table(long$status, useNA = "ifany")
# head(long[c("item_id", "trait_id", "attempt_id", "explanation", "primary_score")])
# usage <- if (inherits(scores, "rubric_batch_coverage")) scores$usage else rubricLLM::scoring_usage(scores)
# head(usage)
# wide <- rubricLLM::as_score_table(scores, layout = "wide", value = "primary_score")
# utils::write.csv(wide, "bridge-scores.csv", row.names = FALSE)

## ---- decisions
# Optional native Decisions Score uses a native probability distribution and
# a separate specification. Provider-generated explanations and native Batch
# are unavailable on this route.
decisions <- rubricLLM::scoring_spec(
  "openai", "decisions", "gpt-6-luna", input, rubric, schema_version = 4L,
  execution = rubricLLM::execution_spec("live", request_grouping = list(mode = "single")),
  capture = "full"
)
# rubricLLM::preview_scoring(decisions, item_id = "010", prepared = TRUE)
# rubricLLM::score_responses(decisions, "bridge-native-score", recovery_safe = TRUE) # Paid
# rubricLLM::publish_scoring_results("bridge-native-score")  # Local publication
# native <- rubricLLM::scoring_results("bridge-native-score")
# rubricLLM::as_probability_table(native)
# rubricLLM::scoring_usage(native)
