# Work through these sections in RStudio after installing the shared backend.
# The data are invented. Only send material approved for your provider account.
# Full capture retains prompts and responses locally. Keep those files private.

# In RStudio set lesson to "local" for network-free preparation and preview,
# "synthetic" for a complete mock rehearsal, or "reopen" in a fresh R session.
# Rscript researcher-scoring.R synthetic is equivalent to selecting "synthetic".
lesson <- intersect(commandArgs(trailingOnly = TRUE), c("local", "synthetic", "reopen"))
if (!length(lesson)) lesson <- "design"
study_path <- file.path(getwd(), "footbridge-rubric-study")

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
mode <- intersect(commandArgs(trailingOnly = TRUE), c("live", "bulk_live", "batch_native"))
if (!length(mode)) mode <- "live" # For a separate study, use "bulk_live" or "batch_native".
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
# A second task has its own rubric description and a separate saved original.
maintenance_task <- "How should our town maintain the bridge? Name one concrete action."
maintenance_responses <- data.frame(
  item_id = c("101", "102"),
  text = c("Replace broken boards before winter.", "Improve it as much as possible.")
)
maintenance_input <- rubricLLM::rubric_responses(maintenance_responses, id = "item_id")
maintenance_trait <- rubricLLM::rubric_trait(
  "reason", "Specific recommendation", paste(maintenance_task, "Judge how specific it is."), levels
)
maintenance_rubric <- rubricLLM::rubric_spec("maintenance", "Maintenance proposal", list(maintenance_trait))
prompt_ids <- c("bridge", "maintenance")

if (lesson == "local") {
  dir.create(study_path, mode = "0700", showWarnings = FALSE)
  original <- file.path(study_path, paste0(prompt_ids, "-", mode))
  maintenance <- rubricLLM::scoring_spec(
    "openai", "responses", "gpt-6-luna", maintenance_input, maintenance_rubric,
    prompt = rubricLLM::prompt_spec(structured_output = "native"),
    execution = rubricLLM::execution_spec(mode, explanations = TRUE),
    generation = rubricLLM::generation_spec(effort = "low", max_output_tokens = 4096L),
    capture = "full"
  )
  if (mode == "batch_native") {
    run <- rubricLLM::prepare_scoring_batch(spec, original[1])
    second <- rubricLLM::prepare_scoring_batch(maintenance, original[2])
    preview <- rubricLLM::preview_scoring(run, item_id = "010", prepared = TRUE)$data
    stopifnot(preview$preparation_run_id == run$run_id,
              length(preview$requests[[1]]$batch_member$member_key) == 1L)
  } else {
    run <- rubricLLM::prepare_scoring_live(spec, original[1])
    second <- rubricLLM::prepare_scoring_live(maintenance, original[2])
    preview <- rubricLLM::preview_scoring_live(run, item_id = "010", trait = "reason")
  }
  stopifnot(preview$availability == "exact")
  print(preview$requests[[1]]$payload_text)
  mapping <- data.frame(prompt_id = prompt_ids, mode = mode,
    run_id = c(run$run_id, second$run_id), reference = original, cut_id = NA_character_)
  utils::write.csv(mapping, file.path(study_path, "prepared-runs.csv"), row.names = FALSE)
}

## ---- execute
# These commands are intentionally shown for individual execution in RStudio.
# Read the full preview before submitting approved research data.
# rubricLLM::resume_scoring(run)       # Paid live or bulk-live
# rubricLLM::submit_scoring_batch(run) # Paid native Batch
#
# Reload prepared-runs.csv after restarting R and select the reference by prompt.
# prepared_runs <- utils::read.csv(file.path(study_path, "prepared-runs.csv"), colClasses = "character")
# reference <- prepared_runs$reference[prepared_runs$prompt_id == "bridge"]
# rubricLLM::scoring_status(reference) # Local
# collected <- rubricLLM::collect_scoring_batch(reference, wait_seconds = 30, save_reference = TRUE)
# rubricLLM::retry_scoring_batch(reference, inspect = TRUE) # Local eligibility
# batch_cut <- attr(collected, "bundle_id")
# scores <- rubricLLM::scoring_batch_coverage(reference, bundle_id = batch_cut)
# scores <- rubricLLM::read_scoring_live_results(reference)
# live_cut <- scores$provenance$bundle_id
# scores <- rubricLLM::read_scoring_live_results(reference, bundle_id = live_cut)
# Keep the chosen cut ID alongside the original reference in your study records.
# Explicit wave advancement or eligible retries may send paid work.

## ---- decisions
# Native Score reports a probability distribution. This route has no native
# Batch option or provider-generated explanations. The mock rehearsal below
# uses the same public saved-run and cut functions without a provider.
decisions <- rubricLLM::scoring_spec(
  "openai", "decisions", "gpt-6-luna", input, rubric, schema_version = 4L,
  execution = rubricLLM::execution_spec("live", request_grouping = list(mode = "single")),
  capture = "full"
)
# rubricLLM::preview_scoring(decisions, item_id = "010", prepared = TRUE)
# rubricLLM::score_responses(decisions, file.path(study_path, "native-score")) # Paid

## ---- synthetic-rehearsal
if (lesson == "synthetic") {
  dir.create(study_path, mode = "0700", showWarnings = FALSE)
  synthetic <- rubricLLM::scoring_spec("mock", "synthetic", "offline-live",
    input, rubric, schema_version = 4L, execution = rubricLLM::execution_spec("live"))
  synthetic_second <- rubricLLM::scoring_spec("mock", "synthetic", "offline-live",
    maintenance_input, maintenance_rubric, schema_version = 4L,
    execution = rubricLLM::execution_spec("live"))
  originals <- file.path(study_path, paste0(prompt_ids, "-synthetic"))
  first <- rubricLLM::score_responses(synthetic, originals[1])
  second <- rubricLLM::score_responses(synthetic_second, originals[2])
  cut_ids <- vapply(originals, rubricLLM::publish_scoring_results, "")
  mapping <- data.frame(prompt_id = prompt_ids, run_id = c(first$run_id, second$run_id),
                        reference = originals, cut_id = unname(cut_ids))
  utils::write.csv(mapping, file.path(study_path, "synthetic-runs.csv"), row.names = FALSE)
}

## ---- reopen
if (lesson %in% c("synthetic", "reopen")) {
  mapping <- utils::read.csv(file.path(study_path, "synthetic-runs.csv"), colClasses = "character")
  for (i in seq_len(nrow(mapping))) {
    scores <- rubricLLM::scoring_results(mapping$reference[i], handoff_sha256 = mapping$cut_id[i])
    stopifnot(identical(scores$handoff_sha256, mapping$cut_id[i]))
    long <- rubricLLM::as_score_table(scores)
    print(table(long$status, useNA = "ifany"))
    print(long[c("item_id", "trait_id", "attempt_id", "explanation", "primary_score")])
    print(rubricLLM::scoring_usage(scores))
    wide <- rubricLLM::as_score_table(scores, layout = "wide", value = "primary_score")
    wide$prompt_id <- mapping$prompt_id[i]
    utils::write.csv(wide, file.path(study_path, paste0(mapping$prompt_id[i], "-scores.csv")), row.names = FALSE)
  }
}
