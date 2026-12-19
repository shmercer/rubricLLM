# Edit in a private RStudio project. Sourcing defines the workflow.
library(rubricLLM)

provider <- "openai" # "anthropic" or "gemini"
route <- switch(provider,
  openai = c("responses", "gpt-6-luna", "openai.responses.text.format"),
  anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
  gemini = c("models.generate_content", "gemini-3.5-flash-lite",
             "gemini.generate_content.response_json_schema"),
  stop("Choose openai, anthropic or gemini.")
)
run_dir <- paste0("park-batch-", provider)
responses <- rubric_responses(data.frame(
  ID = c("001", "002", "003", "004"),
  text = c("Add a bench near the gate.", "Plant a maple for shade.",
           "Build a covered bench so visitors can sit out of the rain.",
           "Put a seat where the path reaches the pond."),
  school_group = c("A", "A", "B", "B")
))
rubric <- rubric_spec("park", "Park proposal", list(
  rubric_trait("clarity", "Clarity", "Is the proposal clear?", c(Basic = 0, Strong = 3)),
  rubric_trait("support", "Support", "Does it give a reason?", c(Basic = 1, Strong = 7))
))
spec <- scoring_spec(provider, route[[1L]], route[[2L]], responses, rubric,
  capture = "full",
  generation = generation_spec(max_output_tokens = 600L),
  execution = execution_spec("batch_native", grouping = "grouped",
                             explanations = TRUE, cache_policy = "off"),
  prompt = prompt_spec(structured_output = "native", native_mechanism = route[[3L]])
)

# Run the lines in each section as needed. Submit and advance can incur charges.
if (FALSE) {
  check_setup(provider)
  plan_scoring(spec)
  prepare_scoring_batch(spec, run_dir)
  status <- scoring_status(run_dir)
  status$data[[paste0(provider, "_capacity")]]
}

if (FALSE) {
  submit_scoring_batch(run_dir)
}

# After a restart, use the same project, run directory and configured account.
if (FALSE) {
  scoring_status(run_dir)$data$batch
  current <- collect_scoring_batch(run_dir, wait_seconds = 120, save_reference = TRUE)
  partial_id <- attr(current, "bundle_id")
  if (!is.null(partial_id)) {
    saveRDS(partial_id, paste0(run_dir, "-named-cut.rds"))
    scoring_batch_coverage(run_dir, partial_id)$overall
  }
}

# Advance remaining original jobs when you intend to send them.
if (FALSE) {
  collect_scoring_batch(run_dir, wait_seconds = 300,
                        advance_waves = TRUE, save_reference = TRUE)
}

# Inspect and export planned results, including failures and unresolved rows.
# Use the recorded named cut while the Batch is still in progress.
if (FALSE) {
  report <- scoring_batch_coverage(run_dir)
  print(report)
  assessment <- report$assessments
  attention <- assessment[assessment$outcome != "successful", ]
  attention[c("item_id", "trait_id", "outcome", "provider_code", "retry_reason")]
  # Character IDs link each assessment to its original researcher input.
  input_row <- match(assessment$item_id, responses$ID)
  stopifnot(!anyNA(input_row))
  assessment$input_row <- input_row
  assessment$school_group <- responses$school_group[input_row]
  # This export contains the assessment outcomes, IDs and chosen metadata. Keep it private.
  write.csv(assessment, paste0(run_dir, "-assessments.csv"), row.names = FALSE, na = "")
}

# Inspect the settled original locally. On Responses or Messages, choose essay
# IDs from the eligible rows and save them before authorizing a selected retry.
if (FALSE) {
  original <- scoring_batch_coverage(run_dir)
  original$overall
  original$by_trait
  original$usage_summary
  eligibility <- retry_scoring_batch(run_dir, inspect = TRUE)
  eligibility
  eligible_ids <- unique(eligibility$item_id[eligibility$eligible])
  if (length(eligible_ids)) saveRDS(eligible_ids[1L], paste0(run_dir, "-retry-essays.rds"))
}

# Responses and Messages only. Repeat these lines with the same saved selection
# after an interruption. To start an all-eligible retry, omit item_ids.
if (FALSE) {
  selection <- readRDS(paste0(run_dir, "-retry-essays.rds"))
  retry_scoring_batch(run_dir, item_ids = selection, wait_seconds = 300)
  collect_scoring_batch(run_dir, wait_seconds = 120, save_reference = TRUE)
}

# Reopen the final cumulative results independently of the original cut.
if (FALSE) {
  combined <- scoring_batch_coverage(run_dir, include_retries = TRUE)
  combined$by_essay
  combined$usage_summary
  scoring_batch_coverage(run_dir)$overall
}
