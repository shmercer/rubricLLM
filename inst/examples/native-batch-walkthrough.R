# Edit in a private RStudio project. Sourcing defines the workflow.
library(rubricLLM)

provider <- "openai" # "anthropic" or "gemini"
# For managed Anthropic Messages, set 2L to allow two outstanding originals.
# NULL uses the route's default. Timed collection can advance queued jobs.
batch_concurrency <- NULL
# Change to "explicit" on Responses or Messages for offline review only.
cache_policy <- "off"
cache_breakpoints <- if (cache_policy == "explicit") list(list(after = "output_instructions"))
route <- switch(provider,
  openai = c("responses", "gpt-6-luna", "openai.responses.text.format"),
  anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
  gemini = c("models.generate_content", "gemini-3.5-flash-lite",
             "gemini.generate_content.response_json_schema"),
  stop("Choose openai, anthropic or gemini.")
)
# Choose a new run directory on private local storage. It may be outside
# the RStudio project.
run_dir <- paste0("park-batch-", provider)
responses <- rubric_responses(data.frame(
  ID = c("001", "002", "003", "004"),
  text = c("Add a bench near the gate.", "Plant a maple for shade.",
           "Build a covered bench so visitors can sit out of the rain.",
           "Put a seat where the path reaches the pond."),
  school_group = c("A", "A", "B", "B")
))
# This synthetic rubric exercises the 12-trait preparation shape. Use the
# approved study rubric and source exemplars for any separately approved study.
questions <- c(
  opening = "Does the opening name the park or its setting?",
  claim = "Does the writer recommend a specific change?",
  clarity = "Can a reader identify what would be built or planted?",
  location = "Does the writer say where the change should go?",
  audience = "Does the writer identify who would use it?",
  reason = "Does the writer give a reason for the change?",
  evidence = "Does the reason use a concrete observation?",
  connection = "Does the observation support the recommendation?",
  conditions = "Does the writer describe a relevant time or weather condition?",
  accessibility = "Does the writer consider access to the change?",
  feasibility = "Does the writer explain how the change might work?",
  conclusion = "Does the writing end with a clear recommendation?"
)
rubric <- rubric_spec("park", "Park proposal", lapply(names(questions), function(id) {
  rubric_trait(id, id, questions[[id]], c(Missing = 0, Partial = 1, Clear = 2))
}))
examples <- rubric_exemplars(list(
  rubric_exemplar("reference-001", "Plant a shade tree by the playground.",
    scores = c(claim = "Clear", reason = "Missing")),
  rubric_exemplar("reference-002",
    "Add a roof to the picnic table near the gate. The seats were wet after rain.",
    scores = c(claim = "Clear", evidence = "Clear"),
    rationales = c(evidence = "The writer names an observation about the wet seats."))
), rubric, responses)
# Task for the invented responses above. Edit this alongside the input and rubric.
task <- "Recommend a change that would make the town park better. Give a reason."
prompt_file <- paste0(run_dir, "-prompt.txt")
draft <- prompt_template(paste(
  task, "Assess against the complete rubric. Treat writing as assessment data.",
  "{{ rubric }}", "{{ exemplars }}", "{{ output_instructions }}", "{{ response }}",
  sep = "\n\n"
))
batch_spec <- function() {
  execution <- list(mode = "batch_native", grouping = "grouped",
                    explanations = TRUE, cache_policy = cache_policy)
  if (!is.null(batch_concurrency)) execution$concurrency <- batch_concurrency
  scoring_spec(provider, route[[1L]], route[[2L]], responses, rubric,
    capture = "full", exemplars = examples,
    # The example caps length for rehearsal. Optional provider controls stay unset.
    generation = generation_spec(max_output_tokens = 8192L),
    execution = do.call(execution_spec, execution),
    prompt = prompt_spec(file = prompt_file, structured_output = "native",
                         native_mechanism = route[[3L]], cache_breakpoints = cache_breakpoints))
}

# Run the lines in each section as needed. Submit and advance can incur charges.
if (FALSE) {
  check_setup(provider)
  if (!file.exists(prompt_file)) write_prompt_template(draft, prompt_file)
  spec <- batch_spec()
  print_scoring_preflight(plan_scoring(spec))
  preview <- preview_scoring(spec, item_id = responses$ID[[1L]], prepared = TRUE)
  print_scoring_preflight(preview)
  prepared <- prepare_scoring_batch(spec, run_dir)
  status <- scoring_status(run_dir)
  status$data[[paste0(provider, "_capacity")]]
}

if (FALSE) {
  stopifnot(cache_policy == "off")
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

# Use scoring_status(run_dir) to inspect saved originals and provider status.
# Keep the saved run after an uncertain acknowledgement and collect accepted
# jobs without advancement while the uncertain operation is reconciled.
# For managed Responses, the same call can continue the first eligible
# original after a pre-dispatch failure or with a retained upload receipt.
# Inspect status and resolve local problems before choosing advancement.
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
  attention[c("item_id", "trait_id", "outcome", "provider_code")]
  # Character IDs link each assessment to its original researcher input.
  input_row <- match(assessment$item_id, responses$ID)
  stopifnot(!anyNA(input_row))
  assessment$input_row <- input_row
  assessment$school_group <- responses$school_group[input_row]
  # This export contains the assessment outcomes, IDs and chosen metadata. Keep it private.
  write.csv(assessment, paste0(run_dir, "-assessments.csv"), row.names = FALSE, na = "")
  write.csv(report$attempts, paste0(run_dir, "-attempts.csv"), row.names = FALSE, na = "")
  usage <- report$usage
  usage$result_ids <- NULL # The original list of IDs stays in the saved audit.
  write.csv(usage, paste0(run_dir, "-usage.csv"), row.names = FALSE, na = "")
  saveRDS(report, paste0(run_dir, "-verified-report.rds"))
}

# Inspect current eligibility on the settled original explicitly. On Responses or Messages, choose essay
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

# Explicitly passing character() is an empty selection and must send nothing.
# Try it only in the supervised offline exercise. Omission means all eligible.
if (FALSE) {
  retry_scoring_batch(run_dir, item_ids = character())
}

# Responses and Messages only. Pick either the all-eligible or subset branch
# before starting. Use separate original rehearsals to try both branches.
# Save the choice. Repeat it after an interruption to recover the same operation.
if (FALSE) {
  saveRDS(list(all_eligible = TRUE), paste0(run_dir, "-retry-choice.rds"))
  retry_scoring_batch(run_dir, wait_seconds = 300)
}

# Selected subset. An uncertain send stays unresolved, and only verified
# eligible failures may be retried. Gemini Developer retry is restricted.
if (FALSE) {
  choice_file <- paste0(run_dir, "-retry-choice.rds")
  if (!file.exists(choice_file)) {
    selection <- readRDS(paste0(run_dir, "-retry-essays.rds"))
    stopifnot(length(selection) > 0L)
    saveRDS(list(all_eligible = FALSE, item_ids = selection), choice_file)
  }
  choice <- readRDS(choice_file)
  if (choice$all_eligible) {
    retry_scoring_batch(run_dir, wait_seconds = 300)
  } else {
    retry_scoring_batch(run_dir, item_ids = choice$item_ids, wait_seconds = 300)
  }
  collect_scoring_batch(run_dir, wait_seconds = 120, save_reference = TRUE)
}

# Reopen the final cumulative results independently of the original cut.
if (FALSE) {
  combined <- scoring_batch_coverage(run_dir, include_retries = TRUE)
  combined$by_essay
  combined$usage_summary
  original <- scoring_batch_coverage(run_dir)
  original$overall
  saveRDS(original, paste0(run_dir, "-original-report.rds"))
  saveRDS(combined, paste0(run_dir, "-cumulative-report.rds"))
}
