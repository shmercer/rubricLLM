# Edit in a private RStudio project. Sourcing defines the workflow.
library(rubricLLM)

provider <- "openai" # "anthropic" or "gemini"
# For managed Anthropic Messages, set 2L to allow two outstanding originals.
# NULL uses the route's default. Timed collection can advance queued jobs.
batch_concurrency <- NULL
# Set TRUE only to permit automatic retries on advancing calls.
automatic_retry <- FALSE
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
  prepared <- prepare_scoring_batch(spec, run_dir, automatic_retry = automatic_retry)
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

# Run the retry steps after the original has settled. Sourcing sends no jobs.
scoring_retry_groups <- function(run) {
  first <- retry_scoring_batch(run, inspect = TRUE)
  if (!isTRUE(first$dispatch_qualified)) stop("Use the recovery guide for the saved Batch seal.")
  print(first[c("automatic_retry", "total", "eligible_explicit", "reasons")])
  page <- first
  groups <- list()
  repeat {
    eligible <- c(
      Filter(function(row) row$reason %in% c("verified_expiration", "verified_server_error"),
             page$requests),
      page$candidates
    )
    ids <- vapply(eligible, function(row) row$request_uid, character(1L))
    groups <- c(groups, Filter(function(group) group$request_uid %in% ids, page$groups))
    if (is.null(page$next_cursor)) return(groups)
    page <- retry_scoring_batch(run, inspect = TRUE, cursor = page$next_cursor)
  }
}

if (FALSE) {
  list_scoring_runs(".")
  run <- read_scoring_run(run_dir)
  original <- attr(collect_scoring_batch(run, advance_waves = FALSE, save_reference = TRUE),
                   "bundle_id")
  stopifnot(!is.null(original))
  saveRDS(original, paste0(run_dir, "-original-id.rds"))

  groups <- scoring_retry_groups(run)
  # Use every eligible request for one essay. To choose all eligible instead,
  # use item_ids <- NULL. Save the choice before authorizing charges.
  stopifnot(length(groups) > 0L)
  item_ids <- unlist(groups[[1L]]$item_ids)
  saveRDS(list(item_ids = item_ids), paste0(run_dir, "-retry-choice.rds"))
  retry_scoring_batch(run, item_ids = item_ids)
}

if (FALSE) {
  # Fresh R or after interruption. Repeating the saved call recovers its ID.
  run <- read_scoring_run(run_dir)
  choice <- readRDS(paste0(run_dir, "-retry-choice.rds"))
  retry_scoring_batch(run, item_ids = choice$item_ids)
  outcome <- retry_scoring_batch(run, action = "outcome")$data$retry_operation
  if (identical(outcome$disposition, "pending")) {
    retry_scoring_batch(run, action = "resume", wait_seconds = 120)
    outcome <- retry_scoring_batch(run, action = "outcome")$data$retry_operation
  }
  print(outcome)
  # Repeat resume while pending and recoverable. Retain an uncertain send
  # for reconciliation with the original account.
  stopifnot(identical(outcome$disposition, "settled"))
  cumulative <- attr(collect_scoring_batch(run, advance_waves = FALSE, save_reference = TRUE),
                     "bundle_id")
  stopifnot(!is.null(cumulative))
  saveRDS(cumulative, paste0(run_dir, "-cumulative-id.rds"))
}

if (FALSE) {
  run <- read_scoring_run(run_dir)
  original <- readRDS(paste0(run_dir, "-original-id.rds"))
  cumulative <- readRDS(paste0(run_dir, "-cumulative-id.rds"))
  scoring_batch_coverage(run, bundle_id = original)$overall
  report <- scoring_batch_coverage(run, bundle_id = cumulative, include_retries = TRUE)
  report$assessments
  report$usage_summary
  scoring_batch_usage(run, bundle_id = cumulative, include_retries = TRUE)

  # When inspection still shows a different eligible essay, review it and
  # deliberately select it. Then repeat the resume and cut steps above.
  later <- scoring_retry_groups(run)
  previously <- readRDS(paste0(run_dir, "-retry-choice.rds"))$item_ids
  if (!is.null(previously) && length(later)) {
    next_ids <- unlist(later[[1L]]$item_ids)
    stopifnot(!any(next_ids %in% previously))
    saveRDS(list(item_ids = next_ids), paste0(run_dir, "-later-retry-choice.rds"))
    retry_scoring_batch(run, item_ids = next_ids, action = "new")
    # If the new call's response is lost, repeat the same new call and IDs.
  }
  # The original and earlier cumulative IDs remain usable after later work.
}
