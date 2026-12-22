# Copy this script into a writable RStudio project. Run one section at a time.
# Sourcing defines the example inputs and functions and sends no requests.
library(rubricLLM)

project <- getwd()
# Use a private run location on the local storage described in Backend Setup.
# Choose a similarly private, short path if your Windows home is redirected.
run_parent <- file.path(path.expand("~"), "j-study")
input <- file.path(project, "park-responses.csv")
template <- file.path(project, "park-prompt.txt")
rubric_file <- file.path(project, "park-rubric.md")
live_dir <- file.path(run_parent, "park-live")
bulk_dir <- file.path(run_parent, "park-bulk")
batch_dir <- file.path(run_parent, "park-batch")
progress <- .Platform$OS.type == "unix"

essays <- data.frame(item_id = c("001", "002", "003"), text = c(
  "Install a bench by the gate so visitors can rest after the walk up the hill.",
  "Build a covered seat. Yesterday the old seat stayed soaked all afternoon.",
  "Keep the lawn open. Children use it to play football after school."
))
rubric <- rubric_spec("park", "Recommend a change that would improve a town park.", list(
  rubric_trait("claim", "Recommendation", "Identify a specific change.",
               c(Absent = 0, Partial = 1, Clear = 2)),
  rubric_trait("support", "Support", "Connect a concrete reason to the recommendation.",
               c(Absent = 0, Partial = 1, Clear = 2))
))

park_spec <- function(mode, concurrency = NULL) {
  execution <- execution_spec(mode, grouping = "grouped", explanations = FALSE, cache_policy = "off")
  if (!is.null(concurrency)) execution$concurrency <- concurrency
  scoring_spec("anthropic", "messages", "claude-haiku-5-5",
    input = list(path = input, format = "csv"), rubric = read_rubric(rubric_file),
    generation = generation_spec(max_output_tokens = 4096L),
    execution = execution,
    prompt = prompt_spec(file = template, output_order = "together", structured_output = "native",
                         native_mechanism = "anthropic.messages.output_config.format"))
}

# 1. Install the reviewed JudgmentLLM backend using the Backend Setup guide
# in rubricLLM's installed vignettes. Restart RStudio and check discovery.
# Configure ANTHROPIC_API_KEY in your personal .Renviron or R session for
# sections that send requests. Use the same key for later continuation.
if (FALSE) {
  vignette("backend-setup", package = "rubricLLM")
  backend <- rubricllm_backend(managed = TRUE)
  check_setup("anthropic", executable = backend$executable, quiet = FALSE)
}

# 2. Edit and save the invented inputs once. Plan, validate and preview offline.
if (FALSE) {
  stopifnot(!any(file.exists(c(input, template, rubric_file))))
  if (!dir.exists(run_parent)) stopifnot(dir.create(run_parent, mode = "0700"))
  write.csv(essays, input, row.names = FALSE, fileEncoding = "UTF-8")
  write_rubric(rubric, rubric_file)
  writeLines(c("Recommend a change that would improve a town park.",
    "Assess the writing using the following rubric.", "{{ rubric }}",
    "{{ output_instructions }}", "{{ response }}"), template, useBytes = TRUE)
  spec <- park_spec("live")
  print_scoring_preflight(plan_scoring(spec, backend = backend))
  print_scoring_preflight(validate_scoring(spec, backend = backend, exhaustive_rendering = TRUE))
  cat(preview_scoring(spec, "001", backend = backend)$data$text, "\n")
}

# 3. Choose a live path. Execute only the launch you intend to use. Live and
# bulk-live send the approved essay text and can incur charges. Keep the run
# directory and the original input, rubric and template in place.
if (FALSE) {
  live <- score_responses(park_spec("live"), live_dir, backend = backend, progress = progress)

  # Managed bulk-live can prepare without a key, then start explicitly.
  bulk <- prepare_scoring_live(park_spec("bulk_live", concurrency = 2L), bulk_dir, backend)
  print(preview_scoring_live(bulk, "001", backend = backend)$requests[[1L]]$payload_text)
  resume_scoring(bulk, backend, progress = progress)
}

# 4. If interrupted or partial, inspect the saved store before continuing.
# Keep an uncertain submission on its original run while it is reconciled.
if (FALSE) {
  original <- read_scoring_run(bulk_dir)
  state <- scoring_status(original, backend)
  print(state$run_status)
  print(state$data[c("untouched_original_requests", "unresolved_submissions")])
  resume_scoring(original, backend, progress = progress)
}

# 5. Choose native Batch as a separate run. Leave the account capacity
# unspecified unless you know the available allowance in physical requests.
if (FALSE) {
  capacity <- NULL
  # Example when the provider confirms this allowance for the intended queue.
  # capacity <- list(basis = "available", amount = 3L)
  batch <- prepare_scoring_batch(park_spec("batch_native"), batch_dir, backend,
                                 max_job_requests = 2L, batch_capacity = capacity)
  scoring_status(batch, backend)

  # Submit original requests explicitly. The first collection below only
  # polls and reads accepted jobs. The second can also submit queued work.
  submit_scoring_batch(batch, backend)
  collect_scoring_batch(batch_dir, backend, advance_waves = FALSE, progress = progress)
  collect_scoring_batch(batch_dir, backend, wait_seconds = 300, advance_waves = TRUE,
                        progress = progress, save_reference = TRUE)
  # A bounded wait can end with results still pending. Check the same run.
  scoring_status(batch, backend)
}

# 6. Once the named original Batch cut is settled, inspect retry eligibility
# offline. Choose exact essay IDs only when eligible and a retry is intended.
if (FALSE) {
  eligibility <- retry_scoring_batch(batch_dir, backend = backend, inspect = TRUE)
  print(eligibility[c("item_id", "reason", "dispatch_ready")])
  selected <- c("002")
  stopifnot(all(selected %in% eligibility$item_id[eligibility$dispatch_ready %in% TRUE]))
  retry_scoring_batch(batch_dir, item_ids = selected, backend = backend, progress = progress)
  collect_scoring_batch(batch_dir, backend, wait_seconds = 300,
                        advance_waves = FALSE, progress = progress, save_reference = TRUE)
}

# 7. In fresh R, reopen results without a provider key. These analysis files
# can be moved. Keep the original run directory in place for recovery.
if (FALSE) {
  backend <- rubricllm_backend(managed = TRUE)
  cut <- read_scoring_live_results(bulk_dir, backend)
  print(cut$coverage$by_trait)
  print(scoring_usage(cut)[c("request_uid", "attempt_id", "n_score_slots", "input_tokens", "output_tokens")])
  saveRDS(cut, file.path(project, "park-bulk-analysis.rds"))
  archive <- export_scoring_results(bulk_dir, file.path(project, "park-bulk-results"), backend)
  read_rubric_results(archive$results, export = archive$export)

  settled <- scoring_batch_coverage(batch_dir, backend = backend)
  print(settled$overall)
  print(settled$usage_summary$tokens)
  saveRDS(settled, file.path(project, "park-batch-analysis.rds"))
  # After settling a selected retry, reopen the combined cut with
  # scoring_batch_coverage(batch_dir, backend = backend, include_retries = TRUE).
}
