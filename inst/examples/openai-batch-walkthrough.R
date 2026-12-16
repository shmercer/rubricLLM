# OpenAI Batch in R or RStudio
# Four invented proposals for a school garden.
# Open vignette("batch-workflows", package = "rubricLLM") for the guide.
# Source this file to load the settings and helpers, then run the lines
# inside the relevant sections. Sourcing alone makes no provider requests.
# Start in a private R project and use that same directory after restarting R.
library(rubricLLM)
store <- "garden-batch"
wait_seconds <- 1800  # Give each collection session up to 30 minutes.
poll_seconds <- 60
show_progress <- .Platform$OS.type == "unix"
partial_file <- file.path(store, "original-partial.rds")
selection_file <- file.path(store, "retry-selection.rds")
accepted_file <- file.path(store, "retry-accepted.rds")

## Prepare and preview locally
if (FALSE) {
  rubricLLM::check_setup(provider = "openai", quiet = FALSE)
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
  preview <- preview_scoring(spec, item_id = "g01")
  cat(preview$data$text, "\n", sep = "")
  prepared <- prepare_scoring_batch(spec, store)
  print(prepared$batch$summary)
}

## Submit once
if (FALSE) {
  # Sends the assessment to OpenAI and can incur charges.
  submit_scoring_batch(store)
  print(scoring_status(store)$data$batch)
}

## Collect the original results
if (FALSE) {
  # In fresh R, source this file again from the same project.
  # Check local status after a timeout or interruption. Collect from this store.
  run <- read_scoring_run(store)
  print(scoring_status(run)$data$batch)
  original_wait <- collect_garden(run)
  print(original_wait$data$batch)
  if (garden_settled(original_wait)) {
    message("Original results are settled and saved. Run the report section.")
  } else {
    message("Original results are still partial. Check status and collect again.")
    partial_id <- attr(original_wait, "bundle_id")
    if (!is.null(partial_id)) saveRDS(partial_id, partial_file)
    jobs <- original_wait$data$original_jobs
    waiting <- vapply(jobs, function(job) job$state == "capacity_waiting", logical(1))
    if (any(waiting)) message("A later job is waiting for capacity. See the optional advancement section.")
  }
}

## Report the settled original results
if (FALSE) {
  # Run this in the same project or in fresh R. No provider credential is needed.
  original_report <- report_garden()
}

## Optional: inspect a saved partial result
if (FALSE) {
  if (file.exists(partial_file)) {
    partial <- scoring_batch_provenance(store, bundle_id = readRDS(partial_file))
    message("Partial snapshot of the original run")
    print(partial$results[c("item_id", "trait_id", "status", "primary_score")])
    print(summary(partial)$members)
  } else {
    message("No saved partial snapshot. Check local status and collect again.")
  }
}

## Optional: advance later original jobs or continue a wave wait after expiry
if (FALSE) {
  # This can start a later original job and incur charges.
  # Use for a run with waves when a later job is waiting for capacity, or when
  # an expiration makes plain collection stop before checking other jobs.
  status <- scoring_status(store)
  if (length(status$data$original_jobs)) {
    resume_scoring_batch(store)
    print(scoring_status(store)$data$batch)
  }
  # Return to Collect the original results.
}

## Optional: inspect eligibility and save the essays to retry
if (FALSE) {
  if (file.exists(selection_file) || file.exists(accepted_file)) {
    message("A selection is already saved. Continue that retry.")
  } else {
    # Inspection requires the saved settled original results and works offline.
    eligibility <- retry_scoring_batch(store, inspect = TRUE)
    fields <- intersect(c("item_id", "eligible", "dispatch_ready", "reason"), names(eligibility))
    print(eligibility[fields])
    ready <- eligibility$eligible
    if (!is.null(eligibility$dispatch_ready)) ready <- ready & eligibility$dispatch_ready
    eligible_ids <- unique(eligibility$item_id[ready])
    # Choose one or more IDs from eligible_ids. Use eligible_ids to choose all.
    selected <- head(eligible_ids, 1L)
    if (length(selected)) {
      stopifnot(all(selected %in% eligible_ids))
      saved_selection <- tempfile(tmpdir = store)
      saveRDS(selected, saved_selection)
      if (!file.rename(saved_selection, selection_file)) stop("Could not save the retry selection.")
    } else {
      message("No essays selected for retry. Use the settled original report.")
    }
  }
}

## Optional: send or recover the saved retry
if (FALSE) {
  # Can send billable requests. Keep the saved selection after an error or
  # interruption. In fresh R, use the original account and this same section.
  if (file.exists(accepted_file)) {
    message("The saved retry was accepted. Continue to retry collection.")
  } else if (file.exists(selection_file)) {
    selected <- readRDS(selection_file)
    retry_result <- retry_scoring_batch(store, item_ids = selected, progress = show_progress)
    print(retry_result$data[c("selected_requests", "retried_requests",
                              "successful_requests", "remaining_failed_requests")])
    if (identical(retry_result$status, "ok")) {
      if (!file.rename(selection_file, accepted_file)) stop("Could not record retry acceptance.")
    } else {
      if (is.null(retry_result$next_action)) {
        message("Retry acceptance is unresolved. Continue with the same saved selection.")
      } else message(retry_result$next_action)
    }
  } else {
    message("No saved selection. Use the settled original report.")
  }
}

## Optional: collect the accepted retry
if (FALSE) {
  if (file.exists(accepted_file) || file.exists(selection_file)) {
    retry_wait <- collect_garden(read_scoring_run(store))
    print(retry_wait$data$batch)
    if (file.exists(accepted_file) && garden_settled(retry_wait)) {
      collected_ids <- tempfile("collected-retry-", tmpdir = store, fileext = ".rds")
      if (!file.rename(accepted_file, collected_ids)) stop("Could not file the collected selection.")
      message("The combined results are settled and saved. Run the combined report.")
    } else if (!is.null(retry_wait$next_action)) {
      message(retry_wait$next_action)
    } else {
      message("Continue collecting or return to the saved retry section to check acceptance.")
    }
  } else {
    message("Use the selection section to prepare an eligible retry.")
  }
  # If an original expiration stops a wave wait early, use the optional
  # advancement section for a bounded pass, then collect again. At this stage
  # the original jobs are already settled.
}

## Optional: report settled original and retry results together
if (FALSE) {
  if (file.exists(selection_file) || file.exists(accepted_file)) {
    message("Finish the current retry before reporting the latest combined results.")
  } else {
    combined_report <- report_garden(include_retries = TRUE)
  }
}

## Helpers loaded when you source this file
collect_garden <- function(run) {
  collect_scoring_batch(run, wait_seconds = wait_seconds, poll_interval_seconds = poll_seconds,
                        save_reference = TRUE, progress = show_progress)
}

garden_settled <- function(collected) {
  identical(collected$status, "ok") &&
    (!is.null(collected$data$settled_cut) || !is.null(attr(collected, "result_reference")))
}

report_garden <- function(include_retries = FALSE) {
  run <- read_scoring_run(store)
  # This verifies the saved settled reference and stops if it is unavailable.
  audit <- scoring_batch_provenance(run, include_retries = include_retries)
  scores <- as_score_table(audit, layout = "wide", value = "primary_score")
  usage <- scoring_batch_usage(run, include_retries = include_retries)
  report <- summary(audit)
  message(if (include_retries) "Settled original and retry results" else "Settled original results")
  print(scores)
  message("Result rows by outcome and physical attempts by receipt status")
  print(report$outcomes)
  print(report$members)
  status <- scoring_status(run)
  coverage <- NULL
  if (!length(status$data$original_jobs)) {
    coverage <- scoring_batch_coverage(run)
    message("Task-level coverage for the original results")
    print(coverage$overall)
    if (include_retries) message("Combined task-level coverage is unavailable.")
  } else {
    message("Task-level coverage for this wave run is unavailable.")
  }
  message("Physical usage for this report")
  tokens <- if (!include_retries && !is.null(coverage)) coverage$usage_summary$tokens else report$tokens
  print(tokens, na.print = "unavailable")
  print(report$reported_charges)
  message(report$n_observed_attempts_without_reported_charge,
          " observed attempts without a reported charge. Estimated cost is unavailable.")
  invisible(list(scores = scores, results = audit$results, coverage = coverage, usage = usage))
}
