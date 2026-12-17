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
selection_file <- file.path(store, "garden-retry-choice.rds")
registration_file <- file.path(store, "garden-retry-registration-started.rds")
followup_file <- file.path(store, "garden-retry-followup.rds")
retry_partial_file <- file.path(store, "retry-partial.rds")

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

## Optional: inspect one exact prepared request
if (FALSE) {
  # Use the same unchanged spec and reviewed installation as in Prepare and preview locally.
  exact <- tryCatch(
    preview_scoring(spec, item_id = "g01", backend = rubricllm_backend()$executable,
                    prepared = TRUE)$data,
    rubricllm_backend_command_error = function(e) {
      if (!identical(e$category, "unsupported_capability")) stop(e)
      message("Exact preview is unavailable. Check the reviewed Luna setup and configuration in the Batch guide.")
      NULL
    }
  )
  if (!is.null(exact)) {
    if (identical(exact$availability, "exact")) {
      request <- exact$requests[[1L]]  # The grouped request includes both traits.
      cat("Exact provider-visible instructions:\n", request$prompt_text, "\n", sep = "")
      cat("Native structured-output schema:\n")
      print(request$body$text$format$schema)
    } else {
      message("Exact preview is unavailable (", exact$availability,
              "). Check the capture and privacy settings in the Batch guide.")
    }
  }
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
  report_garden_partial()
  # To open a saved cumulative snapshot instead:
  # report_garden_partial(include_retries = TRUE)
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

## Optional: inspect retry eligibility
if (FALSE) {
  check_garden_retry()
  # Inspection verifies the saved settled original results and works offline.
  eligibility <- retry_scoring_batch(store, inspect = TRUE)
  fields <- intersect(c("item_id", "eligible", "dispatch_ready", "reason"), names(eligibility))
  print(eligibility[fields])
  ready <- eligibility$eligible
  if (!is.null(eligibility$dispatch_ready)) ready <- ready & eligibility$dispatch_ready
  eligible_ids <- unique(eligibility$item_id[ready])
  print(eligible_ids)
}

## Optional: choose and save the essays to retry
if (FALSE) {
  # Replace NULL with chosen IDs from eligible_ids, eligible_ids for all,
  # or character(0) to skip retry. Then run this section.
  selected <- NULL
  check_garden_retry()
  if (file.exists(selection_file) || file.exists(registration_file)) {
    stop("A retry choice is already saved or registration has started. Review the saved choice.")
  }
  if (is.null(selected)) stop("Choose essays from eligible_ids or use character(0) to skip retry.")
  stopifnot(is.character(selected), !anyNA(selected), !anyDuplicated(selected),
            all(selected %in% eligible_ids))
  # Each save gets its own identity, even if you choose the same essays again.
  choice <- list(essay_ids = selected, original_reference = garden_original_reference(),
                 choice_id = tempfile("garden-choice-"))
  save_garden_choice(choice, selection_file)
}

## Optional: review the saved retry choice
if (FALSE) {
  reviewed_retry <- garden_selection()
  if (!is.null(reviewed_retry)) {
    cat("Original run folder:", store, "\n")
    cat("Saved original reference:", reviewed_retry$original_reference, "\n")
    cat("Saved essays to retry:\n")
    print(reviewed_retry$essay_ids)
  }
}

## Optional: register the reviewed retry
if (FALSE) {
  # This can incur charges. Keep the original store and use the same account.
  choice <- garden_selection()
  if (length(choice$essay_ids) && !file.exists(followup_file)) {
    if (!exists("reviewed_retry") || !identical(reviewed_retry, choice)) {
      stop("Run Review the saved retry choice and check the displayed essays before registering.")
    }
    if (!file.exists(registration_file)) save_garden_choice(choice, registration_file)
    retry <- retry_scoring_batch(store, item_ids = choice$essay_ids, progress = show_progress)
    remember_garden_retry(retry)
  }
}

## Optional: wait for the saved retry
if (FALSE) {
  # In fresh R, source this file from the same project. A timed wait can start
  # later retry jobs and incur charges. Use the original OpenAI account.
  choice <- garden_selection()
  if (length(choice$essay_ids)) {
    if (!file.exists(followup_file)) {
      message("Review and register these same saved essays.")
    } else {
      followup <- readRDS(followup_file)
      save_reference <- TRUE
      if (identical(followup, "timed")) {
        retry <- retry_scoring_batch(store, item_ids = choice$essay_ids, wait_seconds = wait_seconds,
                                     progress = show_progress)
        print(retry$data[c("selected_requests", "retried_requests",
                           "successful_requests", "remaining_failed_requests")])
        save_reference <- identical(retry$status, "ok")
        if (save_reference) {
          message("The selected retry has verified terminal results.")
        } else if (retry$data$retried_requests == retry$data$selected_requests) {
          message("All retry jobs were accepted. Verified results are still pending. Repeat this wait.")
        } else {
          message("Some retry jobs still need acceptance. Repeat this wait.")
        }
      }
      # Plain collection saves the combined snapshot without starting any jobs.
      save_garden_retry_results(save_reference)
    }
  }
}

## Optional: report settled original and retry results together
if (FALSE) {
  # The saved combined results can also be opened in fresh R without a key.
  combined_report <- report_garden(include_retries = TRUE)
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

check_garden_retry <- function() {
  old_files <- file.path(store, c("retry-selection.rds", "retry-accepted.rds",
                                  "garden-retry-selection.rds"))
  if (any(file.exists(old_files)) || length(list.files(store, "^collected-retry-.*[.]rds$"))) {
    stop("Use your previous copy of the walkthrough to continue this run's retry.")
  }
}

save_garden_choice <- function(value, file) {
  staged <- tempfile(tmpdir = store)
  saveRDS(value, staged)
  if (!file.rename(staged, file)) stop("Could not save ", basename(file), ".")
}

garden_original_reference <- function() {
  scoring_batch_provenance(store)$manifest$bundle_id
}

garden_selection <- function() {
  check_garden_retry()
  if (!file.exists(selection_file)) {
    if (file.exists(registration_file)) stop("Restore the original saved retry choice.")
    message("Inspect eligibility and save your choice first.")
    return(invisible(NULL))
  }
  choice <- readRDS(selection_file)
  if (is.null(choice$choice_id)) {
    stop("This choice was saved by an earlier copy. Continue with that copy in fresh R.")
  }
  if (!identical(choice$original_reference, garden_original_reference())) {
    stop("The saved choice belongs to a different original reference.")
  }
  if (file.exists(registration_file) && !identical(choice, readRDS(registration_file))) {
    stop("Restore the choice used when registration started.")
  }
  if (!length(choice$essay_ids)) message("No essays selected. Use the settled original report.")
  choice
}

remember_garden_retry <- function(retry) {
  if (length(retry$data$retry_shard_ids) > 1L) {
    save_garden_choice("timed", followup_file)
    message("The selection is registered. Continue to Wait for the saved retry.")
  } else if (identical(retry$status, "ok")) {
    save_garden_choice("collect", followup_file)
    message("The retry job was accepted. Continue to Wait for the saved retry.")
  } else {
    message("Acceptance is unresolved. Repeat registration with the same saved essays.")
  }
}

save_garden_retry_results <- function(save_reference) {
  collected <- collect_scoring_batch(store, save_reference = save_reference, progress = show_progress)
  if (save_reference && garden_settled(collected)) {
    message("The combined results are settled and saved. Run the combined report.")
  } else {
    partial_id <- attr(collected, "bundle_id")
    if (!is.null(partial_id)) saveRDS(partial_id, retry_partial_file)
    message("Collection is still partial. Keep the saved selection and repeat the wait.")
  }
  invisible(collected)
}

report_garden_partial <- function(include_retries = FALSE) {
  file <- if (include_retries) retry_partial_file else partial_file
  if (!file.exists(file)) {
    message("No saved partial snapshot. Check local status and collect again.")
    return(invisible(NULL))
  }
  bundle <- readRDS(file)
  partial <- scoring_batch_provenance(store, bundle, include_retries = include_retries)
  message(if (include_retries) "Partial original and retry results" else "Partial original results")
  print(partial$results[c("item_id", "trait_id", "status", "primary_score")])
  report <- summary(partial)
  print(report$members)
  coverage <- garden_coverage(bundle, include_retries = include_retries)
  message("Physical usage for this snapshot")
  tokens <- if (is.null(coverage)) report$tokens else coverage$usage_summary$tokens
  print(tokens, na.print = "unavailable")
  invisible(coverage)
}

garden_coverage <- function(..., include_retries) {
  coverage <- tryCatch(scoring_batch_coverage(store, ..., include_retries = include_retries),
                       rubricllm_scoring_batch_unsupported = function(e) NULL)
  if (is.null(coverage)) {
    message("Task-level coverage is unavailable with this installation.")
  } else {
    print(coverage$overall)
  }
  invisible(coverage)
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
  coverage <- garden_coverage(include_retries = include_retries)
  message("Physical usage for this report")
  tokens <- if (is.null(coverage)) report$tokens else coverage$usage_summary$tokens
  print(tokens, na.print = "unavailable")
  print(report$reported_charges)
  message(report$n_observed_attempts_without_reported_charge,
          " observed attempts without a reported charge. Estimated cost is unavailable.")
  invisible(list(scores = scores, results = audit$results, coverage = coverage, usage = usage))
}
