# Work through these sections in RStudio with rubricLLM 0.0.0.9001 and
# JudgmentLLM 0.1.0a4.
# The data are invented. Only send material approved for your provider account.
# Full capture retains prompts and responses locally. Keep those files private.
# If a reference is missing, find the original with rubricLLM::list_scoring_runs().

# In RStudio set lesson to "local" for network-free preparation and preview,
# "synthetic" for a complete mock rehearsal, or "reopen" in a fresh R session.
# Rscript researcher-scoring.R synthetic is equivalent to selecting "synthetic".
lesson <- intersect(commandArgs(trailingOnly = TRUE), c("local", "synthetic", "reopen"))
if (!length(lesson)) lesson <- "design"
# Choose a writable project path for the saved run references.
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
mode <- intersect(commandArgs(trailingOnly = TRUE), c("live", "bulk_live", "batch_native", "native_score"))
if (!length(mode)) mode <- "live" # For a separate study, use "bulk_live" or "batch_native".
spec <- rubricLLM::scoring_spec(
  "openai", "responses", "gpt-6-luna", input, rubric,
  prompt = rubricLLM::prompt_spec(structured_output = "native"),
  execution = rubricLLM::execution_spec(if (mode == "native_score") "live" else mode, grouping = "independent",
                                        explanations = TRUE, cache_policy = "off"),
  generation = rubricLLM::generation_spec(effort = "low", max_output_tokens = 4096L),
  exemplars = examples, capture = "full"
)
summary(input)
spec

## ---- saved-study
# The CSV is a study index. The original and its cuts remain in the saved run.
index_path <- file.path(study_path, "prepared-runs.csv")
read_scoring_index <- function() {
  if (file.exists(index_path)) {
    index <- utils::read.csv(index_path, colClasses = "character")
    # Earlier indexes opened selected Batch cuts in original-only mode.
    if (!"cut_kind" %in% names(index)) {
      index$cut_kind <- ifelse(index$mode == "batch_native" & !is.na(index$cut_id),
                               "original", NA_character_)
    }
    return(index)
  }
  data.frame(prompt_id = character(), mode = character(), run_id = character(),
             reference = character(), cut_id = character(), cut_kind = character())
}
remember_scoring_run <- function(prompt_id, mode, run_id, reference, cut_id = NULL,
                                 cut_kind = NA_character_) {
  if (mode == "batch_native" && !is.null(cut_id) &&
      !(length(cut_kind) == 1L && cut_kind %in% c("original", "combined"))) {
    stop("Save the verified original or combined scope with the Batch cut ID.")
  }
  index <- read_scoring_index()
  i <- which(index$prompt_id == prompt_id & index$mode == mode)
  if (length(i)) {
    stopifnot(length(i) == 1L, identical(index$run_id[i], run_id),
              identical(index$reference[i], reference))
    if (is.null(cut_id)) return(invisible(index[i, ]))
    index$cut_id[i] <- cut_id
    index$cut_kind[i] <- cut_kind
  } else {
    index <- rbind(index, data.frame(prompt_id, mode, run_id, reference,
                                    cut_id = if (is.null(cut_id)) NA_character_ else cut_id, cut_kind))
  }
  draft <- tempfile(".prepared-runs-", tmpdir = study_path)
  on.exit(unlink(draft), add = TRUE)
  utils::write.csv(index, draft, row.names = FALSE)
  fs::file_move(draft, index_path)
  invisible(index)
}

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

if (lesson == "local" && mode != "native_score") {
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
  remember_scoring_run("bridge", mode, run$run_id, original[1])
  remember_scoring_run("maintenance", mode, second$run_id, original[2])
}

## ---- execute
# Choose the exact previewed original. Only the action for its mode applies.
# rubricLLM::resume_scoring(run)       # Paid live or bulk-live
# rubricLLM::submit_scoring_batch(run) # Paid native Batch

## ---- decisions
# Native Score reports probabilities. This route has no native Batch option or
# provider-generated explanations. This example covers the bridge prompt.
decisions <- rubricLLM::scoring_spec(
  "openai", "decisions", "gpt-6-luna", input, rubric, schema_version = 4L,
  execution = rubricLLM::execution_spec("live", request_grouping = list(mode = "single")),
  capture = "full"
)
native_original <- file.path(study_path, "bridge-native-score")
if (lesson == "local" && mode == "native_score") {
  print(rubricLLM::preview_scoring(decisions, item_id = "010", prepared = TRUE)$data)
}
# After inspecting the preview, deliberately start the named native Score run.
# dir.create(study_path, mode = "0700", showWarnings = FALSE)
# native_run <- rubricLLM::score_responses(decisions, native_original) # Paid
# remember_scoring_run("bridge", "native_score", native_run$run_id, native_original)
# After an interruption, inspect the same directory first. If the original is
# there but the study CSV is missing its row, recover the ID with read_scoring_run().
# rubricLLM::scoring_status(native_original) # Local
# rubricLLM::resume_scoring(native_original) # May send eligible remaining work

## ---- select-cut
# Open the same project folder even if you restart R from another directory.
# Use an absolute study_path at the top when working from elsewhere.
# rubricLLM::list_scoring_runs(path = study_path)
# selected <- subset(read_scoring_index(), prompt_id == "bridge" & mode == "live")
# stopifnot(nrow(selected) == 1L)
# rubricLLM::scoring_status(selected$reference) # Local
#
# Decide when to select a snapshot for analysis. The following are alternatives
# for the mode you selected. Fetching accepted Batch jobs can contact the provider.
# Explicit wave advancement and eligible retries can send paid requests.
#
# For live/bulk-live, inspect the current cumulative view before choosing it.
# cut_kind <- NA_character_
# current <- rubricLLM::read_scoring_live_results(selected$reference, view = "cumulative")
# chosen <- current$provenance$bundle_id
#
# For Batch, choose mode == "batch_native" above and collect only.
# collected <- rubricLLM::collect_scoring_batch(selected$reference, wait_seconds = 30,
#   save_reference = TRUE, advance_waves = FALSE)
# rubricLLM::retry_scoring_batch(selected$reference, inspect = TRUE) # Local eligibility
# chosen <- attr(collected, "bundle_id")
# cut_kind <- attr(collected, "cut_kind") # Original or combined with retries
#
# If collection reports a terminal job error, inspect the original and
# publish the evidence already saved locally. These calls use no API key.
# rubricLLM::scoring_status(selected$reference)
# local_cut <- rubricLLM::publish_scoring_batch_result_cut(selected$reference)
# chosen <- local_cut$bundle_id
# cut_kind <- local_cut$cut_kind
#
# For native Score, choose mode == "native_score". Publish a local immutable cut.
# cut_kind <- NA_character_
# chosen <- rubricLLM::publish_scoring_results(selected$reference)
#
# Record the cut only after choosing it. No available Batch cut leaves the
# existing selection in place. Then rerun the script with lesson <- "reopen".
# if (length(chosen) == 1L && !is.na(chosen) && nzchar(chosen)) {
#   remember_scoring_run(selected$prompt_id, selected$mode, selected$run_id,
#                        selected$reference, chosen, cut_kind = cut_kind)
# } else message("No new cut is available. Keep the original and check its status later.")

## ---- synthetic-rehearsal
if (lesson == "synthetic") {
  dir.create(study_path, mode = "0700", showWarnings = FALSE)
  originals <- file.path(study_path, paste0(prompt_ids, "-synthetic-score"))
  synthetic_input <- list(input, maintenance_input)
  synthetic_rubric <- list(rubric, maintenance_rubric)
  for (i in seq_along(prompt_ids)) {
    synthetic <- rubricLLM::scoring_spec("mock", "synthetic", "offline-live",
      synthetic_input[[i]], synthetic_rubric[[i]], schema_version = 4L,
      execution = rubricLLM::execution_spec("live"))
    run <- rubricLLM::score_responses(synthetic, originals[i])
    remember_scoring_run(prompt_ids[i], "synthetic_score", run$run_id, originals[i])
    selected <- subset(read_scoring_index(),
                       prompt_id == prompt_ids[i] & mode == "synthetic_score")
    if (is.na(selected$cut_id)) {
      cut_id <- rubricLLM::publish_scoring_results(originals[i])
      remember_scoring_run(prompt_ids[i], "synthetic_score", run$run_id, originals[i], cut_id)
    }
  }
}

## ---- reopen
open_scoring_cut <- function(selected) {
  stopifnot(nrow(selected) == 1L, !is.na(selected$cut_id))
  if (selected$mode == "batch_native") {
    stopifnot(length(selected$cut_kind) == 1L, selected$cut_kind %in% c("original", "combined"))
    out <- rubricLLM::scoring_batch_coverage(selected$reference, bundle_id = selected$cut_id,
      include_retries = selected$cut_kind == "combined")
    stopifnot(identical(out$cut$bundle_id, selected$cut_id))
    return(out)
  }
  if (selected$mode %in% c("native_score", "synthetic_score")) {
    out <- rubricLLM::scoring_results(selected$reference, handoff_sha256 = selected$cut_id)
    stopifnot(identical(out$handoff_sha256, selected$cut_id))
    return(out)
  }
  out <- rubricLLM::read_scoring_live_results(selected$reference, bundle_id = selected$cut_id)
  stopifnot(identical(out$provenance$bundle_id, selected$cut_id))
  out
}

# Pass the full verified cut to as_score_table(). Choose the score explicitly.
# If retries create multiple successful attempts, inspect them and pass an
# explicit attempt_ids selection to both table functions before exporting.
export_scoring_cut <- function(scores, selected, attempt_ids = NULL) {
  native <- selected$mode %in% c("native_score", "synthetic_score")
  long <- rubricLLM::as_score_table(scores, attempt_ids = attempt_ids)
  value <- if (native) "expected_value" else "numeric_category_value"
  wide <- rubricLLM::as_score_table(scores, layout = "wide", value = value,
                                    attempt_ids = attempt_ids)
  usage <- if (selected$mode == "batch_native") scores$usage else rubricLLM::scoring_usage(scores)
  plan <- scores$assessments
  if (is.null(plan)) {
    # Historical mock cuts can lack a schedule. Use this original lesson's
    # authored IDs and trait, as saved with the R script for the study.
    ids <- if (selected$prompt_id == "bridge") responses$item_id else maintenance_responses$item_id
    plan <- expand.grid(item_id = ids, trait_id = "reason", stringsAsFactors = FALSE)
  }
  if (selected$mode == "batch_native") {
    # Verified job outcomes can establish a failure without a normalized row.
    # Keep both outcomes when the selected result and latest attempt differ.
    coverage <- plan[c("item_id", "trait_id", "result_status", "outcome", "latest_outcome")]
    outcome <- coverage$outcome
    coverage$status <- rep("unresolved", nrow(coverage))
    coverage$status[is.na(outcome) | outcome == "missing_result"] <- "missing"
    waiting <- outcome %in% c("pending", "not_submitted")
    coverage$status[waiting] <- outcome[waiting]
    coverage$status[outcome %in% c("terminal_failure", "terminal_job_failure",
                                   "submission_rejected")] <- "unsuccessful"
    coverage$status[plan$score_admitted %in% TRUE] <- "admitted"
    counts <- c("admitted", "unsuccessful", "missing", "unresolved", "pending", "not_submitted")
  } else {
    coverage <- unique(plan[c("item_id", "trait_id")])
    complete <- long[long$status %in% "complete", c("item_id", "trait_id"), drop = FALSE]
    unsuccessful <- long[!is.na(long$status) & long$status != "complete",
                           c("item_id", "trait_id"), drop = FALSE]
    key <- function(x) paste(x$item_id, x$trait_id, sep = "\t")
    coverage$status <- ifelse(key(coverage) %in% key(complete), "admitted",
                              ifelse(key(coverage) %in% key(unsuccessful), "unsuccessful", "missing"))
    counts <- c("admitted", "unsuccessful", "missing")
  }
  print(table(factor(coverage$status, levels = counts)))
  print(coverage[coverage$status != "admitted", ])
  # Missing usage is unknown. Zero counts only when the provider reported zero.
  print(c(physical_rows = nrow(usage), unknown_total_tokens = sum(is.na(usage$total_tokens)),
          reported_zero = sum(usage$total_tokens == 0, na.rm = TRUE)))

  label <- function(x) {
    x$prompt_id <- rep(selected$prompt_id, nrow(x))
    x$cut_id <- rep(selected$cut_id, nrow(x))
    if (selected$mode == "batch_native") x$cut_kind <- rep(selected$cut_kind, nrow(x))
    x
  }
  prefix <- file.path(study_path, paste(selected$prompt_id, selected$mode, selected$cut_id, sep = "-"))
  long <- label(long[c("item_id", "trait_id", "attempt_id", "status", "explanation", value)])
  print(long)
  utils::write.csv(long, paste0(prefix, "-scores-long.csv"), row.names = FALSE)
  utils::write.csv(label(wide), paste0(prefix, "-scores-wide.csv"), row.names = FALSE)
  utils::write.csv(label(coverage), paste0(prefix, "-coverage.csv"), row.names = FALSE)
  counters <- intersect(c("request_uid", "attempt_id", "submission_id", "input_tokens",
                          "output_tokens", "total_tokens"), names(usage))
  utils::write.csv(label(usage[counters]), paste0(prefix, "-usage.csv"), row.names = FALSE)
  if (native) {
    probabilities <- rubricLLM::as_probability_table(scores, attempt_ids = attempt_ids)
    print(probabilities[c("item_id", "trait_id", "label", "probability")])
    utils::write.csv(label(probabilities), paste0(prefix, "-probabilities.csv"), row.names = FALSE)
  }
  invisible(coverage)
}

if (lesson %in% c("synthetic", "reopen")) {
  if (dir.exists(study_path)) print(rubricLLM::list_scoring_runs(path = study_path))
  saved <- read_scoring_index()
  if (lesson == "synthetic") saved <- subset(saved, mode == "synthetic_score")
  for (i in seq_len(nrow(saved))) {
    selected <- saved[i, , drop = FALSE]
    if (is.na(selected$cut_id)) {
      message(selected$prompt_id, " / ", selected$mode, ": no cut selected. Check the original with scoring_status().")
    } else export_scoring_cut(open_scoring_cut(selected), selected)
  }
}
