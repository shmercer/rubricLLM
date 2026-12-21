# Copy this script into a writable RStudio project on a local disk.
# Run one section at a time. Sourcing the script does not start scoring.
library(rubricLLM)

project <- getwd()
input <- file.path(project, "synthetic-responses.csv")
run_dir <- file.path(project, "synthetic-run")
archive <- file.path(project, "synthetic-results")

# Edit these invented essays and the ordered levels for your rehearsal.
essays <- data.frame(
  ID = c("001", "007", "021"),
  text = c("The covered path stayed dry during rain.",
           "The open field held a puddle.",
           "Rain collected where the soil was packed.")
)
responses <- rubric_responses(essays)
traits <- c("claim", "evidence")
rubric <- rubric_spec("water", "Explaining a water observation", list(
  rubric_trait("claim", "Claim", "State an explanation.", c(Absent = 0, Present = 4)),
  rubric_trait("evidence", "Evidence", "Use an observation.", c(Absent = 0, Present = 7))
))
spec <- scoring_spec(
  "mock", "synthetic", "offline-live", input = list(path = input, format = "csv"),
  rubric = rubric, schema_version = 4L,
  execution = execution_spec("live", request_grouping = list(mode = "auto",
                                                            max_questions_per_request = 2L))
)

# 1. Check setup, save the invented inputs, and inspect the planned assessment.
if (FALSE) {
  setup <- rubricLLM::check_setup(quiet = FALSE)
  stopifnot(identical(setup$build$status, "verified"))
  stopifnot(!file.exists(input))
  write.csv(data.frame(item_id = responses$ID, text = responses$text),
            input, row.names = FALSE, fileEncoding = "UTF-8")
  plan <- plan_scoring(spec)
  print_scoring_preflight(plan)
  preview <- preview_scoring(spec, item_id = "001")
  cat(preview$data$text, "\n")
}

# 2. When ready, run these lines explicitly.
# The mock/synthetic route scores locally without credentials or network calls.
if (FALSE) {
  run <- score_responses(spec, run_dir)
  print(scoring_status(run)$run_status)
  saved <- export_scoring_results(run, archive)
  results <- read_rubric_results(saved$results, export = saved$export)
  scores <- as_score_table(results)
  print(scores[c("item_id", "trait_id", "status", "primary_score")])

  # Keep one row per planned assessment, including assessments with no score.
  planned <- expand.grid(item_id = responses$ID, trait_id = traits, stringsAsFactors = FALSE)
  analysis <- merge(planned,
                    scores[c("item_id", "trait_id", "status", "primary_score")],
                    by = c("item_id", "trait_id"), all.x = TRUE)
  write.csv(analysis, file.path(archive, "planned-scores.csv"), row.names = FALSE)
}

# 3. Optional Linux interruption rehearsal on a local ext-family filesystem.
# Run section 1 first. Run the score_responses() line and use RStudio's Stop
# button while it is still running. Use a new directory for each rehearsal.
if (FALSE) {
  rehearsal <- data.frame(
    item_id = sprintf("rehearsal-%03d", seq_len(60)),
    text = rep(responses$text, length.out = 60)
  )
  rehearsal_input <- file.path(project, "synthetic-interruption-input.csv")
  interruption_dir <- file.path(project, "synthetic-interrupted")
  stopifnot(!file.exists(rehearsal_input), !file.exists(interruption_dir))
  write.csv(rehearsal, rehearsal_input, row.names = FALSE, fileEncoding = "UTF-8")
  interrupted_spec <- spec
  interrupted_spec$input <- list(path = rehearsal_input, format = "csv")
  score_responses(interrupted_spec, interruption_dir)
}

# 4. Restart RStudio in the same project and source this file again.
# List the runs, then choose the original directory from section 3.
# Check for a verified original preparation. If no seal was saved, keep
# the directory for reconciliation and leave that run in place.
if (FALSE) {
  runs <- list_scoring_runs(project)
  print(runs)
  location <- "/replace/with/the/original/run/directory"
  original <- read_scoring_run(location)
  print(original)
  status <- scoring_status(original)
  print(status$run_status)

  # Run this line explicitly to continue this synthetic run.
  resumed <- resume_scoring(original)
  publication <- if (!is.null(original$managed_backend_payload_sha256)) {
    tempfile("synthetic-interruption-cut-", tmpdir = project)
  }
  cut <- publish_scoring_results(original, destination = publication)
  snapshot <- scoring_results(original, cut, destination = publication)
  print(snapshot$coverage)
}

# 5. Open a copied research archive with R alone.
# Change archive to the archive's new location after copying or moving it.
if (FALSE) {
  portable <- read_rubric_results(file.path(archive, "results.jsonl"),
                                  export = file.path(archive, "export.json"))
  print(as_score_table(portable, layout = "wide", value = "numeric_category_value"))
  analysis <- read.csv(file.path(archive, "planned-scores.csv"),
                       colClasses = c(item_id = "character", trait_id = "character"))
  print(analysis)
}
