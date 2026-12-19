# Run against an installed package and socket-isolated reviewed backend.
library(rubricLLM)

check_study <- function(project, phase) {
  project <- normalizePath(project, winslash = "/")
  previous <- setwd(project)
  on.exit(setwd(previous))
  example <- new.env()
  expressions <- parse(system.file("examples", "synthetic-study.R", package = "rubricLLM",
                                   mustWork = TRUE))
  sections <- list()
  for (entry in expressions) {
    if (is.call(entry) && identical(entry[[1L]], quote(`if`))) {
      stopifnot(identical(entry[[2L]], FALSE))
      sections[[length(sections) + 1L]] <- entry[[3L]]
    } else {
      eval(entry, example)
    }
  }

  if (phase == "interrupt") {
    tryCatch(eval(sections[[3L]], example),
             rubricllm_scoring_interrupted = function(e) quit(save = "no", status = 130L))
    stop("The scoring call returned before interruption.")
  }

  snapshot <- function() {
    files <- list.files(project, all.files = TRUE, recursive = TRUE, full.names = TRUE)
    tools::md5sum(files)
  }
  if (phase == "restart") {
    before <- snapshot()
    runs <- list_scoring_runs(project)
    row <- runs[basename(runs$location) == "synthetic-interrupted", ]
    stopifnot(nrow(row) == 1L, row$verification == "verified", row$interrupted, is.na(row$status),
              identical(row$run_id, read_scoring_run(row$location)$run_id),
              identical(snapshot(), before))
    cat("Fresh R reopened the interrupted original without changing saved files.\n")
    # A copy at the old path must still fail the original store identity check.
    parked <- file.path(project, "renamed-original")
    stopifnot(file.rename(row$location, parked))
    fs::dir_copy(parked, row$location)
    before <- snapshot()
    candidates <- list_scoring_runs(project)
    moved <- candidates$location == parked
    stopifnot(nrow(candidates) == 2L,
              identical(candidates$verification[moved], "location_mismatch"),
              identical(candidates$verification[!moved], "unverifiable"),
              grepl("original storage identity", candidates$detail[!moved], fixed = TRUE),
              all(is.na(candidates$run_id)))
    stopped <- tryCatch(resume_scoring(row$location), error = identity)
    stopifnot(inherits(stopped, "rubricllm_run_identity_error"),
              identical(snapshot(), before))
    cat("A copy at the original path could not authorize continuation.\n")
    return(invisible(NULL))
  }

  stopifnot(phase == "study")
  eval(sections[[1L]], example)
  eval(sections[[2L]], example)
  stopifnot(example$plan$data$logical_tasks == 6L, example$plan$data$requests == 3L,
            all(example$scores$status == "complete"),
            !example$results$export$data$incomplete_source,
            identical(sort(unique(example$scores$item_id)), c("001", "007", "021")))
  for (model in c("gpt-6-luna", "gpt-6.1-terra")) {
    spec <- scoring_spec("openai", "responses", model, example$responses, example$rubric,
      prompt = prompt_spec(structured_output = "native",
                           native_mechanism = "openai.responses.text.format"),
      execution = execution_spec("batch_native"), capture = "full")
    preview <- preview_scoring(spec, item_id = "001", prepared = TRUE)$data
    stopifnot(identical(preview$availability, "exact"), identical(preview$model, model),
              identical(preview$wire_format, "openai-native-batch-v1"))
  }
  # Model a checkpointed, disposable ordinary store. A generic status query
  # would recreate both SQLite sidecars when the files are absent.
  sidecars <- file.path(example$run_dir, c("registry.sqlite3-wal", "registry.sqlite3-shm"))
  stopifnot(!file.exists(sidecars[[1L]]) || file.size(sidecars[[1L]]) == 0)
  unlink(sidecars)
  before <- snapshot()
  runs <- list_scoring_runs(project)
  stopifnot(nrow(runs) == 1L, runs$verification == "unverifiable",
            is.na(runs$run_id), is.na(runs$status), !any(file.exists(sidecars)),
            identical(snapshot(), before))

  copied <- file.path(project, "copied-run")
  moved <- file.path(project, "moved-run")
  fs::dir_copy(example$run_dir, copied)
  stopifnot(file.rename(example$run_dir, moved))
  runs <- list_scoring_runs(project)
  stopifnot(nrow(runs) == 2L, all(runs$verification == "location_mismatch"),
            all(is.na(runs$run_id)))
  for (location in c(copied, moved)) {
    stopped <- tryCatch(resume_scoring(location), error = identity)
    stopifnot(inherits(stopped, "rubricllm_run_location_mismatch"))
  }
  fs::dir_copy(moved, example$run_dir)
  before <- snapshot()
  runs <- list_scoring_runs(project)
  restored_copy <- runs[runs$location == example$run_dir, ]
  stopifnot(nrow(restored_copy) == 1L, restored_copy$verification == "location_mismatch",
            is.na(restored_copy$run_id), !any(file.exists(sidecars)),
            identical(snapshot(), before))
  archive <- file.path(project, "moved-results")
  stopifnot(file.rename(example$archive, archive))
  portable <- read_rubric_results(file.path(archive, "results.jsonl"),
                                  export = file.path(archive, "export.json"))
  stopifnot(identical(portable$results, example$results$results))

  # Force a synthetic partial cut with both admitted and unsuccessful scores.
  fixture <- file.path(project, "invalid-synthetic-result.json")
  writeLines('{"fixture_version":1,"members":{"evidence":{"outcome":"invalid_distribution"}}}',
             fixture)
  partial <- score_responses(example$spec, file.path(project, "partial-run"),
                             mock_fixture = fixture)
  exports <- export_scoring_results(partial, file.path(project, "partial-export"))
  partial_archive <- file.path(project, "moved-partial-export")
  stopifnot(file.rename(dirname(exports$results), partial_archive),
            file.rename(partial$store, file.path(project, "parked-partial-run")),
            !file.exists(partial$store))
  partial_results <- read_rubric_results(file.path(partial_archive, "results.jsonl"),
    export = file.path(partial_archive, "export.json"))
  rows <- partial_results$results
  stopifnot(partial_results$export$data$incomplete_source,
            identical(sort(unique(rows$item_id)), c("001", "007", "021")),
            all(is.na(rows$primary_score[rows$trait_id == "evidence"])),
            all(!is.na(rows$primary_score[rows$trait_id == "claim"])))
  cat("Installed synthetic scoring, passive discovery and portable results passed.\n")
}

args <- commandArgs(trailingOnly = TRUE)
check_study(args[[1L]], args[[2L]])
