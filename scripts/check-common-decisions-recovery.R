# Run with an installed rubricLLM and the verified common console.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
project <- normalizePath(args[[1L]], winslash = "/")
store <- file.path(project, "ordinary")
if (args[[2L]] == "interrupt") {
  rubric <- rubric_spec("observation", "Observation", list(
    rubric_trait("claim", "Claim", "Assess the claim.", c(Absent = 0, Present = 4)),
    rubric_trait("evidence", "Evidence", "Assess the observation.", c(Absent = 0, Present = 7))
  ))
  input <- file.path(project, "essays.csv")
  write.csv(data.frame(item_id = c("001", "007", "021", "033"),
                       text = rep("A leaf landed in water.", 4L)), input, row.names = FALSE)
  spec <- scoring_spec(
    "mock", "synthetic", "offline-live", list(path = input, format = "csv"), rubric, schema_version = 4L,
    execution = execution_spec("live", request_grouping = list(mode = "auto",
                                                              max_questions_per_request = 2L))
  )
  tryCatch(score_responses(spec, store, progress = FALSE),
           rubricllm_scoring_interrupted = function(e) quit(save = "no", status = 130L))
  stop("Expected to interrupt ordinary scoring before its result returned.")
}

stopifnot(args[[2L]] == "restart")
snapshot <- function() tools::md5sum(list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE))
before <- snapshot()
found <- list_scoring_runs(project)
stopifnot(identical(snapshot(), before), nrow(found) == 1L, found$location == store, found$interrupted)
original <- read_scoring_run(found$location)
status <- scoring_status(original)
stopifnot(identical(status$data$saved_run$run_id, original$run_id),
          status$data$planned_tasks == 8L, status$data$planned_requests == 4L)
cut <- publish_scoring_results(original)
prior <- scoring_results(original, cut)
stopifnot(prior$coverage$planned_assessments == 8L,
          prior$coverage$planned_requests == 4L,
          prior$coverage$admitted_assessments < 8L)
portable <- export_scoring_results(original, file.path(project, "portable-partial"))
resumed <- resume_scoring(original, progress = FALSE)
stopifnot(identical(resumed$run_id, original$run_id),
          identical(read_scoring_run(store)$run_status, resumed$run_status))
current <- scoring_results(original, publish_scoring_results(original))
stopifnot(current$coverage$planned_assessments == 8L,
          current$coverage$admitted_assessments > prior$coverage$admitted_assessments,
          identical(scoring_results(original, cut)$coverage, prior$coverage),
          !anyDuplicated(current$usage[c("run_id", "request_uid", "attempt_id")]))

parked <- file.path(project, "parked")
stopifnot(file.rename(store, parked))
archived <- read_rubric_results(portable$results, export = portable$export)
planned <- prior$assessments[c("item_id", "trait_id")]
admitted <- archived$results[c("item_id", "trait_id", "primary_score")]
analysis <- merge(planned, admitted, by = c("item_id", "trait_id"), all.x = TRUE)
stopifnot(!file.exists(store), archived$export$data$incomplete_source,
          nrow(analysis) == 8L, anyNA(analysis$primary_score),
          setequal(analysis$item_id, c("001", "007", "021", "033")))
fs::dir_copy(parked, store)
failure <- tryCatch(resume_scoring(store), error = identity)
stopifnot(inherits(failure, "rubricllm_run_location_mismatch"))
cat("Interrupted ordinary Decisions reopened and continued from the original run.\n")
