# Run with installed rubricLLM and the exact reviewed JudgmentLLM console.
library(rubricLLM)

main <- function(backend) {
  project <- tempfile("rubricllm-snapshots-")
  stopifnot(dir.create(project, mode = "0700"))
  on.exit(unlink(project, recursive = TRUE))
  responses <- file.path(project, "responses.csv")
  write.csv(data.frame(
    item_id = c("001", "007"), text = c("The path stayed dry.", "Rain collected in the open field.")
  ), responses, row.names = FALSE)
  rubric <- rubric_spec("water", "Water observations", list(
    rubric_trait("claim", "Claim", "State an explanation.", c(Absent = 0, Present = 4)),
    rubric_trait("evidence", "Evidence", "Use an observation.", c(Absent = 0, Present = 7))
  ))
  spec <- scoring_spec("mock", "synthetic", "synthetic-decisions",
    input = list(path = responses, format = "csv"), rubric = rubric,
    schema_version = 4L, execution = execution_spec("live", request_grouping = list(
      mode = "auto", max_questions_per_request = 2L)))

  # Set up an original sealed run without dispatch. The rest uses public R calls.
  store <- file.path(project, "zero")
  wire <- rubricLLM:::scoring_wire(spec, rebase = TRUE)
  rubricLLM:::prepare_grouped_decisions_run(wire, store, backend, 60)
  zero_digest <- publish_scoring_results(store, backend = backend, save_reference = TRUE)
  zero <- scoring_results(store, backend = backend)
  stopifnot(identical(zero$handoff_sha256, zero_digest), nrow(zero$results) == 0L,
            zero$coverage$planned_assessments == 4L, zero$coverage$planned_requests == 2L,
            zero$coverage$admitted_assessments == 0L, !zero$coverage$execution_settled,
            nrow(zero$assessments) == 4L, !any(zero$assessments$has_result),
            nrow(zero$usage) == 2L, all(is.na(zero$usage$total_tokens)))
  resume_scoring(store, backend = backend)
  later_digest <- publish_scoring_results(store, backend = backend)
  later <- scoring_results(store, later_digest, backend = backend)
  stopifnot(!identical(later_digest, zero_digest), nrow(later$results) == 4L,
            identical(scoring_results(store, backend = backend), zero))

  archive <- export_scoring_results(store, file.path(project, "archive"), backend = backend)
  stopifnot(unlink(store, recursive = TRUE) == 0L, !dir.exists(store))
  portable <- read_rubric_results(archive$results, export = archive$export)
  stopifnot(identical(portable$results$task_id, later$results$task_id),
            identical(portable$results$item_id, later$results$item_id),
            identical(portable$results$primary_score, later$results$primary_score),
            nrow(later$usage) == 2L, !anyDuplicated(later$usage$attempt_id))
  cat("Zero and completed Decisions cuts reopened at their exact hashes.\n")
  cat("Exports alone preserved scientific IDs after the disposable original was removed.\n")
}

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
main(args[[1L]])
