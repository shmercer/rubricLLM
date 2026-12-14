args <- commandArgs(trailingOnly = TRUE)
if (!(length(args) %in% c(3L, 4L))) {
  stop(paste("Usage: Rscript --vanilla export-direct.R ORIGINAL_STORE",
             "CONDITION_ID NEW_OUTPUT_DIR [EXACT_BUNDLE_ID]"), call. = FALSE)
}
condition <- args[[2L]]
if (!nzchar(trimws(condition)) || grepl("[[:cntrl:]]", condition)) {
  stop("Supply the condition ID from your study records.", call. = FALSE)
}
library(rubricLLM)

run <- read_scoring_run(args[[1L]])
# Coverage binds the original schedule, admission, and physical usage to one
# verified cut. Omitting the bundle ID selects the saved settled reference.
coverage <- if (length(args) == 4L) {
  scoring_batch_coverage(run, bundle_id = args[[4L]])
} else {
  scoring_batch_coverage(run)
}

out <- args[[3L]]
parent <- normalizePath(dirname(out), winslash = "/", mustWork = TRUE)
if (identical(parent, run$store) || startsWith(parent, paste0(run$store, "/"))) {
  stop("Choose an export directory outside the original store.", call. = FALSE)
}
if (!dir.create(out, mode = "0700")) stop("Choose a new output directory.", call. = FALSE)

cut <- coverage$cut
identity <- data.frame(condition_id = condition, provider = run$provider,
                       endpoint = run$endpoint, model_id = run$model,
                       run_id = cut$run_id, bundle_id = cut$bundle_id)
write_table <- function(table, name) {
  # Keep a single copy of the identity keys. Nested fields stay in the RDS.
  scalar <- names(table)[!vapply(table, is.list, logical(1))]
  table <- table[setdiff(scalar, names(identity))]
  rows <- cbind(identity[rep(1L, nrow(table)), , drop = FALSE], table)
  write.csv(rows, file.path(out, paste0(name, ".csv")), row.names = FALSE,
            na = "", fileEncoding = "UTF-8")
}

planned <- coverage$assessments
results <- coverage$results
admitted <- results[match(planned$task_id[planned$score_admitted], results$task_id),
                    , drop = FALSE]
score_columns <- c("item_id", "trait_id", "task_id", "request_uid", "attempt_id",
                   "primary_score", "primary_score_kind",
                   "category_label", "numeric_category_value",
                   "modal_category_label", "modal_numeric_category_value",
                   "expected_value", "provider_expected_index", "explanation",
                   "model", "tier")
write_table(admitted[score_columns], "scores")
write_table(planned, "assessments")
write_table(coverage$by_essay, "coverage-by-essay")
write_table(coverage$by_trait, "coverage-by-trait")
usage <- coverage$usage_summary
write_table(cbind(coverage$overall, planned_requests = coverage$planned_requests,
                  attempts_with_receipts = usage$n_observed_attempts,
                  attempts_without_reported_charge =
                    usage$n_observed_attempts_without_reported_charge), "coverage")
write_table(coverage$usage, "usage-by-member")
write_table(usage$tokens, "usage-tokens")
write_table(usage$reported_charges, "usage-reported-charges")
saveRDS(list(identity = identity, coverage = coverage), file.path(out, "verified-cut.rds"))
print(coverage)
