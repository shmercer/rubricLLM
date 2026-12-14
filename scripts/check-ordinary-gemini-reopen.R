library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
legacy <- args[[2L]]
physical <- as.integer(args[[3L]])
explanations <- args[[4L]] == "yes"
retain_check <- args[[5L]] == "yes"

stopifnot(all(!nzchar(Sys.getenv(c("GOOGLE_API_KEY", "GEMINI_API_KEY")))))
run <- read_scoring_run("run")
id <- readLines("bundle.txt")
audit <- scoring_batch_provenance(run, id)
usage <- scoring_batch_usage(run, id)
results <- audit$results
stopifnot(identical(audit$verification, "verified"),
          identical(audit$manifest$schema_version, 4L),
          identical(audit$manifest$bundle_id, id),
          identical(audit$manifest$cut$source_manifest_sha256, run$batch$manifest_sha256),
          nrow(results) == 2L, all(results$item_id == "007"), all(results$model == run$model),
          setequal(results$trait_id, c("01", "02")),
          all(results$category_label == ifelse(results$trait_id == "01", "01", "00")),
          all(results$numeric_category_value == ifelse(results$trait_id == "01", 7, 1)),
          nrow(usage) == physical, all(usage$total_tokens == 10L))
if (explanations) {
  stopifnot(identical(results$explanation, paste("Synthetic rationale for", results$trait_id)))
} else {
  stopifnot(all(is.na(results$explanation)))
}

jsonlite::write_json(audit$members, "verified-members.json", auto_unbox = TRUE)
if (retain_check) {
  # Historical audit-only builds must reject configured-credential cuts
  # even when the R-owned routing markers are absent.
  reject_legacy <- function() {
    tryCatch(scoring_batch_provenance(run, id, backend = legacy), error = identity)
  }
  stopifnot(inherits(reject_legacy(), "rubricllm_scoring_batch_unsupported"))
  without_markers <- function() {
    paths <- file.path("run", c(".gemini-configured-v16", ".batch-submit-attempted"))
    moved <- paste0(paths, ".test-moved")
    stopifnot(all(file.rename(paths, moved)))
    on.exit(stopifnot(all(file.rename(moved, paths))), add = TRUE)
    stopifnot(inherits(reject_legacy(), "error"))
  }
  without_markers()
}
