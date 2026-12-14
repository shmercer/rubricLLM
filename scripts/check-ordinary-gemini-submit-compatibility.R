library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
Sys.setenv(GOOGLE_API_KEY = "synthetic-gemini-developer-original")
run <- read_scoring_run("run")
claim <- file.path("run", ".batch-submit-attempted")
stopifnot(identical(run$outcome, "prepared"), !dir.exists(claim))

if (args[[2L]] == "reject") {
  refusal <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(!dir.exists(claim), identical(read_scoring_run("run"), run),
            inherits(refusal, "rubricllm_scoring_batch_unsupported"),
            grepl("`ordinary_gemini_batch_backend`", conditionMessage(refusal), fixed = TRUE))
} else {
  submitted <- submit_scoring_batch(run)
  stopifnot(identical(run$run_id, submitted$run_id),
            identical(run$batch$manifest_sha256, submitted$batch$manifest_sha256),
            length(submitted$batch$accepted_jobs) == 1L, dir.exists(claim))
  again <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(again, "rubricllm_batch_submission_state_error"))
}
