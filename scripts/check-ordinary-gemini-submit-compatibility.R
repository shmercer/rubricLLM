library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
Sys.setenv(GOOGLE_API_KEY = "synthetic-gemini-developer-original",
           OPENAI_API_KEY = "synthetic-unrelated-provider")
run <- read_scoring_run("run")
claim <- file.path("run", ".batch-submit-attempted")
stopifnot(identical(run$outcome, "prepared"), !dir.exists(claim))

action <- args[[2L]]
if (action == "reject") {
  refusal <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(!dir.exists(claim), identical(read_scoring_run("run"), run),
            inherits(refusal, "rubricllm_scoring_batch_unsupported"),
            grepl("`gemini_batch_preparation_proof_backend`", conditionMessage(refusal), fixed = TRUE))
} else if (action %in% c("proof-refuses", "protocol-refuses")) {
  refusal <- tryCatch(submit_scoring_batch(run), error = identity)
  expected <- if (action == "proof-refuses") "rubricllm_backend_command_error" else
    "rubricllm_backend_protocol_error"
  stopifnot(inherits(refusal, expected),
            identical(refusal$command, "batch verify-gemini-preparation"),
            !dir.exists(claim), identical(read_scoring_run("run"), run))
} else if (action == "owned-refuses") {
  refusal <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(refusal, "rubricllm_backend_command_error"),
            identical(refusal$command, "batch submit"), dir.exists(claim))
  again <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(again, "rubricllm_batch_submission_state_error"))
} else {
  submitted <- submit_scoring_batch(run)
  stopifnot(identical(run$run_id, submitted$run_id),
            identical(run$batch$manifest_sha256, submitted$batch$manifest_sha256),
            length(submitted$batch$accepted_jobs) == 1L, dir.exists(claim))
  again <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(again, "rubricllm_batch_submission_state_error"))
}
