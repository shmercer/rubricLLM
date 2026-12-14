library(rubricLLM)
args <- commandArgs(TRUE); setwd(args[[1]]); console <- args[[2]]
run <- read_scoring_run('run')
Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-changed')
wrong <- tryCatch(collect_scoring_batch(run, backend=console, progress=FALSE), error=identity)
stopifnot(inherits(wrong,'error'))
Sys.unsetenv('GOOGLE_API_KEY')
Sys.setenv(GEMINI_API_KEY='synthetic-gemini-developer-original')
wrong_source <- tryCatch(collect_scoring_batch(run, backend=console, progress=FALSE), error=identity)
stopifnot(inherits(wrong_source,'error'))
if (length(run$batch$accepted_jobs)) {
  bad <- run
  bad$batch$accepted_jobs[[1]]$remote_id <- 'batches/Wrong_Job'
  mismatch <- tryCatch(collect_scoring_batch(bad, backend=console, progress=FALSE), error=identity)
  stopifnot(inherits(mismatch, 'rubricllm_run_storage_error'))
}
