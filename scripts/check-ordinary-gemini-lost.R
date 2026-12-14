library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
backend <- args[[2L]]
Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-original')
run <- read_scoring_run('run')
status <- scoring_status(run, backend=backend)
stopifnot(identical(status$data$batch$accepted_jobs, 0L),
          identical(status$data$batch$unresolved_operations, 1L))
collected <- tryCatch(collect_scoring_batch(run, backend=backend, progress=FALSE), error=identity)
stopifnot(inherits(collected, 'error') || identical(collected$status, 'partial'))
again <- tryCatch(submit_scoring_batch(run, backend=backend), error=identity)
stopifnot(inherits(again, 'error'))
cat('Uncertain create remained unresolved without resubmission.\n')
