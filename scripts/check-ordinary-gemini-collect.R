library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])

Sys.setenv(GOOGLE_API_KEY = "synthetic-gemini-developer-original")
run <- read_scoring_run("run")
original <- run$batch$accepted_jobs
events <- character()
collected <- withCallingHandlers(collect_scoring_batch(run, progress = TRUE),
  message = function(m) {
    events <<- c(events, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
stopifnot(any(grepl("Batch:", events, fixed = TRUE)))
id <- attr(collected, "bundle_id")
stopifnot(is.character(id), nchar(id) == 64L)
jobs <- read_scoring_run("run")$batch$accepted_jobs
stopifnot(length(jobs) == 1L, is.null(original) || identical(jobs, original))
writeLines(id, "bundle.txt")
