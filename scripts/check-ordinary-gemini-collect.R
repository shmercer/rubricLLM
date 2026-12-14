library(rubricLLM)
args <- commandArgs(TRUE); setwd(args[[1]]); console <- args[[2]]
Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-original')
run <- read_scoring_run('run')
events <- character()
collected <- withCallingHandlers(collect_scoring_batch(run,backend=console,progress=TRUE), message=function(m) { events <<- c(events, conditionMessage(m)); invokeRestart('muffleMessage') })
stopifnot(any(grepl('Batch:', events, fixed=TRUE)))
id <- attr(collected,'bundle_id'); stopifnot(is.character(id),nchar(id)==64)
run <- read_scoring_run('run')
audit <- scoring_batch_provenance(run,id,backend=console)
usage <- scoring_batch_usage(run,id,backend=console)
stopifnot(identical(audit$verification,'verified'), nrow(audit$results)==2L, sum(usage$total_tokens)==10L*nrow(usage),all(audit$results$numeric_category_value==7))
# A configured V16 cut must not be reopened using the historical verifier.
legacy <- args[[3]]
reject_legacy <- function() {
  rejected <- tryCatch(scoring_batch_provenance(run, id, backend=legacy), error=identity)
  stopifnot(inherits(rejected, 'error'))
}
reject_legacy()
# Also test the verified carrier check if both R route markers are absent.
without_markers <- function() {
  paths <- file.path('run', c('.gemini-configured-v16', '.batch-submit-attempted'))
  moved <- paste0(paths, '.test-moved')
  stopifnot(all(file.rename(paths, moved)))
  on.exit(stopifnot(all(file.rename(moved, paths))), add=TRUE)
  reject_legacy()
}
without_markers()
cat('SECOND_OK\n')
