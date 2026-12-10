options(error = function() quit(save = "no", status = 1L, runLast = FALSE))
library(rubricLLM)

args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
case <- args[[2L]]
root <- Sys.getenv("HOME")
stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")))

if (case == "reopen") {
  run <- read_scoring_run(file.path(root, "interrupt"))
  forwarding <- file.path(root, "fixture-interrupt", "forwarding.jsonl")
  before <- readLines(forwarding)
  current <- scoring_status(run, console)
  refused <- tryCatch(resume_scoring(run, console), rubricllm_run_identity_error = identity)
  stopifnot(run$outcome == "unknown", current$artifacts$store == run$store,
            current$data$unresolved_submissions == 1L,
            identical(refused$run, run), length(before) == 1L,
            identical(readLines(forwarding), before), identical(read_scoring_run(run$store), run))
  cat("Fresh R retained the original unknown outcome and refused to resend.\n")
} else {
  fixture <- read_rubric(file.path(root, "rubric_12_traits.yaml"))
  mode <- if (startsWith(case, "bulk")) "bulk_live" else "live"
  partial <- endsWith(case, "-partial")
  interrupted <- endsWith(case, "interrupt")
  stopped <- startsWith(case, "stopped-")
  spec <- scoring_spec("openai", "decisions", "gpt-6-luna", file.path(root, "responses.csv"),
    fixture, schema_version = 4L, prompt = prompt_spec(file = file.path(root, "question.txt")),
    capture = if (interrupted) "minimal" else "full",
    execution = execution_spec(mode, concurrency = if (mode == "bulk_live") 2L else 1L,
      cache_policy = "off", request_grouping = list(mode = "auto", max_questions_per_request = 12L)))
  store <- file.path(root, case)
  progress <- switch(case, quiet = FALSE, scripted = NULL, explicit = TRUE, NULL)
  streaming <- !case %in% c("quiet", "scripted", "legacy")
  runs <- probes <- receipts <- 0L
  if (stopped) {
    start_display <- rubricLLM:::scoring_progress_display
    assignInNamespace("scoring_progress_display", function() {
      relay <<- start_display()
      stopifnot(relay$is_alive(), relay$signal(tools::SIGSTOP))
      relay
    }, "rubricLLM")
  }
  transport <- rubricLLM:::run_backend_process
  assignInNamespace("run_backend_process", function(executable, args, ...) {
    if (identical(args, "--capabilities")) probes <<- probes + 1L
    if (args[[1L]] != "run") return(transport(executable, args, ...))
    runs <<- runs + 1L
    if (stopped) on.exit(transport_ended <<- proc.time()[["elapsed"]])
    stopifnot(identical(executable, console),
              identical(args, c("run", "--config", file.path(store, "scoring.json"), "--store", store,
                                "--json", "--scoring-receipt", if (streaming) "--progress-jsonl")),
              read_scoring_run(store)$outcome == "unknown")
    result <- transport(executable, args, ...)
    stopifnot(identical(result$stderr, ""),
              length(strsplit(result$stdout, "\n", fixed = TRUE)[[1L]]) == 1L,
              !is.null(rubricLLM:::read_scoring_receipt(result, mode)),
              result$status == if (partial) 3L else 0L)
    receipts <<- receipts + 1L
    result
  }, "rubricLLM")

  # User message handlers must be independent of native stderr display.
  result <- tryCatch(withCallingHandlers(
    score_responses(spec, store, backend = console, timeout = 30, progress = progress),
    message = function(m) stop("Scoring progress called a user message handler.")
  ), interrupt = identity)
  if (stopped) {
    stopifnot(!relay$is_alive(), proc.time()[["elapsed"]] - transport_ended < 1)
  }
  stopifnot(runs == 1L, probes == as.integer(!case %in% c("quiet", "scripted")))
  stored <- read_scoring_run(store)
  if (interrupted) {
    stopifnot(inherits(result, "rubricllm_scoring_interrupted"), receipts == 0L,
              identical(result$run, stored), stored$outcome == "unknown",
              is.null(stored$run_id), is.null(stored$exit_status))
  } else {
    stopifnot(receipts == 1L, identical(result, stored),
              result$outcome == if (partial) "partial" else "completed",
              result$counts$successful_results == if (partial) 12L else 24L)
  }
  cat(case, "checked original scoring outcome\n")
}
