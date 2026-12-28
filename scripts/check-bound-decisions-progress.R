options(error = function() quit(save = "no", status = 1L, runLast = FALSE))
library(rubricLLM)

args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
case <- args[[2L]]
root <- Sys.getenv("HOME")
options(rubricllm.backend = console)
store <- file.path(root, sub("^recover-", "", case))
mode <- if (startsWith(basename(store), "bulk")) "bulk_live" else "live"
files <- file.path(store, c("run-handle.json", "preparation-proof.json"))
read_bytes <- function(path) readBin(path, "raw", n = 1024L^2)
receipt <- function() lapply(files, read_bytes)
forwarded <- function() readLines(file.path(root, paste0("fixture-", basename(store)), "forwarding.jsonl"))

starts <- 0L
original <- NULL
transport <- rubricLLM:::run_backend_process
assignInNamespace("run_backend_process", function(executable, args, ...) {
  if (!identical(head(args, 2L), c("runs", "start")) || "--help" %in% args) {
    return(transport(executable, args, ...))
  }
  starts <<- starts + 1L
  if (is.null(original)) original <<- receipt()
  stopifnot(identical(receipt(), original))
  reply <- transport(executable, args, ...)
  stopifnot(identical(receipt(), original))
  if (reply$status == 79L) {
    stopifnot(identical(reply$stdout, ""))
  } else {
    stopifnot(length(strsplit(reply$stdout, "\n", fixed = TRUE)[[1L]]) == 1L,
              identical(jsonlite::parse_json(reply$stdout)$command, "runs start"))
  }
  reply
}, "rubricLLM")

check_counts <- function(data, successful, pending, unknown) {
  stopifnot(data$successful_results == successful, data$unsuccessful_results == 0L,
            data$failed_tasks == 0L, data$pending_tasks == pending,
            data$unresolved_submissions == unknown)
}

if (case %in% c("publish", "reopen")) {
  selected <- if (length(args) > 2L) args[-c(1L, 2L)] else
    c("live-gated", "bulk-gated", "independent")
  for (name in selected) {
    run <- read_scoring_run(file.path(root, name))
    address <- file.path(run$store, c("run-handle.json", "preparation-proof.json", "run-outcome.json"))
    before <- lapply(address, read_bytes)
    if (case == "publish") {
      publish_scoring_results(run, save_reference = TRUE)
    } else {
      cut <- scoring_results(run)
      independent <- endsWith(name, "independent")
      n <- if (independent) 12L else 24L
      physical <- if (independent) 12L else 2L
      usage <- scoring_usage(cut)
      stopifnot(nrow(cut$results) == n, nrow(usage) == physical,
                identical(unique(cut$results$run_id), run$run_id),
                all(cut$results$status == "complete"),
                all(cut$results$primary_score_kind == "expected"),
                all(vapply(cut$results$probabilities, function(p) {
                  identical(unname(p), c(0.1, 0.25, 0.65))
                }, logical(1))),
                all(usage$input_tokens == 120L))
    }
    stopifnot(identical(lapply(address, read_bytes), before))
  }
  stopifnot(starts == 0L)
} else if (startsWith(case, "recover-")) {
  run <- read_scoring_run(store)
  before <- forwarded()
  state <- scoring_status(run)
  stopifnot(run$outcome == "unknown", length(before) == 1L, state$data$submission_certainty$unknown == 1L)
  check_counts(state$data, 0L, 24L, 1L)

  # Simulate the first display write failing. The byte reader must detach
  # that writer and the original process must still return its partial reply.
  failures <- 0L
  display <- rubricLLM:::scoring_progress_display
  assignInNamespace("scoring_progress_display", function() {
    relay <- display()
    stopifnot(!is.null(relay))
    list(write_input = function(...) {
           failures <<- failures + 1L
           stop("synthetic display handler failure")
         }, get_input_connection = relay$get_input_connection,
         signal = relay$signal, wait = relay$wait)
  }, "rubricLLM")
  resumed <- resume_scoring(run, progress = TRUE)
  assignInNamespace("scoring_progress_display", display, "rubricLLM")
  stopifnot(failures == 1L, identical(resumed$status, "partial"),
            attr(resumed, "exit_status") == 3L, identical(resumed$run_id, run$run_id),
            resumed$data$submission_certainty$unknown == 1L,
            resumed$data$submission_certainty$accepted == 1L,
            resumed$data$decisions$invocation_unknown == 1L,
            resumed$data$decisions$known_invocations == 1L)
  check_counts(resumed$data, 12L, 12L, 1L)
  after <- forwarded()
  stopifnot(length(after) == 2L, !anyDuplicated(after), identical(after[1L], before))
  quiet <- resume_scoring(run, progress = FALSE)
  shown <- resume_scoring(run, progress = TRUE)
  # Replaying the same start can refresh the durable inspection timestamp.
  evidence <- function(response) {
    response$data$updated_at <- NULL
    response
  }
  stopifnot(identical(evidence(quiet), evidence(shown)), identical(evidence(shown), evidence(resumed)),
            identical(forwarded(), after), identical(receipt(), original),
            identical(read_scoring_run(store), run), starts == 3L)
  rejected <- tryCatch(publish_scoring_results(run), rubricllm_backend_command_error = identity)
  stopifnot(inherits(rejected, "rubricllm_backend_command_error"))
} else {
  grouped <- !endsWith(case, "independent")
  two_items <- endsWith(case, "-gated") || endsWith(case, "-lost")
  spec <- scoring_spec("openai", "decisions", "gpt-6-luna",
    file.path(root, if (two_items) "responses.csv" else "responses_demo.csv"),
    read_rubric(file.path(root, "rubric_12_traits.yaml")), schema_version = 4L,
    prompt = prompt_spec(file = file.path(root, "question.txt")), capture = "full",
    execution = execution_spec(mode, concurrency = if (case == "bulk-gated") 2L else 1L,
      cache_policy = "off", request_grouping = if (grouped) {
        list(mode = "auto", max_questions_per_request = 12L)
      } else list(mode = "single")))
  progress <- switch(case, quiet = FALSE, scripted = NULL, if (!interactive()) TRUE)
  started <- proc.time()[["elapsed"]]
  run <- tryCatch(withCallingHandlers(
    score_responses(spec, store, recovery_safe = TRUE, progress = progress, timeout = 30),
    message = function(m) stop("Progress called an R message handler.")
  ), rubricllm_backend_protocol_error = identity)
  if (!grouped) cat(sprintf("Independent score %.2fs\n", proc.time()[["elapsed"]] - started))
  saved <- read_scoring_run(store)
  if (endsWith(case, "-lost")) {
    stopifnot(inherits(run, "rubricllm_backend_protocol_error"), run$exit_status == 79L,
              identical(run$run, saved), saved$outcome == "unknown", length(forwarded()) == 1L)
  } else {
    stopifnot(identical(run, saved), run$outcome == "completed")
    check_counts(run$counts, if (two_items) 24L else 12L, 0L, 0L)
    sends <- forwarded()
    stopifnot(length(sends) == if (!grouped) 12L else if (two_items) 2L else 1L)
    if (endsWith(case, "-gated") || !grouped || case == "dropped") {
      replay <- resume_scoring(run, progress = !grouped)
      stopifnot(replay$run_id == saved$run_id, replay$run_status == "completed",
                identical(replay$data$preparation$source_manifest_sha256, run$source_manifest_sha256),
                identical(forwarded(), sends), identical(read_scoring_run(store), run))
    }
  }
  stopifnot(identical(receipt(), original), starts == if (endsWith(case, "-gated") ||
    !grouped || case == "dropped") 2L else 1L)
}
cat(case, "checked original bound scoring outcome\n")
