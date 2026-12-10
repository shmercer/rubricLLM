# Run with installed R and JudgmentLLM through check-installed-backend.sh.
library(rubricLLM)

args <- commandArgs(TRUE)
console <- args[[1L]]
transport <- rubricLLM:::run_backend_process

check_collection <- function(result, run, status, exit, missing) {
  stopifnot(identical(result$schema_version, 1L), identical(result$command, "batch collect"),
            identical(result$status, status), identical(result$run_id, run$run_id),
            identical(attr(result, "run"), run), identical(attr(result, "exit_status"), exit),
            identical(result$data$batch$accepted_jobs, 1L),
            identical(result$data$batch$missing_members, missing))
}

if (length(args) > 1L) {
  run <- read_scoring_run(args[[2L]])
  phase <- args[[3L]]
  stopifnot(identical(interactive(), phase == "pending"))
  collect <- function() collect_scoring_batch(run, console,
    wait_seconds = 12, poll_interval_seconds = 37.25, mock_fixture = args[[4L]],
    progress = if (!interactive()) TRUE)
  if (phase == "interrupt") {
    interrupted <- tryCatch(collect(), rubricllm_scoring_interrupted = identity)
    stopifnot(inherits(interrupted, "rubricllm_scoring_interrupted"),
              identical(interrupted$command, "batch collect"), identical(interrupted$run, run))
  } else {
    assignInNamespace("run_backend_process", function(executable, args, ...) {
      reply <- transport(executable, args, ...)
      if (identical(args[1:2], c("batch", "collect")) && !("--help" %in% args)) {
        stopifnot("--progress-jsonl" %in% args, identical(reply$stderr, ""),
                  length(strsplit(reply$stdout, "\n", fixed = TRUE)[[1L]]) == 1L)
      }
      reply
    }, "rubricLLM")
    check_collection(collect(), run, "partial", 3L, 2L)
  }
  cat("checked terminal outcome\n")
  quit(status = 0L)
}

observe_wait <- function(script, run, fixture, phase) {
  args <- c(console, run$store, phase, fixture)
  if (phase == "pending") {
    child <- processx::process$new(file.path(R.home("bin"), "R"),
      c("--vanilla", "--interactive", "--no-echo", "--args", args),
      stdin = "|", stdout = "|", stderr = "|", cleanup_tree = TRUE)
  } else {
    child <- processx::process$new(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", script, args), stdout = "|", stderr = "|", cleanup_tree = TRUE)
  }
  on.exit(child$kill_tree())
  if (phase == "pending") {
    source_command <- sprintf("source(%s)\n", encodeString(script, quote = '"'))
    stopifnot(!length(child$write_input(source_command)))
  }
  lines <- character()
  deadline <- proc.time()[["elapsed"]] + 20
  while (child$is_alive() && proc.time()[["elapsed"]] < deadline) {
    child$poll_io(100L)
    lines <- c(lines, child$read_error_lines())
    if (any(grepl("Batch: Collection started", lines, fixed = TRUE))) break
  }
  if (!any(grepl("Batch: Collection started", lines, fixed = TRUE))) {
    stop("Missing pre-exit progress in ", phase, ". R stderr: ",
         paste(c(lines, child$read_error_lines()), collapse = "\n"))
  }
  terminal_line <- "checked terminal outcome"
  stopifnot(child$is_alive(), !terminal_line %in% child$read_output_lines())
  processes <- ps::ps_children(ps::ps_handle(child$get_pid()), recursive = TRUE)
  collector <- Filter(function(process) {
    cmd <- tryCatch(ps::ps_cmdline(process), ps_error = function(e) character())
    all(c(console, "collect", "--progress-jsonl") %in% cmd) && !("--help" %in% cmd)
  }, processes)
  stopifnot(length(collector) == 1L, ps::ps_is_running(collector[[1L]]))
  if (phase == "interrupt") stopifnot(child$signal(2L))
  child$wait(20000)
  stopifnot(identical(child$get_exit_status(), 0L),
            identical(tail(child$read_all_output_lines(), 1L), terminal_line))
  lines <- c(lines, child$read_all_error_lines())
  if (phase == "pending") {
    stopifnot(any(grepl("Batch: Still collecting", lines, fixed = TRUE)),
              any(grepl("Batch: Collection wait deadline reached", lines, fixed = TRUE)),
              all(startsWith(lines, "Batch: ")))
    writeLines(lines)
  } else {
    gone <- function(process) !ps::ps_is_running(process) || ps::ps_status(process) == "zombie"
    stopifnot(tryCatch(gone(collector[[1L]]), ps_error = function(e) !ps::ps_is_running(collector[[1L]])))
  }
}

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
root <- file.path(tempdir(), "Batch progress café")
stopifnot(dir.create(root, mode = "0700"))
responses <- file.path(root, "responses.jsonl")
writeLines(c('{"schema_version":1,"item_id":"007","text":"One synthetic response."}',
             '{"schema_version":1,"item_id":"008","text":"Another synthetic response."}'),
           responses)
rubric <- rubric_spec("progress", "Writing",
                      list(rubric_trait("clarity", "Clarity", "", c(Low = 0, High = 3))))
spec <- scoring_spec("mock", "synthetic", "offline-batch", responses, rubric, 2L,
                     execution = execution_spec(mode = "batch_native"), capture = "minimal")
store <- file.path(root, "store")
prepared <- prepare_scoring_batch(spec, store, console)
run <- submit_scoring_batch(prepared, console)
stopifnot(identical(run$outcome, "submitted"), length(run$batch$accepted_jobs) == 1L)
receipt <- file.path(store, "run-handle.json")
original <- tools::md5sum(receipt)
check_receipt <- function() {
  stopifnot(identical(tools::md5sum(receipt), original), identical(read_scoring_run(store), run))
}
delayed <- file.path(root, "delayed.json")
writeLines('{"schema_version":1,"delay_seconds":60}', delayed)
observe_wait(script, run, delayed, "interrupt")
check_receipt()
observe_wait(script, run, delayed, "pending")
check_receipt()

quiet <- capture.output(partial <- collect_scoring_batch(run, console, max_result_rows = 1L,
                                                        progress = FALSE), type = "message")
stopifnot(!length(quiet))
check_collection(partial, run, "partial", 3L, 1L)
check_receipt()

bad <- file.path(root, "bad.json")
writeLines("fixture-private-marker", bad)
quiet <- capture.output(failed <- tryCatch(collect_scoring_batch(run, console, mock_fixture = bad,
  progress = TRUE), rubricllm_backend_command_error = identity), type = "message")
stopifnot(inherits(failed, "rubricllm_backend_command_error"), identical(failed$run, run),
          identical(failed$response$status, "error"),
          !any(grepl("fixture-private-marker", c(quiet, conditionMessage(failed)), fixed = TRUE)))
check_receipt()

messages <- capture.output({
  settled <- collect_scoring_batch(run, console, poll_interval_seconds = 0.25, progress = TRUE)
  if (identical(settled$status, "partial")) {
    check_collection(settled, run, "partial", 3L, settled$data$batch$missing_members)
    settled <- collect_scoring_batch(run, console, progress = TRUE)
  }
}, type = "message")
check_collection(settled, run, "ok", 0L, 0L)
stopifnot(any(grepl("Batch: Collection settled", messages, fixed = TRUE)))
quiet <- capture.output(reopened <- collect_scoring_batch(store, console), type = "message")
stopifnot(!length(quiet))
check_collection(reopened, run, "ok", 0L, 0L)
check_receipt()

audit <- transport(console,
  c("results", "provenance", "--run", run$run_id, "--store", run$store, "--json"))
stopifnot(identical(audit$status, 0L))
jobs <- read_rubric_audit(jsonlite::parse_json(audit$stdout)$data$manifest_path)$jobs
stopifnot(length(jobs) == 1L,
          identical(jobs[[1L]]$remote_id, run$batch$accepted_jobs[[1L]]$remote_id),
          identical(jobs[[1L]]$submission_id, run$batch$accepted_jobs[[1L]]$submission_id))
cat("Installed R saw progress while the collector was alive and before terminal output.\n",
    "Heartbeat, partial, settled, validation error, interrupt cleanup and quiet modes passed.\n",
    "The original receipt bytes, submission ID and job ID survived collection and recovery.\n",
    sep = "")
