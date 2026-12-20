# Run with an installed rubricLLM and the verified common console.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
project <- normalizePath(args[[1L]], winslash = "/")
store <- file.path(project, "ordinary")
phase <- args[[2L]]
make_spec <- function(input) {
  rubric <- rubric_spec("observation", "Observation", list(
    rubric_trait("claim", "Claim", "Assess the claim.", c(Absent = 0, Present = 4)),
    rubric_trait("evidence", "Evidence", "Assess the observation.", c(Absent = 0, Present = 7))
  ))
  scoring_spec(
    "mock", "synthetic", "offline-live", list(path = input, format = "csv"), rubric, schema_version = 4L,
    execution = execution_spec("live", request_grouping = list(mode = "auto",
                                                              max_questions_per_request = 2L))
  )
}
input <- file.path(project, "essays.csv")
if (phase == "interrupt") {
  write.csv(data.frame(item_id = c("001", "007", "021", "033"),
                       text = rep("A leaf landed in water.", 4L)), input, row.names = FALSE)
  spec <- make_spec(input)
  tryCatch(score_responses(spec, store, progress = FALSE),
           rubricllm_scoring_interrupted = function(e) quit(save = "no", status = 130L))
  stop("Expected to interrupt ordinary scoring before its result returned.")
}

console <- Sys.getenv("RUBRICLLM_BACKEND")
command <- function(run, action, extra = character()) {
  output <- system2(console, shQuote(c(action, "--run", run$run_id, "--store", run$store, extra, "--json")),
                    stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(output, "status"))) stop(paste(output, collapse = "\n"))
  jsonlite::parse_json(tail(output, 1L))$data
}
expect_untrusted <- function(operation) {
  error <- tryCatch(operation(), error = identity)
  stopifnot(inherits(error, "rubricllm_run_identity_error"))
}
if (phase == "pre-seal") {
  store <- file.path(project, "timed-out")
  error <- tryCatch(score_responses(make_spec(input), store, backend = args[[3L]],
                                    timeout = 1, progress = FALSE), error = identity)
  stopifnot(inherits(error, "rubricllm_backend_process_error"), file.exists(args[[4L]]))
  unsent <- read_scoring_run(store)
  stopifnot(is.null(unsent$source_manifest_sha256),
            list_scoring_runs(store)$verification == "unverifiable")
  expect_untrusted(function() resume_scoring(unsent))
  # A valid later preparation made under the saved identity cannot supply
  # authority the interrupted R call never persisted.
  prepared <- command(unsent, c("runs", "prepare"),
                      c("--config", file.path(store, "scoring.json"),
                        "--preparation-identity", unsent$preparation_identity))
  stopifnot(prepared$results == 0L)
  expect_untrusted(function() resume_scoring(unsent))
  expect_untrusted(function() publish_scoring_results(unsent))
  stopifnot(command(unsent, c("runs", "status"))$results == 0L)
  cat("Pre-seal timeout failed closed even after a valid late preparation.\n")
  quit(save = "no", status = 0L)
}
if (phase == "uncertain") {
  store <- file.path(project, "hard-loss")
  fixture <- file.path(project, "hard-loss-input.csv")
  write.csv(data.frame(item_id = c("001", "007"), text = c("First observation.", "Second observation.")),
            fixture, row.names = FALSE)
  error <- tryCatch(score_responses(make_spec(fixture), store, backend = args[[3L]], progress = FALSE),
                    error = identity)
  stopifnot(inherits(error, "rubricllm_backend_protocol_error"), file.exists(args[[4L]]))
  original <- read_scoring_run(store)
  before <- scoring_status(original)
  stopifnot(identical(before$data$saved_run$source_manifest_sha256, original$source_manifest_sha256),
            before$data$submission_certainty$unknown == 1L, before$data$results == 0L)
  after <- resume_scoring(original)
  cut <- scoring_results(original, publish_scoring_results(original))
  unknown <- cut$usage$invocation_evidence == "unknown"
  stopifnot(after$data$submission_certainty$unknown == 1L,
            after$data$attempts == 2L, cut$coverage$unresolved_attempts == 1L,
            cut$coverage$planned_assessments == 4L, cut$coverage$admitted_assessments == 2L,
            nrow(cut$usage) == 2L, sum(unknown) == 1L,
            cut$usage$usage_selection[unknown] == "unavailable",
            is.na(cut$usage$usage_source[unknown]), is.na(cut$usage$total_tokens[unknown]),
            cut$usage$invocation_evidence[!unknown] == "known",
            cut$usage$usage_selection[!unknown] == "revision", nrow(cut$results) == 2L,
            all(cut$results$attempt_id == cut$usage$attempt_id[!unknown]),
            !anyDuplicated(cut$usage[c("request_uid", "attempt_id")]))
  cat("Hard loss retained the uncertain physical attempt without resending it.\n")
  quit(save = "no", status = 0L)
}

stopifnot(phase == "restart")
snapshot <- function() tools::md5sum(list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE))
before <- snapshot()
found <- list_scoring_runs(project)
stopifnot(identical(snapshot(), before), nrow(found) == 1L, found$location == store, found$interrupted)
original <- read_scoring_run(found$location)
status <- scoring_status(original)
stopifnot(identical(status$data$saved_run$run_id, original$run_id),
          status$data$planned_tasks == 8L, status$data$planned_requests == 4L)
cut <- publish_scoring_results(original)
prior <- scoring_results(original, cut)
stopifnot(prior$coverage$planned_assessments == 8L,
          prior$coverage$planned_requests == 4L,
          prior$coverage$admitted_assessments < 8L)
portable <- export_scoring_results(original, file.path(project, "portable-partial"))
resumed <- resume_scoring(original, progress = FALSE)
stopifnot(identical(resumed$run_id, original$run_id),
          identical(scoring_status(store)$run_status, resumed$run_status))
current <- scoring_results(original, publish_scoring_results(original))
stopifnot(current$coverage$planned_assessments == 8L,
          current$coverage$admitted_assessments > prior$coverage$admitted_assessments,
          identical(scoring_results(original, cut)$coverage, prior$coverage),
          !anyDuplicated(current$usage[c("run_id", "request_uid", "attempt_id")]))

parked <- file.path(project, "parked")
stopifnot(dir.create(parked))
directory_identity <- fs::file_info(store)[c("device_id", "inode", "birth_time")]
local <- c("scoring.json", "run-handle.json", "run-outcome.json", "preparation-proof.json")
contents <- setdiff(list.files(store, all.files = TRUE, no.. = TRUE, full.names = TRUE), file.path(store, local))
stopifnot(all(file.rename(contents, file.path(parked, basename(contents)))))
write.csv(data.frame(item_id = "099", text = "A substituted source."), input, row.names = FALSE)
replacement <- command(original, c("runs", "prepare-identity"))$preparation_identity
replacement_status <- command(original, c("runs", "prepare"),
                              c("--config", file.path(store, "scoring.json"),
                                "--preparation-identity", replacement))
stopifnot(identical(fs::file_info(store)[names(directory_identity)], directory_identity),
          replacement_status$preparation$source_manifest_sha256 != original$source_manifest_sha256,
          replacement_status$results == 0L)
replacement_cut <- command(original, c("results", "publish-decisions"), "--snapshot")$handoff_sha256
stopifnot(list_scoring_runs(store)$verification == "unverifiable")
expect_untrusted(function() resume_scoring(store))
expect_untrusted(function() publish_scoring_results(store))
stopifnot(inherits(tryCatch(scoring_results(store, replacement_cut), error = identity), "error"))
expect_untrusted(function() export_scoring_results(store, file.path(project, "replaced-export")))
stopifnot(command(original, c("runs", "status"))$results == 0L)
stopifnot(unlink(store, recursive = TRUE) == 0L)
archived <- read_rubric_results(portable$results, export = portable$export)
planned <- prior$assessments[c("item_id", "trait_id")]
admitted <- archived$results[c("item_id", "trait_id", "primary_score")]
analysis <- merge(planned, admitted, by = c("item_id", "trait_id"), all.x = TRUE)
stopifnot(!file.exists(store), archived$export$data$incomplete_source,
          nrow(analysis) == 8L, anyNA(analysis$primary_score),
          setequal(analysis$item_id, c("001", "007", "021", "033")))
cat("Interrupted ordinary Decisions continued the original sealed run. Same-directory replacement could not resume or publish.\n")
