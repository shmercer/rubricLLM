# Public API only. Each phase runs in a fresh installed R session.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
fixture <- read_study_rubric(args[[2L]])
phase <- args[[3L]]
input <- file.path(fixture$sources, "responses_demo.csv")
prompt <- file.path(root, "question.txt")
item <- "essay_demo_001"
cases <- data.frame(
  name = c("jev-live-grouped", "jev-live-single", "jev-bulk-grouped", "jev-bulk-single",
           "jev-partial", "jev-rejection", "jev-uncertain", "gemini-single",
           "openai-quiet", "openai-progress"),
  provider = c(rep("typesafe", 7L), "gemini", "openai", "openai"),
  mode = c("live", "live", "bulk_live", "bulk_live", "live", "bulk_live", "bulk_live",
           "live", "live", "bulk_live"),
  requests = c(1L, 12L, 1L, 12L, 1L, 1L, 12L, 12L, 1L, 1L)
)
endpoints <- c(typesafe = "systemone", gemini = "decisions", openai = "decisions")
models <- c(typesafe = "jev-1.14.0", gemini = "gemini-decision-1", openai = "gpt-6-luna")
log_names <- c(typesafe = "forwards", gemini = "bound-forwards.jsonl", openai = "forwarding.jsonl")
stopifnot(!interactive(), !any(nzchar(Sys.getenv(c("TYPESAFE_API_KEY", "GOOGLE_API_KEY",
                                                  "GEMINI_API_KEY", "OPENAI_API_KEY")))))
if (phase %in% c("score", "recover")) {
  Sys.setenv(TYPESAFE_API_KEY = "SYNTHETIC_CLI_JEV_KEY", GOOGLE_API_KEY = "SYNTHETIC_CLI_GEMINI_KEY",
             ANTHROPIC_API_KEY = "r89-unrelated-synthetic-key")
}
if (phase == "score") {
  backend <- rubricllm_backend()
  original <- paste(readLines(file.path(fixture$sources, "prompts", "one_trait_score_only.txt"),
                              encoding = "UTF-8"), collapse = "\n")
  context <- strsplit(original, "{{ rubric }}", fixed = TRUE)[[1L]][[1L]]
  writeBin(study_text_bytes(paste0(context, "{{ rubric }}\n\n{{ output_instructions }}")), prompt)
  essay <- read.csv(input, encoding = "UTF-8", colClasses = "character")
  levels <- as_rubric_table(fixture$rubric)
  stopifnot(identical(essay$item_id, item))
}

snapshot <- function(paths) {
  info <- fs::file_info(paths, follow = FALSE)
  list(info = info[c("path", "inode", "size", "modification_time", "change_time")],
       hashes = vapply(paths[info$type == "file"], digest::digest, "", file = TRUE, algo = "sha256"))
}
status_identity <- function(state, run, requests) {
  stopifnot(identical(state$run_id, run$run_id), identical(state$artifacts$store, run$store),
            state$data$planned_tasks == 12L, state$data$planned_requests == requests,
            state$data$retry_operations == 0L)
  if (!is.null(run$source_manifest_sha256)) {
    stopifnot(identical(state$data$preparation$source_manifest_sha256, run$source_manifest_sha256))
  }
}

for (i in seq_len(nrow(cases))) {
  case <- cases$name[[i]]
  provider <- cases$provider[[i]]
  endpoint <- endpoints[[provider]]
  model <- models[[provider]]
  mode <- cases$mode[[i]]
  n <- cases$requests[[i]]
  jev <- provider == "typesafe"
  partial <- case == "jev-partial"
  rejected <- case == "jev-rejection"
  uncertain <- case == "jev-uncertain"
  folder <- file.path(root, case)
  store <- file.path(folder, "store")
  forwards <- function() {
    path <- file.path(folder, log_names[[provider]])
    if (file.exists(path)) readLines(path) else character()
  }
  store_paths <- function() fs::dir_ls(store, recurse = TRUE, all = TRUE)
  receipts <- file.path(store, c("run-handle.json", "preparation-proof.json"))

  if (phase == "score") {
    dir.create(folder)
    grouping <- if (n == 1L) list(mode = "auto", max_questions_per_request = 12L) else list(mode = "single")
    spec <- scoring_spec(provider, endpoint, model, input, fixture$rubric,
      schema_version = 4L, prompt = prompt_spec(file = prompt), capture = "full",
      strict_capabilities = FALSE,
      execution = execution_spec(mode, concurrency = 1L, cache_policy = "off", request_grouping = grouping))
    if (jev && i <= 4L) {
      plan <- plan_scoring(spec)$data
      preview <- preview_scoring(spec, item, backend = backend, prepared = TRUE)$data
      requests <- preview$requests
      stopifnot(plan$logical_tasks == 12L, plan$requests == n, preview$availability == "exact",
                length(requests) == n)
      members <- unlist(lapply(requests, function(x) x$decisions$questions), recursive = FALSE)
      native <- do.call(c, lapply(requests, function(x) x$body$questions))
      stopifnot(identical(vapply(members, `[[`, "", "trait_id"), fixture$traits),
                identical(vapply(members, `[[`, "", "key"), names(native)))
      for (j in seq_along(native)) {
        descriptors <- levels$descriptor[levels$trait_id == fixture$traits[[j]]]
        stopifnot(startsWith(native[[j]]$instructions, context),
                  identical(native[[j]]$criteria,
                            Map(function(label, description) list(label = label, description = description),
                                fixture$labels, descriptors, USE.NAMES = FALSE)),
                  identical(vapply(members[[j]]$scale_mapping, `[[`, "", "label"), fixture$labels),
                  identical(vapply(members[[j]]$scale_mapping, `[[`, 0, "numeric_value"), fixture$codes))
      }
    }
    launch <- tryCatch(score_responses(spec, store, recovery_safe = TRUE,
                                       progress = case == "openai-progress", timeout = 45),
                       rubricllm_backend_protocol_error = identity)
    run <- read_scoring_run(store)
    if (partial || uncertain) {
      stopifnot(inherits(launch, "rubricllm_backend_protocol_error"), launch$exit_status == 79L,
                identical(launch$run$run_id, run$run_id), run$outcome == "unknown")
    } else {
      stopifnot(identical(launch, run), run$outcome == if (rejected) "partial" else "completed")
    }
    # A read-only status query can touch SQLite's transient WAL index.
    status_paths <- function() store_paths()[basename(store_paths()) != "registry.sqlite3-shm"]
    before <- snapshot(status_paths())
    state <- scoring_status(store)
    status_identity(state, run, n)
    if (uncertain) {
      stopifnot(!length(forwards()), !file.exists(receipts[[2L]]), identical(before, snapshot(status_paths())))
    } else {
      stopifnot(length(forwards()) == n, nchar(run$source_manifest_sha256) == 64L)
    }
    if (jev && i <= 4L) {
      actual <- lapply(readLines(file.path(folder, "wire.jsonl")), jsonlite::parse_json)
      stopifnot(length(actual) == n)
      for (j in seq_len(n)) {
        stopifnot(identical(actual[[j]]$body$state, essay$text), identical(actual[[j]]$body$model, model),
                  identical(actual[[j]]$body$questions, requests[[j]]$body$questions))
      }
    }
    cat(case, run$outcome, length(forwards()), "initial synthetic forwards\n")
  } else if (phase == "recover") {
    run <- read_scoring_run(store)
    initial <- forwards()
    if (uncertain) {
      launch <- tryCatch(resume_scoring(run, timeout = 45), rubricllm_backend_protocol_error = identity)
      stopifnot(inherits(launch, "rubricllm_backend_protocol_error"), launch$exit_status == 79L,
                identical(launch$run$run_id, run$run_id), length(forwards()) == 1L)
      run <- read_scoring_run(store)
      stopifnot(nchar(run$source_manifest_sha256) == 64L)
    }
    saved <- snapshot(receipts)
    state <- resume_scoring(run, progress = case == "openai-progress", timeout = 45)
    status_identity(state, run, n)
    success <- if (rejected) 0L else if (partial || uncertain) 11L else 12L
    stopifnot(state$data$successful_results == success, state$data$attempts == n,
              state$data$unresolved_submissions == as.integer(uncertain),
              state$data$results == 12L - as.integer(uncertain), length(forwards()) == n)
    if (uncertain) {
      stopifnot(state$data$submission_certainty$unknown == 1L,
                state$data$decisions$known_invocations == 11L)
      initial <- forwards()
      repeat_state <- resume_scoring(run, timeout = 45)
      stopifnot(repeat_state$data$unresolved_submissions == 1L)
    }
    stopifnot(identical(forwards(), initial), identical(snapshot(receipts), saved))
    cat(case, success, "successful results after original-run recovery\n")
  } else if (phase == "publish") {
    run <- read_scoring_run(store)
    initial <- forwards()
    saved <- snapshot(receipts)
    cut <- tryCatch(publish_scoring_results(run, save_reference = TRUE),
                    rubricllm_backend_command_error = identity)
    if (uncertain) {
      stopifnot(inherits(cut, "rubricllm_backend_command_error"),
                !file.exists(file.path(store, "rubricllm-result-reference.json")))
    } else {
      stopifnot(nchar(cut) == 64L, identical(publish_scoring_results(run, save_reference = TRUE), cut))
    }
    stopifnot(identical(forwards(), initial), identical(snapshot(receipts), saved))
  } else if (phase == "reopen" && !uncertain) {
    before <- snapshot(store_paths())
    run <- read_scoring_run(store)
    cut <- scoring_results(store)
    scores <- as_score_table(cut)
    probs <- as_probability_table(cut)
    usage <- scoring_usage(cut)
    stopifnot(nrow(scores) == 12L, nrow(probs) == 36L, nrow(usage) == n,
              identical(sort(scores$trait_id), sort(fixture$traits)),
              all(scores$run_id == run$run_id), all(scores$item_id == item), all(scores$mode == mode),
              all(scores$provider == provider), all(scores$endpoint == endpoint), all(scores$model == model),
              all(is.na(scores$category_label)), all(is.na(scores$explanation)),
              all(usage$run_id == run$run_id), all(usage$n_score_slots == 12L / n),
              all(usage$source_manifest_sha256 == run$source_manifest_sha256),
              !anyDuplicated(usage$submission_id), all(usage$invocation_evidence == "known"),
              all(is.na(usage$reported_cost_amount)), all(is.na(usage$reported_cost_currency)),
              all(is.na(scores$input_tokens)), identical(attr(usage, "handoff_sha256"), cut$handoff_sha256),
              summary(cut)$n_submissions_without_reported_charge == n)
    for (j in seq_len(nrow(scores))) {
      row <- scores[j, ]
      at <- match(row$request_uid, usage$request_uid)
      levels <- probs[probs$task_id == row$task_id, ]
      stopifnot(row$task_id %in% usage$task_ids[[at]], identical(row$attempt_id, usage$attempt_id[[at]]),
                identical(levels$label, fixture$labels), identical(levels$numeric_value, fixture$codes))
      index <- match(row$trait_id, fixture$traits)
      failed <- rejected || (partial && index == 2L)
      if (failed) {
        stopifnot(row$status == if (rejected) "errored" else "invalid",
                  all(is.na(levels$probability)), is.na(row$expected_value), is.na(row$primary_score),
                  is.na(row$provider_expected_index), is.na(row$modal_category_label), is.na(row$confidence))
      } else {
        rounded <- jev && (n == 12L || index == 1L)
        p <- if (rounded) c(.01, .02, .97) else c(.10, .25, .65)
        stopifnot(row$status == "complete", identical(levels$probability, p),
                  isTRUE(all.equal(row$expected_value, sum(p * fixture$codes))),
                  isTRUE(all.equal(row$provider_expected_index, if (rounded) 1.95 else 1.55)),
                  identical(row$primary_score, row$expected_value), row$primary_score_kind == "expected",
                  row$modal_category_label == "2", row$modal_numeric_category_value == 2,
                  identical(row$confidence, if (provider == "gemini") .65 else .8))
      }
    }
    if (rejected) {
      rejection <- usage$transport_rejection[[1L]]
      stopifnot(identical(rejection$http_status, 400L), identical(rejection$reason, "max_tokens_exceeded"),
                identical(rejection$submission_id, usage$submission_id[[1L]]),
                all(scores$error_kind == "transport_not_submitted"), all(is.na(usage$input_tokens)))
    } else {
      stopifnot(sum(usage$input_tokens) == 120L * n)
      if (jev || provider == "gemini") stopifnot(all(lengths(usage$transport_rejection) == 0L))
    }
    if (jev) {
      unavailable <- c("output_tokens", "total_tokens", "reasoning_tokens", "cache_read_tokens", "cache_write_tokens")
      stopifnot(all(is.na(usage[unavailable])))
    }
    stopifnot(identical(scoring_results(run, cut$handoff_sha256), cut),
              identical(snapshot(store_paths()), before), length(forwards()) == n)
    cat(case, nrow(scores), n, sum(usage$input_tokens), "verified results, submissions, input tokens\n")
  }
}
if (phase == "publish") unlink(c(input, prompt))
if (phase == "reopen") {
  stopifnot(!file.exists(input), !file.exists(prompt))
  wrong <- scoring_results(file.path(root, "jev-live-grouped", "store"))$handoff_sha256
  refusal <- tryCatch(scoring_results(file.path(root, "jev-bulk-grouped", "store"), wrong),
                      rubricllm_backend_command_error = identity)
  stopifnot(inherits(refusal, "rubricllm_backend_command_error"))
}
