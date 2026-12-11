# The existing installed-backend check provides the verified wheel and fixture.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

args <- commandArgs(trailingOnly = TRUE)
console <- args[[1L]]
fixture <- read_study_rubric(args[[2L]])
case <- args[[3L]]
model <- args[[4L]]
order <- args[[5L]]
audit_console <- args[[6L]]
phase <- args[[7L]]
ordinary <- identical(phase, "prepare") && identical(args[8L], "ordinary")
store <- file.path(case, "store")
item <- "essay_demo_001"
grouped <- identical(model, "gpt-6-luna")
if (ordinary && !grouped) {
  fixture$traits <- fixture$traits[1L]
  fixture$rubric$traits <- fixture$rubric$traits[1L]
}
labels <- setNames(rep(fixture$labels, length.out = length(fixture$traits)), fixture$traits)
explanations <- setNames(paste("Synthetic caf\u00e9, trait", seq_along(fixture$traits)), fixture$traits)
groups <- if (grouped) list(fixture$traits) else as.list(fixture$traits)

audit_at <- function(run, path) {
  bundle_id <- jsonlite::read_json(path)$bundle_id
  scoring_batch_provenance(run, bundle_id, audit_console)
}

check_collect_binding <- function(run, config) {
  manifest <- jsonlite::read_json(run$batch$manifest)
  source <- Filter(function(source) identical(source$role, "configuration"), manifest$sources)
  config_bytes <- readBin(config, "raw", n = file.size(config))
  requested <- jsonlite::parse_json(rawToChar(config_bytes))
  frozen <- jsonlite::parse_json(rawToChar(
    study_artifact_bytes(dirname(run$batch$manifest), manifest$specification)
  ))
  fields <- c("schema_version", "provider", "endpoint", "model", "generation")
  controls <- c("mode", "grouping", "explanations", "cache_policy")
  stopifnot(identical(manifest$schema_version, 13L), identical(manifest$configuration_location, config),
            length(source) == 1L, identical(source[[1L]]$original_location, config),
            identical(source[[1L]]$raw_sha256, study_sha256(config_bytes)),
            identical(frozen[fields], requested[fields]),
            identical(frozen$execution[controls], requested$execution[controls]),
            identical(frozen$generation$reasoning$effort, "medium"),
            identical(frozen$prompt$output_order, "explanations_first"))
  config_bytes
}

if (identical(phase, "prepare")) {
  original <- file.path(fixture$sources, "prompts", if (grouped) {
    "all_12_score_explanation.txt"
  } else {
    "one_trait_score_explanation.txt"
  })
  lines <- readLines(original, encoding = "UTF-8")
  rubric_line <- which(lines == "{{ rubric }}")
  stopifnot(length(rubric_line) == 1L)
  template <- file.path(case, "scored-exemplars.txt")
  writeLines(append(lines, c("", "{{ exemplars }}"), after = rubric_line), template, useBytes = TRUE)
  exemplar_ids <- c("001", "002")
  exemplar_text <- c("Reference A introduces the topic clearly. \u96ea", "Reference B lacks a clear position.")
  exemplar_scores <- list(
    setNames(rep(c("2", "1"), length.out = length(fixture$traits)), fixture$traits),
    setNames(rep(c("0", "2"), length.out = length(fixture$traits)), fixture$traits)
  )
  examples <- Map(function(id, text, scores) rubric_exemplar(id, text, scores = scores),
                  exemplar_ids, exemplar_text, exemplar_scores)
  reasoning <- if (grouped) list(effort = "medium") else list(effort = "high", mode = "pro")
  spec <- scoring_spec("openai", "responses", model,
    file.path(fixture$sources, "responses_demo.csv"), fixture$rubric,
    exemplars = examples, capture = "full", strict_capabilities = FALSE,
    generation = do.call(generation_spec, c(list(max_output_tokens = 8192L), reasoning)),
    execution = execution_spec(mode = "batch_native", grouping = if (grouped) "grouped" else "independent",
      explanations = TRUE, cache_policy = "off"),
    prompt = prompt_spec(file = template, output_order = order, structured_output = "native",
      native_mechanism = "openai.responses.text.format"))
  plan <- plan_scoring(spec, console)$data
  preview <- preview_scoring(spec, item, backend = console, prepared = TRUE)$data
  stopifnot(identical(plan$response_count, 1L), identical(plan$logical_tasks, length(fixture$traits)),
            plan$requests == length(groups), identical(preview$availability, "exact"),
            length(preview$requests) == length(groups))
  run <- prepare_scoring_batch(spec, store, console)
  stopifnot(identical(run$outcome, "prepared"), identical(run$batch$summary$accepted_jobs, 0L))
  reply <- processx::run(console, c("results", "provenance", "--run", run$run_id,
    "--store", store, "--json"), timeout = 30000)
  report <- jsonlite::parse_json(reply$stdout)
  audit <- read_rubric_audit(report$data$manifest_path)
  stopifnot(length(audit$jobs) == 1L, length(audit$members) == length(groups),
            nrow(audit$results) == 0L, !length(audit$operations),
            identical(audit$manifest$cut$source_manifest_sha256, run$batch$manifest_sha256))
  job <- audit$jobs[[1L]]$preparation
  run_dir <- dirname(run$batch$manifest)
  upload <- study_artifact_bytes(run_dir, job$input)
  upload_rows <- strsplit(rawToChar(upload), "\n", fixed = TRUE)[[1L]]
  stopifnot(length(upload_rows) == length(groups), identical(tail(upload, 1L), charToRaw("\n")),
            identical(job$context$sdk_version, "3.42.1"))
  keys <- switch(order, together = "scores", scores_first = c("scores", "explanations"),
                 explanations_first = c("explanations", "scores"))
  outputs <- list()
  for (i in seq_along(groups)) {
    request <- preview$requests[[i]]
    member <- audit$members[[i]]$preparation
    trait_ids <- groups[[i]]
    body <- request$body
    native <- body$text$format
    properties <- native$schema$properties
    branches <- properties$scores$items$anyOf
    row <- paste0('{"custom_id":"', member$member_key,
                  '","method":"POST","url":"/v1/responses","body":', request$payload_text, "}")
    prompt <- request$prompt_text
    lines <- strsplit(prompt, "\n", fixed = TRUE)[[1L]]
    positions <- match(paste0("Exemplar ", exemplar_ids, " (reference data):"), lines)
    stopifnot(!anyNA(positions), positions[[1L]] < positions[[2L]],
              identical(lines[positions + 1L], exemplar_text),
              all(startsWith(lines[positions + 2L], "Scores: ")))
    actual_scores <- lapply(substring(lines[positions + 2L], 9L), jsonlite::parse_json)
    for (j in seq_along(examples)) {
      expected_scores <- exemplar_scores[[j]]
      stopifnot(setequal(names(actual_scores[[j]]), names(expected_scores)),
                identical(actual_scores[[j]][names(expected_scores)], as.list(expected_scores)))
    }
    stopifnot(identical(vapply(request$tasks, `[[`, "", "trait_id"), trait_ids),
              identical(request$exemplar_ids, as.list(exemplar_ids)),
              identical(study_text_bytes(prompt), study_artifact_bytes(run_dir, member$prompt)),
              identical(study_text_bytes(request$payload_text), study_artifact_bytes(run_dir, member$payload)),
              identical(study_text_bytes(upload_rows[[i]]), study_text_bytes(row)),
              identical(member$row_sha256, study_sha256(study_text_bytes(paste0(row, "\n")))),
              identical(body$reasoning, reasoning), identical(body$max_output_tokens, 8192L),
              identical(body$prompt_cache_options, list(mode = "explicit")),
              identical(body$store, FALSE), !any(c("temperature", "top_p") %in% names(body)),
              identical(native$strict, TRUE), identical(names(properties), keys),
              identical(native$schema$required, as.list(keys)),
              identical(vapply(branches, function(branch) branch$properties$trait_id$enum[[1L]], ""), trait_ids),
              all(vapply(branches, function(branch) {
                identical(branch$properties$category_label$enum, as.list(fixture$labels)) &&
                  identical("explanation" %in% names(branch$properties), order == "together")
              }, logical(1))))
    scores <- lapply(trait_ids, function(trait) list(trait_id = trait, category_label = labels[[trait]]))
    if (identical(order, "together")) {
      output <- list(scores = lapply(scores, function(score) {
        c(score, explanation = explanations[[score$trait_id]])
      }))
    } else {
      stopifnot(identical(properties$explanations$items$properties$trait_id$enum, as.list(trait_ids)))
      output <- list(scores = scores, explanations = lapply(trait_ids, function(trait) {
        list(trait_id = trait, text = explanations[[trait]])
      }))[keys]
    }
    outputs[[member$member_key]] <- output
  }
  jsonlite::write_json(list(run_id = run$run_id, seal = run$batch$manifest_sha256,
    input_path = file.path(run_dir, job$input$relative_path), input_bytes = length(upload),
    payloads = lapply(audit$members, function(member) member$preparation$payload$sha256),
    outputs = outputs), file.path(case, "prepared.json"), auto_unbox = TRUE)
} else if (phase %in% c("pending", "partial", "settle")) {
  stopifnot(grouped, identical(order, "explanations_first"), !nzchar(Sys.getenv("OPENAI_API_KEY")))
  run <- read_scoring_run(store)
  prepared <- jsonlite::read_json(file.path(case, "prepared.json"))
  previous <- audit_at(run, args[[9L]])
  config <- file.path(store, "scoring.json")
  config_bytes <- check_collect_binding(run, config)
  collect <- function(target, ...) {
    collect_scoring_batch(target, args[[8L]], api_key = "synthetic-batch-key",
                          openai_study_seal = prepared$seal, ...)
  }
  result <- switch(phase,
    pending = collect(run, wait_seconds = 4, deadline_seconds = 2,
                      poll_interval_seconds = 0.25, max_io_steps = 1L),
    partial = collect(store, deadline_seconds = 10, max_result_rows = 1L),
    settle = collect(store, deadline_seconds = 10, max_polls = 1L)
  )
  settled <- phase == "settle"
  stopifnot(identical(result$schema_version, 1L), identical(result$command, "batch collect"),
            identical(attr(result, "backend_version"), run$backend_version),
            identical(attr(result, "exit_status"), if (settled) 0L else 3L),
            identical(result$status, if (settled) "ok" else "partial"),
            identical(result$error$category, if (settled) NULL else "partial_completion"),
            identical(result$run_id, prepared$run_id), identical(result$artifacts$store, run$store),
            identical(result$artifacts$manifest, run$batch$manifest),
            identical(result$data$source_manifest_sha256, prepared$seal),
            identical(attr(result, "run"), run), identical(read_scoring_run(store), run),
            identical(result$data$batch$accepted_jobs, 1L),
            identical(result$data$batch$unresolved_operations, 0L),
            identical(result$data$batch$conflicts, 0L),
            identical(result$data$batch$missing_members, if (phase == "pending") 1L else 0L),
            identical(result$data$batch$recovery_required, !settled),
            nrow(previous$results) == if (settled) 12L else 0L,
            identical(readBin(config, "raw", n = file.size(config)), config_bytes),
            !nzchar(Sys.getenv("OPENAI_API_KEY")))
  if (settled) {
    stopifnot(previous$manifest$cut$member_receipt_count == 1L,
              identical(previous$results$status, rep("complete", 12L)))
  } else {
    stopifnot(previous$manifest$cut$member_receipt_count == 0L)
  }
  cat(sprintf("Installed R collect %s: exit %d, %d missing members.\n",
              phase, attr(result, "exit_status"), result$data$batch$missing_members))
} else {
  stopifnot(identical(phase, "reopen"), !nzchar(Sys.getenv("OPENAI_API_KEY")))
  run <- read_scoring_run(store)
  local_status <- scoring_status(run, console)
  retry <- tryCatch(resume_scoring(run, console, retry_task_ids = "synthetic-task", retry_id = "01"),
                    error = identity)
  submit <- tryCatch(submit_scoring_batch(run, console), error = identity)
  stopifnot(identical(local_status$run_id, run$run_id), identical(local_status$data$batch$accepted_jobs, 1L),
            inherits(retry, "rubricllm_scoring_batch_unsupported"),
            inherits(submit, "rubricllm_batch_submission_state_error"))
  interrupted <- audit_at(run, args[[8L]])
  final <- audit_at(run, args[[9L]])
  operation <- function(audit, kind) Filter(function(x) identical(x$intent$kind, kind), audit$operations)[[1L]]
  create <- operation(final, "create")
  job <- final$jobs[[1L]]
  scores <- as_score_table(final)
  stopifnot(nrow(interrupted$results) == 0L, is.null(interrupted$jobs[[1L]]$remote_id),
            length(interrupted$operations) == 2L, length(final$operations) == 2L,
            identical(operation(interrupted, "create")$intent, create$intent),
            identical(operation(interrupted, "upload"), operation(final, "upload")),
            identical(lapply(interrupted$members, `[[`, "preparation"),
                      lapply(final$members, `[[`, "preparation")),
            identical(create$receipt$outcome, "accepted"), identical(create$receipt$remote_id, job$remote_id),
            identical(create$intent$instance_id, job$submission_id), identical(job$remote_id, "batch_1"),
            identical(final$verification, "verified"), nrow(scores) == 12L,
            setequal(scores$trait_id, fixture$traits), all(scores$item_id == item),
            all(scores$model == model), all(scores$run_id == run$run_id),
            all(scores$manifest_sha256 == run$batch$manifest_sha256),
            all(scores$status == "complete"), identical(scores$category_label, unname(labels[scores$trait_id])),
            identical(scores$numeric_category_value, as.numeric(labels[scores$trait_id])),
            identical(scores$explanation, unname(explanations[scores$trait_id])),
            all(vapply(scores$probabilities, is.null, logical(1))), all(is.na(scores$expected_value)))
  usage <- scoring_batch_usage(run, final$manifest$bundle_id, audit_console)
  stopifnot(nrow(usage) == length(groups), identical(usage$n_results, lengths(groups)),
            all(usage$submission_id == job$submission_id), all(usage$total_tokens == 30),
            all(usage$reasoning_tokens == 2), all(is.na(usage$reported_cost_amount)))
  if (length(args) == 11L) {
    projected <- audit_at(run, args[[10L]])
    operation_file <- function(audit) {
      Filter(function(file) identical(file$name, "operations.jsonl"), audit$manifest$files)
    }
    projected_operations <- operation_file(projected)
    stopifnot(is.null(operation(interrupted, "create")$receipt),
              identical(projected$operations, final$operations),
              length(projected_operations) == 1L, identical(projected_operations, operation_file(final)),
              nrow(usage) == 1L, usage$input_tokens == 20, usage$output_tokens == 10,
              identical(scores$primary_score_kind, rep("category_code", 12L)))
    # Exercise rejection after the terminal audit so the altered file's identity
    # cannot affect the successful collection on the original synthetic store.
    collector <- args[[11L]]
    seal <- run$batch$manifest_sha256
    collect_error <- function(target = run, key = "synthetic-batch-key", digest = seal) {
      tryCatch(collect_scoring_batch(target, collector, api_key = key,
        openai_study_seal = digest), error = identity)
    }
    wrong_seal <- collect_error(digest = strrep("0", 64L))
    copied_store <- file.path(case, "copied-receipt")
    dir.create(copied_store)
    stopifnot(file.copy(file.path(store, "run-handle.json"), copied_store))
    wrong_store <- collect_error(copied_store)
    wrong_key <- collect_error(key = "synthetic-other-key")
    stopifnot(grepl("original Responses preparation", conditionMessage(wrong_seal), fixed = TRUE),
              inherits(wrong_store, "rubricllm_run_storage_error"),
              inherits(wrong_key, "rubricllm_backend_command_error"),
              identical(wrong_key$exit_status, 2L), identical(wrong_key$category, "validation"),
              identical(wrong_key$run, run))
    config <- file.path(store, "scoring.json")
    config_bytes <- check_collect_binding(run, config)
    changed <- sub('"medium"', '"high"', rawToChar(config_bytes), fixed = TRUE)
    stopifnot(identical(jsonlite::parse_json(changed)$generation$reasoning$effort, "high"))
    writeBin(study_text_bytes(changed), config)
    wrong_config <- tryCatch(collect_error(), finally = writeBin(config_bytes, config))
    stopifnot(inherits(wrong_config, "rubricllm_backend_command_error"),
              identical(wrong_config$exit_status, 1L), identical(wrong_config$category, "execution"),
              identical(wrong_config$run, run), identical(read_scoring_run(store), run),
              !nzchar(Sys.getenv("OPENAI_API_KEY")))
    cat("Installed R verified 12 categorical scores, one physical usage record, and the original receipt.\n")
  }
}
