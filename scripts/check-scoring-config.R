# Development-only check with installed rubricLLM and the reviewed CLI.
# Verify the wheel provenance separately and run with networking disabled.
args <- commandArgs(TRUE)
if (!length(args) %in% c(1L, 2L, 4L)) {
  stop("Supply the installed JudgmentLLM console and, for CI, the startup probe directory.", call. = FALSE)
}
library(rubricLLM)

check_scoring_config <- function(backend) {
  cat(R.version.string, "| installed JudgmentLLM", backend$version, "\n")
  directory <- tempfile("scoring caf\u00e9 & ")
  dir.create(directory, mode = "0700")
  before <- setwd(directory)
  on.exit({
    setwd(before)
    unlink(directory, recursive = TRUE)
  })
  dir.create("source files")
  rubric <- rubric_spec("001", "Writing", list(
    rubric_trait("01", "Clarity", "Synthetic clarity guidance.", c(Low = 0, High = 3)),
    rubric_trait("02", "Evidence", "Synthetic evidence guidance.", c(Low = 0, High = 7))))
  write_rubric(rubric, "source files/rubric.json")
  essay <- "  A synthetic caf\u00e9 example.\nSecond line.  "
  anchor <- "Inert exemplar text."
  writeLines(jsonlite::toJSON(list(schema_version = 1L, item_id = "007", text = essay),
                             auto_unbox = TRUE), "source files/responses.jsonl", useBytes = TRUE)
  writeLines(c("Fixture instructions.", "{{ rubric }}", "{{ exemplars }}",
               "{{ output_instructions }}", "{{ response }}"), "source files/prompt.txt")
  writeLines(jsonlite::toJSON(list(schema_version = 1L, exemplars = list(list(
    schema_version = 1L, exemplar_id = "008", text = anchor,
    scores = list("01" = "High", "02" = "Low")))), auto_unbox = TRUE),
    "source files/exemplars.json", useBytes = TRUE)
  examples <- list(rubric_exemplar("008", anchor, scores = c("01" = "High", "02" = "Low"),
                                  metadata = list(origin = "synthetic", verified = FALSE)))

  check_import <- function(spec, expected) {
    config <- file.path(directory, "import.json")
    writeLines(scoring_json(spec), config, useBytes = TRUE)
    on.exit(unlink(config))
    imported <- read_scoring_spec(config)
    prior <- setwd(dirname(directory))
    on.exit(setwd(prior), add = TRUE)
    stopifnot(identical(scoring_json(imported), scoring_json(spec)),
              identical(validate_scoring(imported, backend)$data, expected))
  }

  # Compare the R return with direct CLI output from the same typed JSON, in
  # the directory where its relative paths were authored.
  invoke <- function(args, cache_dir = NA_character_) {
    env <- c(rubricLLM:::backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
    if (!is.na(cache_dir)) env <- c(env, TIKTOKEN_CACHE_DIR = cache_dir)
    result <- rubricLLM:::run_backend_process(
      backend$executable, c(args, "--json"), env = env
    )
    stopifnot(result$status == 0L)
    jsonlite::parse_json(result$stdout)
  }
  direct <- function(spec, command, selectors = character(), cache_dir = NA_character_) {
    config <- file.path(directory, "direct.json")
    on.exit(unlink(config))
    writeLines(enc2utf8(scoring_json(spec)), config, useBytes = TRUE)
    invoke(c(command, "--config", config, selectors), cache_dir)
  }

  v3 <- function(model = "gpt-6-luna", generation = generation_spec(temperature = 0L, effort = "none")) {
    scoring_spec("openai", "responses", model,
      list(path = "source files/responses.jsonl", format = NULL, allow_empty_text = FALSE),
      "source files/rubric.json", exemplars = "source files/exemplars.json",
      capture = "minimal", output_path = "unused-run-data", generation = generation,
      prompt = prompt_spec(file = "source files/prompt.txt", structured_output = "text",
                           native_mechanism = NULL),
      execution = execution_spec(grouping = "grouped", groups = list(c("02", "01")),
                                 explanations = FALSE, tier = NULL))
  }
  generative <- v3()
  # Exercise two scheduled requests with the same explicit trait order.
  bounded <- generative
  bounded$input$path <- "source files/render limits.jsonl"
  bounded$prompt$limits <- list(max_output_bytes = 15000L)
  writeLines(c(
    readLines(generative$input$path),
    jsonlite::toJSON(list(schema_version = 1L, item_id = "009", text = strrep("long text ", 1000L)),
                     auto_unbox = TRUE)
  ), bounded$input$path, useBytes = TRUE)
  exhaustive <- validate_scoring(bounded, backend, exhaustive_rendering = TRUE)
  stopifnot(isTRUE(exhaustive$data$valid), identical(exhaustive$data$response_count, 2L),
            identical(exhaustive$data, direct(bounded, "validate", "--exhaustive-rendering")$data),
            identical(validate_scoring(bounded, backend, exhaustive_rendering = FALSE)$data,
                      validate_scoring(bounded, backend)$data))
  bounded$prompt$limits$max_output_bytes <- 8000L
  rejected_render <- tryCatch(validate_scoring(bounded, backend, exhaustive_rendering = TRUE),
                              error = identity)
  stopifnot(inherits(rejected_render, "rubricllm_backend_command_error"),
            identical(rejected_render$exit_status, 1L), identical(rejected_render$category, "execution"))
  cat("V3 exhaustive validation matches the installed CLI for two scheduled requests and preserves render failure.\n")

  missing <- tryCatch(
    plan_scoring(generative, backend = file.path(directory, "missing-judgmentllm")),
    rubricllm_backend_not_found = identity
  )
  stopifnot(inherits(missing, "rubricllm_backend_not_found"),
            grepl("reviewed JudgmentLLM wheel", conditionMessage(missing), fixed = TRUE))
  cat("Missing explicit backend: actionable error before planning.\n")

  report <- validate_scoring(generative, backend)
  grouped_result <- plan_scoring(generative, backend)
  plan <- grouped_result$data
  preview <- preview_scoring(generative, "007", "01", backend)$data
  stopifnot(isTRUE(report$data$valid), attr(report, "exit_status") == 0L,
            identical(attr(report, "backend_version"), backend$version),
            identical(report$data, direct(generative, "validate")$data),
            identical(plan, direct(generative, "plan")$data),
            plan$logical_tasks == 2L, plan$requests == 1L,
            identical(plan$trait_groups, list(list("02", "01"))),
            "estimated_cost" %in% names(plan), is.null(plan$estimated_cost),
            identical(preview, direct(generative, c("templates", "preview"),
                                      c("--item-id=007", "--trait=01"))$data),
            identical(preview, preview_scoring(generative, "007", backend = backend)$data),
            grepl(essay, preview$text, fixed = TRUE), grepl(anchor, preview$text, fixed = TRUE),
            grepl("Synthetic evidence guidance.", preview$text, fixed = TRUE),
            grepl(preview$output_commitment$schema_text, preview$text, fixed = TRUE),
            identical(preview$exemplar_ids, list("008")),
            identical(preview$output_schema$type, "object"),
            identical(preview$output_commitment$selection$mechanism, "text"),
            identical(preview$output_commitment$reasoning_policy$requested$effort, "none"),
            identical(vapply(preview$output_commitment$contract$traits, `[[`, "", "trait_id"),
                      c("02", "01")),
            identical(preview$output_commitment$contract$explanations, FALSE))
  cat("V3: exact CLI text/schema, explicit FALSE, relative source paths, ordered two-trait request.\n")

  # The installed backend treats explicit zero as requested sampling.
  # With reasoning omitted it rejects zero, and accepts the omitted control.
  zero <- validate_scoring(v3(generation = generation_spec(temperature = 0L)), backend)
  omitted <- validate_scoring(v3(generation = generation_spec()), backend)
  sparse <- validate_scoring(v3(generation = generation_spec(temperature = NULL, effort = NULL)), backend)
  stopifnot(identical(zero$data$valid, FALSE), attr(zero, "exit_status") == 2L,
            "generation.temperature" %in% vapply(zero$data$issues, `[[`, "", "field"),
            isTRUE(omitted$data$valid), identical(omitted, sparse))
  cat("V3: backend distinguishes explicit zero from omitted sampling and accepts sparse null equivalence.\n")
  check_import(generative, report$data)
  check_import(v3(generation = generation_spec(temperature = 0L)), zero$data)

  instructions <- "Score this question only. {{ literal }}\n"
  decisions <- scoring_spec("mock", "synthetic", "offline-v4", "source files/responses.jsonl", rubric, 4L,
    exemplars = examples, output_path = "unused-run-data",
    prompt = prompt_spec(exemplar_ids_by_trait = list("01" = "008", "02" = character()),
                         output_instructions = instructions),
    execution = execution_spec(explanations = FALSE, tier = NULL,
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  validated <- validate_scoring(decisions, backend)$data
  exhaustive_decisions <- validate_scoring(decisions, backend, exhaustive_rendering = TRUE)$data
  stopifnot(isTRUE(exhaustive_decisions$valid),
            identical(exhaustive_decisions, direct(decisions, "validate", "--exhaustive-rendering")$data))
  check_import(decisions, validated)
  cat("V3/V4 typed JSON import: validation and rejection agree with the original spec from another directory.\n")
  plan <- plan_scoring(decisions, backend)$data
  preview <- preview_scoring(decisions, "007", "02", backend)$data
  stopifnot(isTRUE(validated$valid), validated$decisions$logical_tasks == 2L,
            validated$decisions$physical_requests == 1L,
            plan$run_spec_version == 4L, plan$logical_tasks == 2L, plan$requests == 1L,
            identical(preview, direct(decisions, c("templates", "preview"),
                                      c("--item-id=007", "--trait=02"))$data),
            identical(preview$shared_input, essay),
            identical(vapply(preview$questions, `[[`, "", "trait_id"), c("01", "02")),
            grepl(anchor, preview$questions[[1L]]$instructions, fixed = TRUE),
            !grepl(anchor, preview$questions[[2L]]$instructions, fixed = TRUE),
            all(vapply(preview$questions, function(q) grepl("{{ literal }}", q$instructions, fixed = TRUE),
                       logical(1))))
  cat("V4 mock: exact shared input and two ordered questions, per-trait exemplar selection.\n")

  check_prompt_authoring(backend, generative, decisions, essay, anchor, instructions)

  for (route in list(
    list(provider = "typesafe", endpoint = "systemone", model = "jev-1.14.0",
         plan_version = 2L, limit_version = 3L, local_body_bytes = 8388608L),
    list(provider = "gemini", endpoint = "decisions", model = "gemini-decision-1",
         plan_version = 3L, limit_version = 4L, local_body_bytes = 262144L)
  )) {
    spec <- scoring_spec(route$provider, route$endpoint, route$model,
      "source files/responses.jsonl", rubric, 4L, execution = decisions$execution)
    plan <- plan_scoring(spec, backend)$data
    stopifnot(identical(plan, direct(spec, "plan")$data),
              identical(plan$plan_version, route$plan_version), plan$run_spec_version == 4L,
              plan$logical_tasks == 2L, plan$requests == 1L,
              identical(plan$limits$limit_version, route$limit_version),
              identical(plan$limits$local_body_bytes, route$local_body_bytes))
    rendered <- preview_scoring(spec, "007", "02", backend)$data
    stopifnot(identical(rendered, direct(spec, c("templates", "preview"),
                                        c("--item-id=007", "--trait=02"))$data),
              identical(rendered$shared_input, essay),
              identical(vapply(rendered$questions, `[[`, "", "trait_id"), c("01", "02")))
    cat(sprintf("V4 %s: exact plan version %d payload with counts and limits.\n",
                route$provider, plan$plan_version))
  }

  decisions$execution$request_grouping <- NULL
  decisions$execution$tier <- NULL
  split <- plan_scoring(decisions, backend)$data
  question <- preview_scoring(decisions, "007", "02", backend)$data
  first_question <- preview_scoring(decisions, "007", backend = backend)$data
  stopifnot(split$logical_tasks == 2L, split$requests == 2L, length(question$questions) == 1L,
            identical(question$questions[[1L]]$trait_id, "02"), length(first_question$questions) == 1L,
            identical(first_question$questions[[1L]]$trait_id, "01"))
  independent <- generative
  independent$execution <- execution_spec(grouping = "independent", explanations = FALSE)
  independent_result <- plan_scoring(independent, backend)
  independent_view <- preview_scoring(independent, "007", "01", backend)$data
  stopifnot(identical(vapply(independent_view$output_commitment$contract$traits, `[[`, "", "trait_id"),
                      "01"))
  ambiguity <- tryCatch(preview_scoring(independent, "007", backend = backend), error = identity)
  missing_item <- tryCatch(preview_scoring(decisions, "999", "02", backend), error = identity)
  rejected <- validate_scoring(v3("gpt-4.1-mini"), backend)
  grouped_view <- capture.output(print_scoring_preflight(grouped_result))
  independent_summary <- capture.output(print_scoring_preflight(independent_result))
  rejected_view <- capture.output(print_scoring_preflight(rejected))
  stopifnot(
    all(c("Logical tasks: 2", "Physical requests: 1 (includes grouped requests)",
          "Backend token estimates: input unavailable, output unavailable",
          "Backend cost estimate: unavailable") %in% grouped_view),
    all(c("Logical tasks: 2", "Physical requests: 2 (independent)") %in% independent_summary),
    any(grepl("[unsupported_cache_policy / execution.cache_policy]", rejected_view, fixed = TRUE)),
    !any(grepl(anchor, c(grouped_view, independent_summary, rejected_view), fixed = TRUE))
  )
  cat("Preflight display: grouped and independent counts, unavailable estimates and cache capability guidance.\n")
  missing_input <- decisions
  missing_input$input <- "absent.jsonl"
  bad_validation <- tryCatch(validate_scoring(missing_input, backend), error = identity)
  bad_plan <- tryCatch(plan_scoring(missing_input, backend), error = identity)
  stopifnot(inherits(ambiguity, "rubricllm_backend_command_error"), ambiguity$exit_status == 2L,
            inherits(missing_item, "rubricllm_backend_command_error"), missing_item$exit_status == 2L,
            identical(rejected$data$valid, FALSE),
            "unsupported_cache_policy" %in% vapply(rejected$data$issues, `[[`, "", "code"),
            inherits(bad_validation, "rubricllm_backend_command_error"),
            bad_validation$exit_status == 1L, identical(bad_validation$category, "execution"),
            inherits(bad_plan, "rubricllm_backend_command_error"),
            bad_plan$exit_status == 1L, identical(bad_plan$category, "execution"),
            identical(list.files(all.files = TRUE, no.. = TRUE), "source files"))
  cat("Offline failures: ambiguous and unknown selectors, missing input and unsupported V3 model. No run artifacts.\n")

  check_cache_preview(backend, generative, direct, essay, anchor)

  # These separate offline operations produce the evidence to compare with the
  # non-mutating preview. Both use synthetic sources in this private directory.
  decisions$execution <- execution_spec(mode = "live",
    request_grouping = list(mode = "auto", max_questions_per_request = 2L))
  check_preview_commitments(backend, generative, decisions, direct, invoke, essay)
}

check_cache_preview <- function(backend, generative, direct, essay, anchor) {
  cache <- generative
  cache$execution <- execution_spec(mode = "live", grouping = "grouped", cache_policy = "explicit")
  cache$prompt <- prompt_spec(file = generative$prompt$file, structured_output = "native",
    native_mechanism = "openai.responses.text.format",
    cache_breakpoints = list(list(after = "assessment"), list(after = "exemplar", exemplar_id = "008")))
  inspect <- function(cache_dir) {
    previous <- Sys.getenv("TIKTOKEN_CACHE_DIR", unset = NA_character_)
    report <- tryCatch({
      if (is.na(cache_dir)) Sys.unsetenv("TIKTOKEN_CACHE_DIR")
      else Sys.setenv(TIKTOKEN_CACHE_DIR = cache_dir)
      preview <- preview_scoring(cache, backend = backend)$data
      if (!is.na(cache_dir)) {
        for (command in c("validate", "plan")) {
          preflight <- if (command == "validate") validate_scoring else plan_scoring
          actual <- preflight(cache, backend)$data
          expected <- direct(cache, command, cache_dir = cache_dir)$data
          stopifnot(identical(actual, expected),
                    identical(actual$cache_advisory$requests, preview$requests))
        }
      }
      preview
    }, finally = {
      if (is.na(previous)) Sys.unsetenv("TIKTOKEN_CACHE_DIR")
      else Sys.setenv(TIKTOKEN_CACHE_DIR = previous)
    })
    request <- report$requests[[1L]]
    markers <- request$markers
    values <- unlist(report, use.names = FALSE)
    stopifnot(identical(report, direct(cache, c("templates", "preview"), cache_dir = cache_dir)$data),
              identical(report$qualification, "offline_candidate"), report$physical_requests == 1L,
              identical(vapply(markers, `[[`, "", "anchor"), c("assessment", "exemplar")),
              markers[[1L]]$prefix_bytes < markers[[2L]]$prefix_bytes,
              all(vapply(markers, function(x) rubricLLM:::result_sha256(x$prefix_sha256), logical(1))),
              !any(c("007", "008") %in% values),
              !any(grepl(essay, values, fixed = TRUE)), !any(grepl(anchor, values, fixed = TRUE)),
              identical(list.files(all.files = TRUE, no.. = TRUE), "source files"))
    request
  }
  unavailable <- inspect(NA_character_)
  stopifnot(identical(unavailable$asset_status, "asset_unavailable"),
            all(vapply(unavailable$markers, function(x) {
              is.null(x$joined_estimate) && is.null(x$block_estimate) &&
                identical(x$warnings, list("unknown"))
            }, logical(1))))
  cat("Explicit-cache preview matches the CLI without an asset: estimates are unavailable.\n")

  # The default installed lane starts with an empty environment. A focused
  # offline run can supply an already verified asset and the pinned tokenizer.
  cache_dir <- Sys.getenv("TIKTOKEN_CACHE_DIR")
  if (nzchar(cache_dir)) {
    ready <- inspect(cache_dir)
    stopifnot(identical(ready$asset_status, "ready"),
              identical(ready$encoding_sha256,
                        "446a9538cb6c348e3516120d7c08b09f57c36495e2acfffe59a5bf8b0cfb1a2d"))
    estimates <- vapply(ready$markers, function(x) c(x$joined_estimate, x$block_estimate), integer(2L))
    stopifnot(all(estimates > 0L))
    cat("Explicit-cache validation, planning and preview match the CLI with the verified asset.",
        "Joined/block estimates:", paste(estimates[1L, ], estimates[2L, ], sep = "/"), "\n")
  }
  refusal <- tryCatch(preview_scoring(cache, "007", "02", backend), error = identity)
  stopifnot(inherits(refusal, "rubricllm_backend_command_error"), refusal$exit_status == 2L)
}

check_preview_commitments <- function(backend, generative, decisions, direct, invoke, essay) {
  sha <- function(x) digest::digest(charToRaw(enc2utf8(x)), algo = "sha256", serialize = FALSE)
  provenance <- function(run) {
    invoke(c("results", "provenance", "--run", run$run_id, "--store", run$store))$data
  }
  read_artifact <- function(directory, artifact) {
    hash <- artifact$sha256
    stopifnot(rubricLLM:::result_sha256(hash), identical(artifact$relative_path,
      paste0("objects/", substr(hash, 1L, 2L), "/", hash)))
    path <- file.path(directory, artifact$relative_path)
    rubricLLM:::verify_result_artifact(path, artifact, "Preview comparison artifact")
    rubricLLM:::rubric_read_text(path, "Preview comparison artifact", strip_bom = FALSE)
  }

  native <- generative
  native$prompt <- prompt_spec(file = generative$prompt$file, structured_output = "native",
    native_mechanism = "openai.responses.text.format")
  refusal <- tryCatch(preview_scoring(native, "007", "02", backend), error = identity)
  stopifnot(inherits(refusal, "rubricllm_backend_command_error"), refusal$exit_status == 2L,
            identical(refusal$category, "validation"))
  cat("Ordinary explicit native preview fails admission for OpenAI Responses on this pin.\n")

  responses <- file.path("source files", "preview responses.jsonl")
  second <- " Different synthetic response.\nSecond item. "
  ids <- c("007", "009")
  writeLines(vapply(seq_along(ids), function(i) {
    jsonlite::toJSON(list(schema_version = 1L, item_id = ids[[i]], text = c(essay, second)[[i]]),
                     auto_unbox = TRUE)
  }, character(1)), responses, useBytes = TRUE)

  for (route in list(c("openai", "responses", "gpt-6-luna"),
                     c("anthropic", "messages", "claude-sonnet-4-6"))) {
    batch <- scoring_spec(route[[1L]], route[[2L]], route[[3L]], responses, generative$rubric,
      generation = generation_spec(max_output_tokens = 600L), prompt = generative$prompt,
      exemplars = generative$exemplars, capture = "full", execution = execution_spec(
        mode = "batch_native", grouping = "grouped", groups = list(c("02", "01")),
        explanations = route[[1L]] == "anthropic"))
    views <- lapply(ids, function(id) preview_scoring(batch, id, "01", backend)$data)
    stopifnot(grepl(essay, views[[1L]]$text, fixed = TRUE),
              grepl(second, views[[2L]]$text, fixed = TRUE),
              !grepl(second, views[[1L]]$text, fixed = TRUE),
              identical(views[[1L]], preview_scoring(batch, "007", "02", backend)$data),
              identical(views[[1L]]$output_commitment$contract$explanations, route[[1L]] == "anthropic"))
    run <- prepare_scoring_batch(batch, route[[1L]], backend)
    stopifnot(run$batch$summary$accepted_jobs == 0L)
    manifest <- provenance(run)$manifest
    audit_version <- if (route[[1L]] == "openai") 2L else 3L
    stopifnot(identical(manifest$schema_version, audit_version),
              identical(manifest$cut$source_manifest_sha256, run$batch$manifest_sha256))
    file <- Filter(function(entry) identical(entry$name, "members.jsonl"), manifest$files)[[1L]]
    directory <- dirname(run$batch$manifest)
    members <- lapply(strsplit(read_artifact(directory, file$artifact), "\n", fixed = TRUE)[[1L]],
                      function(row) jsonlite::parse_json(row)$preparation)
    stopifnot(length(members) == file$rows, length(members) == length(views))
    for (view in views) {
      member <- Filter(function(x) identical(x$prompt$sha256, sha(view$text)), members)
      stopifnot(length(member) == 1L, identical(read_artifact(directory, member[[1L]]$prompt), view$text),
                grepl(view$output_commitment$schema_text, view$text, fixed = TRUE))
      body <- jsonlite::parse_json(read_artifact(directory, member[[1L]]$payload))
      stopifnot(identical(body$model, route[[3L]]))
      if (route[[1L]] == "openai") {
        stopifnot(identical(body$input, list(list(role = "user",
          content = list(list(type = "input_text", text = view$text))))),
          identical(body$max_output_tokens, 600L), !"text" %in% names(body))
      } else {
        stopifnot(identical(body$messages, list(list(role = "user", content = view$text))),
                  identical(body$max_tokens, 600L), !"output_config" %in% names(body))
      }
    }
    cat(sprintf("Two %s Batch item previews match hash-verified prepared prompts and provider user messages.\n",
                route[[1L]]))
  }

  gemini <- batch
  gemini$provider <- "gemini"
  gemini$endpoint <- "models.generate_content"
  gemini$model <- "gemini-3.5-flash-lite"
  gemini$execution$explanations <- FALSE
  failure <- tryCatch(preview_scoring(gemini, "007", "01", backend), error = identity)
  stopifnot(inherits(failure, "rubricllm_backend_command_error"), failure$exit_status == 2L,
            identical(failure$category, "unsupported_capability"))
  cat("The installed Gemini Batch CLI explicitly refuses template preview.\n")

  decisions$input <- responses
  decisions$capture <- "minimal"
  views <- lapply(ids, function(id) preview_scoring(decisions, id, "02", backend)$data)
  openai <- decisions
  openai$provider <- "openai"
  openai$endpoint <- "decisions"
  openai$model <- "gpt-6-luna"
  rendered <- preview_scoring(openai, "007", "02", backend)$data
  stopifnot(identical(rendered, direct(openai, c("templates", "preview"),
                                      c("--item-id=007", "--trait=02"))$data),
            identical(rendered$shared_input, essay),
            identical(vapply(rendered$questions, `[[`, "", "trait_id"), c("01", "02")))
  # The pinned CLI enters the synthetic scheduler after sealing Decisions.
  # The public provenance is available at the prepared cut, even if that
  # scheduler has yet to finish when the bounded local process stops.
  store <- file.path(getwd(), "mock-decisions")
  config <- file.path(getwd(), "mock-decisions.json")
  writeLines(enc2utf8(scoring_json(decisions)), config, useBytes = TRUE)
  process <- tryCatch(rubricLLM:::run_backend_process(backend$executable,
    c("run", "--config", config, "--store", store, "--json"), timeout = 15),
    rubricllm_backend_timeout = function(error) NULL)
  if (!is.null(process)) stopifnot(process$status == 0L)
  run <- list(store = store, run_id = if (!is.null(process)) jsonlite::parse_json(process$stdout)$run_id)
  if (is.null(run$run_id)) {
    runs <- invoke(c("runs", "list", "--store", run$store))$data$runs
    stopifnot(length(runs) == 1L)
    run$run_id <- runs[[1L]]$run_id
  }
  stopifnot(rubricLLM:::result_string(run$run_id))
  audit <- read_rubric_audit(provenance(run)$manifest_path)
  stopifnot(length(audit$questions) == 4L, length(audit$physical) == 2L)
  for (i in seq_along(ids)) {
    view <- views[[i]]
    stopifnot(identical(view$shared_input, c(essay, second)[[i]]))
    rows <- Filter(function(row) identical(row$source_record_id, ids[[i]]), audit$questions)
    stopifnot(length(rows) == 2L)
    for (question in view$questions) {
      matches <- Filter(function(row) identical(row$question$key, question$key), rows)
      stopifnot(length(matches) == 1L)
      row <- matches[[1L]]
      request <- Filter(function(x) identical(x$identity, row$identity), audit$physical)
      stopifnot(length(request) == 1L,
                identical(row$question$task_id, question$task_id),
                identical(row$question$trait_id, question$trait_id),
                identical(row$question$question_sha256, sha(question$instructions)),
                identical(row$shared_input_sha256, sha(view$shared_input)),
                identical(request[[1L]]$shared_input_sha256, row$shared_input_sha256),
                identical(request[[1L]]$prompt_sha256, sha(view$text)),
                is.null(request[[1L]]$provider_remote_id))
    }
  }
  cat("Two mock Decisions shared inputs, four named questions and two displays match public run commitments.\n")
}

check_prompt_authoring <- function(backend, generative, decisions, essay, anchor, instructions) {
  launch <- function(args) rubricLLM:::run_backend_process(
    backend$executable, args,
    env = c(rubricLLM:::backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  )
  listing <- launch(c("templates", "list"))
  stopifnot(listing$status == 0L, identical(list_prompt_presets(backend), listing$stdout))
  preset <- "rubric_scores_only"
  preset_path <- file.path("source files", "installed preset.txt")
  stopifnot(launch(c("templates", "init", "--preset", preset, "--output", preset_path))$status == 0L)
  copied <- get_prompt_preset(preset, backend)
  stopifnot(identical(copied, read_prompt_template(preset_path)),
            identical(get_prompt_preset(preset, backend), copied))
  absent <- tryCatch(get_prompt_preset("unknown-preset", backend), error = identity)
  stopifnot(inherits(absent, "rubricllm_backend_command_error"), absent$exit_status == 2L)
  revised <- edit_prompt_template(copied, function(x) paste0("Fixture edit.\n", x))
  stopifnot(!identical(revised$source_sha256, copied$source_sha256),
            identical(get_prompt_preset(preset, backend), copied))
  for (name in c("unknown-preset", "pairwise_forced_choice")) {
    wrong_preset <- generative
    wrong_preset$prompt <- prompt_spec(preset = name, structured_output = "text")
    rejected <- tryCatch(preview_scoring(wrong_preset, "007", "02", backend), error = identity)
    stopifnot(inherits(rejected, "rubricllm_backend_command_error"))
  }
  cat("Presets: installed listing, byte-identical preset copy and backend admission.\n")

  advanced <- prompt_template(paste(
    "  Caf\u00e9 instructions.",
    "{% for entry in traits %}{{ entry['block'] }}{% endfor %}",
    "{% for entry in exemplar_items %}{{ entry['block'] }}{% endfor %}",
    "{{ output_instructions }}", "{{ response }}", sep = "\n"
  ), mode = "advanced")
  selection <- prompt_template_registry()
  selection <- register_prompt_template(selection, "advanced", advanced)
  registry_path <- file.path("source files", "prompt registry.json")
  save_prompt_templates(selection, registry_path)
  draft <- get_prompt_template(load_prompt_templates(registry_path), "advanced")
  stopifnot(identical(draft, advanced))
  draft_path <- file.path("source files", "custom caf\u00e9.txt")
  stage <- function(spec, template) {
    spec$prompt$file <- write_prompt_template(template, draft_path, overwrite = TRUE)
    spec$prompt$advanced <- identical(template$mode, "advanced")
    spec
  }
  preview <- function(spec) preview_scoring(spec, "007", "02", backend)$data
  expect_rejected <- function(spec, status = 2L) {
    result <- tryCatch(preview(spec), error = identity)
    stopifnot(inherits(result, "rubricllm_backend_command_error"), result$exit_status == status)
    result
  }
  generative$exemplars <- list(
    rubric_exemplar("009", "Another exemplar.", scores = c("01" = "Low", "02" = "High")),
    rubric_exemplar("008", anchor, scores = c("01" = "High", "02" = "Low"))
  )
  rendered <- preview(stage(generative, draft))
  stopifnot(startsWith(rendered$text, "  Caf\u00e9 instructions.\n"),
            grepl(essay, rendered$text, fixed = TRUE),
            identical(rendered$exemplar_ids, list("009", "008")))

  simple <- prompt_template("{{ criterion }}\n{{ exemplars }}\n{{ output_instructions }}\n{{ response }}")
  stopifnot(grepl(essay, preview(stage(generative, simple))$text, fixed = TRUE))
  for (invalid in c(
    "{{ rubric }}\n{{ output_instructions }}\n{{ response }}",
    paste0(simple$source, "\n{{ response }}"),
    paste0(simple$source, "\n{{ rubric }}"),
    paste0(simple$source, "\n{{ output_instructions }}"),
    sub("output_instructions", "output_format", simple$source, fixed = TRUE)
  )) {
    expect_rejected(stage(generative, prompt_template(invalid)))
  }
  expect_rejected(stage(generative, prompt_template(advanced$source)))
  expect_rejected(stage(generative, edit_prompt_template(advanced, function(x) {
    paste0(x, "\n{% include 'absent.txt' %}")
  })))
  cat("Generative drafts: exact installed simple/advanced previews, protected blocks and sandbox rejection.\n")

  question <- prompt_template("{{ trait }}\n{{ exemplars }}\n{{ output_instructions }}",
                              kind = "decisions")
  advanced_question <- prompt_template(
    paste("{% for entry in traits %}{{ entry['block'] }}{% endfor %}",
          "{% for entry in exemplar_items %}{{ entry['block'] }}{% endfor %}",
          "{{ output_instructions }}", sep = "\n"),
    kind = "decisions", mode = "advanced"
  )
  for (draft in list(question, advanced_question)) {
    rendered <- preview(stage(decisions, draft))
    first <- rendered$questions[[1L]]$instructions
    second <- rendered$questions[[2L]]$instructions
    stopifnot(identical(rendered$shared_input, essay),
              grepl(anchor, first, fixed = TRUE), !grepl(anchor, second, fixed = TRUE),
              grepl(instructions, first, fixed = TRUE), grepl(instructions, second, fixed = TRUE),
              !grepl(essay, first, fixed = TRUE), !grepl(essay, second, fixed = TRUE))
  }
  invalid_questions <- list(
    prompt_template(paste0(question$source, "\n{{ response }}"), "decisions"),
    prompt_template(advanced_question$source, "decisions"),
    edit_prompt_template(advanced_question, function(x) paste0(x, "\n{% include 'absent.txt' %}"))
  )
  for (draft in invalid_questions) {
    rejected <- expect_rejected(stage(decisions, draft), status = 1L)
    stopifnot(identical(rejected$category, "internal"))
  }
  cat("Decisions drafts: separate shared input, per-trait exemplars and literal output override.\n")
}

run_installed_check <- function(console, probe = NULL, check = check_scoring_config,
                                expected_launches = NULL) {
  if (is.null(probe)) {
    check(rubricllm_backend(console))
    return(invisible(NULL))
  }

  # Scope the added startup settings to this R test process. Keep the package's
  # normal child environment and launcher, including its executable validation.
  original_env <- getFromNamespace("backend_process_env", "rubricLLM")
  home <- Sys.getenv("HOME")
  launches <- 0L
  receipts <- file.path(probe, "launches")
  before <- if (file.exists(receipts)) length(readLines(receipts, warn = FALSE)) else 0L
  assignInNamespace("backend_process_env", function() {
    launches <<- launches + 1L
    c(original_env(), HOME = home, PYTHONPATH = probe, PYTHONSAFEPATH = "1",
      PYTHONPYCACHEPREFIX = file.path(probe, "cache"), PYTHONDONTWRITEBYTECODE = "1")
  }, "rubricLLM")
  on.exit(assignInNamespace("backend_process_env", original_env, "rubricLLM"))

  check(rubricllm_backend(console))
  verified <- if (file.exists(receipts)) readLines(receipts, warn = FALSE) else character()
  correct_count <- if (is.null(expected_launches)) launches > 0L else launches == expected_launches
  if (!correct_count ||
      !identical(verified[seq_along(verified) > before], rep("verified", launches))) {
    stop(sprintf("The installed check observed %d console launches.", launches), call. = FALSE)
  }
  cat(sprintf("Verified the isolated HOME and installed console for all %d R launches.\n", launches))
}

if (length(args) == 4L) {
  source(args[[3L]], local = TRUE)
  check <- switch(basename(args[[3L]]),
    "check-live-scoring.R" = function(backend) {
      if (args[[4L]] == "reopen") reopen_live_scoring(backend, args[[2L]])
      else check_live_scoring(backend, args[[2L]])
    },
    "check-credentials.R" = function(backend) check_credentials(backend, args[[4L]], args[[2L]]),
    "check-batch-scoring.R" = function(backend) check_batch_scoring(backend, args[[4L]]),
    stop("Unknown installed backend check.", call. = FALSE)
  )
  live_reopen <- basename(args[[3L]]) == "check-live-scoring.R" && args[[4L]] == "reopen"
  # The reopen fixture checks eleven local calls, including the version check
  # when it first resolves the selected console.
  run_installed_check(args[[1L]], args[[2L]], check, expected_launches = if (live_reopen) 11L)
  wait_console <- Sys.getenv("RUBRICLLM_TEST_BATCH_WAIT_CONSOLE")
  if (basename(args[[3L]]) == "check-batch-scoring.R" && nzchar(wait_console)) {
    root <- file.path(Sys.getenv("HOME"), "native batch-é")
    if (args[[4L]] == "submit") {
      check_pending_batch_wait(read_scoring_run(file.path(root, "mock")), wait_console, root)
    } else if (args[[4L]] == "reopen") {
      check_reopened_batch_wait(rubricllm_backend(args[[1L]]), wait_console, root)
    }
  }
} else {
  run_installed_check(args[[1L]], if (length(args) == 2L) args[[2L]])
}
