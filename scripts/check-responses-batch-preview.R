# Run with the installed package and hash-verified console under socket isolation.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

check_responses_batch_preview <- function(console, study, model) {
  before <- setwd(dirname(study))
  on.exit(setwd(before))
  fixture <- read_study_rubric(basename(study))
  source_prompt <- file.path(fixture$sources, "prompts", "all_12_score_explanation.txt")
  input <- file.path(fixture$sources, "responses_demo.csv")
  rubric <- file.path(fixture$sources, "rubric_12_traits.yaml")
  sources <- c(source_prompt, input, rubric)
  source_hashes <- tools::md5sum(sources)
  template <- readChar(source_prompt, file.info(source_prompt)$size, useBytes = TRUE)
  Encoding(template) <- "UTF-8"
  stopifnot(grepl("{{ rubric }}", template, fixed = TRUE))
  writeBin(study_text_bytes(sub("{{ rubric }}", "{{ rubric }}\n\n## Scored Exemplars\n\n{{ exemplars }}",
                               template, fixed = TRUE)), "scored-exemplars.txt")
  item <- "essay_demo_001"
  trait <- fixture$traits[[1L]]
  original <- utils::read.csv(input, colClasses = "character", encoding = "UTF-8")
  essay <- original$text[[1L]]
  anchors <- c("Synthetic scored example with a clear introduction. \u96ea",
               "Synthetic scored example with no introduction.")
  rationale <- "It introduces the topic directly."
  mechanism <- "openai.responses.text.format"
  spec <- scoring_spec("openai", "responses", model, input, rubric,
    prompt = prompt_spec(file = "scored-exemplars.txt", structured_output = "native",
      native_mechanism = mechanism, output_order = "explanations_first"),
    execution = execution_spec(mode = "batch_native", grouping = "grouped",
      explanations = TRUE, cache_policy = "off", concurrency = 4L),
    generation = generation_spec(max_output_tokens = 8192L),
    exemplars = list(
      rubric_exemplar("001", anchors[[1L]], scores = setNames("2", trait),
                      rationales = setNames(rationale, trait)),
      rubric_exemplar("002", anchors[[2L]], scores = setNames("0", trait))
    ),
    strict_capabilities = FALSE, capture = "full", output_path = "unused-output")
  config <- scoring_json(spec)
  writeLines(config, "scoring.json", useBytes = TRUE)

  cli <- function(args, status = 0L) {
    result <- rubricLLM:::run_backend_process(console, c(args, "--json"),
      env = c(rubricLLM:::backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1"),
      max_output_bytes = 16L * 1024L^2)
    stopifnot(identical(result$status, status))
    jsonlite::parse_json(result$stdout)
  }
  preview <- function(spec, trait = NULL, item_id = item) {
    preview_scoring(spec, item_id, trait, console, prepared = TRUE)
  }
  direct <- function(config, trait = NULL, status = 0L) {
    cli(c("templates", "preview", "--config", config, "--item-id", item,
          if (!is.null(trait)) c("--trait", trait), "--prepared"), status)
  }
  if (identical(model, "gpt-6.1-terra")) {
    old_tuple <- spec
    old_tuple$model <- "gpt-6-luna"
    error <- tryCatch(preview(old_tuple), rubricllm_backend_command_error = identity)
    stopifnot(inherits(error, "rubricllm_backend_command_error"),
              identical(error$category, "unsupported_capability"),
              identical(error$exit_status, 2L),
              grepl("luna_batch_preview_backend", conditionMessage(error), fixed = TRUE))
    cat("The pinned Terra console refuses the exact Luna route.\n")
  }

  plan <- plan_scoring(spec, console)$data
  stopifnot(identical(plan$response_count, 1L), identical(plan$logical_tasks, 12L),
            identical(plan$requests, 1L))
  before_preview <- list.files(all.files = TRUE)
  report <- preview(spec, trait)
  stopifnot(identical(report, preview(spec, tail(fixture$traits, 1L))),
            identical(report, preview(spec)), identical(before_preview, list.files(all.files = TRUE)),
            identical(attr(report, "backend_version"), "0.1.0a3"),
            identical(attr(report, "exit_status"), 0L))
  view <- report$data
  stopifnot(identical(view$availability, "exact"), identical(view$preparation_run_id, "preview"),
            identical(view$wire_format, "openai-native-batch-v1"), length(view$requests) == 1L)
  request <- view$requests[[1L]]
  stopifnot(identical(request$output_format, "native_json_schema"), is.null(request$decisions),
            identical(request$exemplar_ids, list("001", "002")),
            identical(vapply(request$tasks, `[[`, "", "trait_id"), fixture$traits),
            identical(vapply(request$tasks, `[[`, "", "item_id"), rep(item, 12L)))
  body <- request$body
  report$data$requests[[1L]]$body <- NULL
  attr(report, "backend_version") <- attr(report, "exit_status") <- NULL
  stopifnot(identical(report, direct("scoring.json", trait)))

  # Freeze the same configuration separately. The public audit locates the committed bytes.
  run <- c("--store", "independent", "--run", "preview")
  prepared <- cli(c("batch", "prepare", "--config", "scoring.json", run))
  stopifnot(identical(prepared$data$batch$accepted_jobs, 0L))
  provenance <- cli(c("results", "provenance", run))
  audit <- read_rubric_audit(provenance$data$manifest_path)
  stopifnot(identical(audit$manifest$schema_version, 2L), length(audit$jobs) == 1L,
            length(audit$members) == 1L, !nrow(audit$results))
  shard <- audit$jobs[[1L]]
  member <- audit$members[[1L]]$preparation
  run_dir <- prepared$artifacts$run_directory
  commitments <- c("request_uid", "attempt_id", "dependency_sha256", "membership_sha256")
  stopifnot(identical(member$run_id, "preview"), is.null(shard$remote_id), is.null(shard$submission_id),
            identical(request[commitments], member[commitments]),
            identical(request$batch_member, member[names(request$batch_member)]),
            identical(member$shard_id, shard$preparation$shard_id), identical(member$position, 0L))
  for (name in c("prompt", "payload")) {
    bytes <- study_text_bytes(request[[paste0(name, "_text")]])
    stopifnot(identical(bytes, study_artifact_bytes(run_dir, member[[name]])),
              identical(request[[name]]$sha256, study_sha256(bytes)),
              identical(request[[name]]$byte_length, length(bytes)))
  }
  payload <- study_text_bytes(request$payload_text)
  row <- study_artifact_bytes(run_dir, shard$preparation$input)
  stopifnot(identical(tail(row, 1L), charToRaw("\n")), length(row) == member$row_bytes,
            identical(study_sha256(row), member$row_sha256))
  prefix <- paste0('{"custom_id":"', member$member_key,
                   '","method":"POST","url":"/v1/responses","body":')
  stopifnot(identical(row, c(study_text_bytes(prefix), payload, charToRaw("}\n"))))
  framed <- jsonlite::parse_json(rawToChar(row))
  stopifnot(identical(framed$body, body), identical(framed$custom_id, member$member_key),
            identical(framed$method, "POST"), identical(framed$url, "/v1/responses"))

  doc <- request$prompt_text
  rendered <- preview_scoring(spec, item, trait, console)$data
  projection <- jsonlite::parse_json(rendered$output_commitment$projection$format_fragment_text)
  stopifnot(identical(original$item_id, item), grepl(essay, doc, fixed = TRUE),
            identical(study_text_bytes(rendered$text), study_text_bytes(doc)),
            identical(projection$text, body$text),
            grepl("The internet makes traveling unnecessary.", doc, fixed = TRUE),
            grepl("Provide exactly one concise sentence per scored trait", doc, fixed = TRUE),
            grepl("## Scored Exemplars", doc, fixed = TRUE),
            regexpr(anchors[[1L]], doc, fixed = TRUE) > 0L,
            regexpr(anchors[[1L]], doc, fixed = TRUE) < regexpr(anchors[[2L]], doc, fixed = TRUE),
            grepl(sprintf('Scores: {"%s": "2"}', trait), doc, fixed = TRUE),
            grepl(sprintf('Scores: {"%s": "0"}', trait), doc, fixed = TRUE),
            grepl(sprintf('Rationales: {"%s": "%s"}', trait, rationale), doc, fixed = TRUE),
            grepl("Rationales: {}", doc, fixed = TRUE))
  format <- body$text$format
  branches <- format$schema$properties$scores$items$anyOf
  stopifnot(identical(body$model, spec$model), identical(body$max_output_tokens, 8192L),
            identical(body$input[[1L]]$role, "user"), identical(body$input[[1L]]$content[[1L]]$text, doc),
            identical(body$store, FALSE), identical(body$stream, FALSE),
            identical(body$prompt_cache_options, list(mode = "explicit")),
            !any(c("reasoning", "temperature", "top_p", "authorization") %in% names(body)),
            identical(format$type, "json_schema"), identical(format$strict, TRUE),
            identical(names(format$schema$properties), c("explanations", "scores")),
            identical(vapply(branches, function(branch) branch$properties$trait_id$enum[[1L]], ""),
                      fixture$traits),
            all(vapply(branches, function(branch) {
              identical(branch$properties$category_label$enum, as.list(fixture$labels))
            }, logical(1))))
  cat(model, "grouped: 12 traits, one exact native request, and zero accepted jobs.\n")
  cat(model, "byte commitments:", request$prompt$sha256, request$payload$sha256, member$row_sha256, "\n")
  cat(model, "byte lengths:", request$prompt$byte_length, request$payload$byte_length, member$row_bytes, "\n")

  failure <- function(expression, category, private) {
    error <- tryCatch(force(expression), error = identity)
    stopifnot(inherits(error, "rubricllm_backend_command_error"),
              identical(error$category, category), identical(error$exit_status, 2L),
              !any(vapply(private, grepl, logical(1), x = paste(capture.output(str(error)), collapse = "\n"),
                          fixed = TRUE)))
  }
  failure(preview(spec, item_id = "missing-private-selector"), "not_found",
          c("missing-private-selector", anchors, getwd()))
  with_tier <- spec
  with_tier$execution$tier <- "default"
  writeLines(scoring_json(with_tier), "unsupported.json", useBytes = TRUE)
  refused <- direct("unsupported.json", trait, status = 2L)
  stopifnot(identical(refused$error$category, "unsupported_capability"), !length(refused$data))
  alias <- spec
  alias$model <- "gpt-6-luna-latest"
  alias$rubric <- "missing-rubric.yaml"
  writeLines(scoring_json(alias), "unsupported.json", useBytes = TRUE)
  refused <- direct("unsupported.json", trait, status = 2L)
  stopifnot(identical(refused$error$category, "unsupported_capability"), !length(refused$data))
  minimal <- spec
  minimal$capture <- "minimal"
  private <- "`/synthetic/private/fixture.txt`"
  jsonl <- function(ids, texts) {
    writeLines(vapply(seq_along(ids), function(i) {
      jsonlite::toJSON(list(item_id = ids[[i]], text = texts[[i]]), auto_unbox = TRUE)
    }, ""), "responses.jsonl", useBytes = TRUE)
  }
  withheld <- spec
  withheld$input <- "responses.jsonl"
  # The screened text is outside the selected item's physical request.
  jsonl(c(item, "unselected"), c(essay, private))
  before_denials <- list.files(all.files = TRUE)
  denials <- list(preview(minimal)$data, preview(withheld, trait)$data)
  stopifnot(identical(before_denials, list.files(all.files = TRUE)))
  for (denial in denials) {
    stopifnot(!length(denial$requests),
              all(vapply(denial[setdiff(names(denial), c("prepared_request_preview_version",
                          "availability", "requests"))], is.null, logical(1))),
              !grepl(private, jsonlite::toJSON(denial), fixed = TRUE))
  }
  stopifnot(identical(vapply(denials, `[[`, "", "availability"), c("minimal_capture", "withheld")))
  cat(model, "refusals and redaction: requested tier, model alias, missing selector, minimal capture,",
      "and private text on an unselected item.\n")

  many <- spec
  many$input <- "responses.jsonl"
  many$exemplars <- NULL
  many$prompt <- prompt_spec(structured_output = "native", native_mechanism = mechanism)
  many$execution <- execution_spec(mode = "batch_native", grouping = "independent", cache_policy = "off")
  ids <- c(item, sprintf("synthetic_%03d", 2:6))
  texts <- c(essay, sprintf("Synthetic essay %d.\nSecond line.", 2:6))
  jsonl(ids[1:5], texts[1:5])
  stopifnot(identical(preview(many, trait)$data$availability, "exact"))
  jsonl(ids, texts)
  counts <- plan_scoring(many, console)$data
  stopifnot(identical(counts$response_count, 6L), identical(counts$logical_tasks, 72L),
            identical(counts$requests, 72L))
  writeLines(scoring_json(many), "over-limit.json", useBytes = TRUE)
  refused <- direct("over-limit.json", trait, status = 2L)
  stopifnot(identical(refused$error$category, "validation"), !length(refused$data),
            grepl("64 requests", refused$error$message, fixed = TRUE))
  failure(preview(many, trait), "validation", c(essay, getwd()))
  stopifnot(identical(source_hashes, tools::md5sum(sources)), identical(config, scoring_json(spec)),
            !file.exists("unused-output"),
            !length(Sys.glob(file.path(tempdir(), "rubricllm-preflight-*"))))
  cat(model, "whole-plan limit: 60 requests admitted, 72 refused even with one selected trait.\n")
}

args <- commandArgs(trailingOnly = TRUE)
check_responses_batch_preview(args[[1L]], args[[2L]], args[[3L]])
