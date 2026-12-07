# Run with the installed package and saved-audit wheel under socket isolation.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

openai_text_value <- function(json, object) {
  stopifnot(sum(names(object) == "text") == 1L)
  text <- object[["text"]]
  stopifnot(sum(names(text) == "format") == 1L, !is.null(names(text[["format"]])))

  # The JSON is already validated. Tokenize strings whole so only structural
  # brackets and colons contribute to locating this top-level value.
  loc <- gregexpr('"(?:[^"\\\\]++|\\\\.)*+"|[][{}:]', json, perl = TRUE)
  tokens <- regmatches(json, loc)[[1L]]
  depth <- cumsum((tokens %in% c("{", "[")) - (tokens %in% c("}", "]")))
  colons <- which(depth == 1L & tokens == ":")
  first <- colons[match("text", names(object))] + 1L
  last <- which(seq_along(tokens) > first & depth == 1L & tokens == "}")[[1L]]
  offsets <- loc[[1L]]
  study_text_bytes(substr(json, offsets[[first]], offsets[[last]]))
}

check_openai_projection <- function(fragment, payload, body) {
  stopifnot(is.character(fragment), length(fragment) == 1L, !is.na(fragment),
            isTRUE(jsonlite::validate(fragment)))
  preview <- jsonlite::parse_json(fragment)
  stopifnot(identical(names(preview), "text"),
            identical(openai_text_value(fragment, preview), openai_text_value(payload, body)))
}

check_openai_combined_case <- function(console, fixture, template, references, model, effort) {
  ids <- vapply(references, `[[`, "", "exemplar_id")
  examples <- rubric_exemplars(lapply(references, function(reference) {
    do.call(rubric_exemplar, reference)
  }), fixture$rubric)
  mechanism <- "openai.responses.text.format"
  spec <- scoring_spec("openai", "responses", model,
    file.path(fixture$sources, "responses_demo.csv"), fixture$rubric,
    exemplars = examples, capture = "full", strict_capabilities = FALSE,
    generation = generation_spec(max_output_tokens = 8192L, effort = effort),
    execution = execution_spec(mode = "batch_native", grouping = "grouped",
                               explanations = TRUE, cache_policy = "off"),
    prompt = prompt_spec(file = template, output_order = "explanations_first",
                         structured_output = "native", native_mechanism = mechanism))
  requested <- list(max_output_tokens = 8192L)
  if (!is.null(effort)) requested$reasoning <- list(effort = effort)
  stopifnot(identical(jsonlite::parse_json(scoring_json(spec))$generation, requested))

  view <- preview_scoring(spec, "essay_demo_001", fixture$traits[[1L]], console)$data
  commitment <- view$output_commitment
  stopifnot(identical(view$exemplar_ids, as.list(ids)),
            identical(commitment$selection$mechanism, mechanism),
            identical(commitment$contract$output_order, "explanations_first"))
  policy <- commitment$reasoning_policy
  if (is.null(effort)) {
    stopifnot(!"reasoning_policy" %in% names(commitment))
  } else {
    stopifnot(identical(policy$reasoning_policy_version, 1L),
              identical(policy$model, model),
              identical(policy$requested, requested$reasoning),
              identical(policy$capabilities$documented_default_effort, "medium"))
  }

  run_dir <- tempfile("combined-run-")
  on.exit(unlink(run_dir, recursive = TRUE), add = TRUE)
  run <- prepare_scoring_batch(spec, run_dir, console)
  stopifnot(identical(run$batch$summary$accepted_jobs, 0L),
            identical(run$batch$summary$unresolved_operations, 0L))
  reply <- processx::run(console, c("results", "provenance", "--run", run$run_id,
    "--store", run$store, "--json"), timeout = 30000)
  report <- jsonlite::parse_json(reply$stdout)
  audit <- read_rubric_audit(report$data$manifest_path)
  frozen <- jsonlite::read_json(run$batch$manifest)
  stopifnot(identical(report$schema_version, 1L), identical(report$run_id, run$run_id),
            identical(audit$manifest$schema_version, 2L),
            identical(audit$manifest$cut$source_manifest_sha256, run$batch$manifest_sha256),
            identical(audit$manifest$cut$operation_count, 0L),
            identical(audit$manifest$cut$member_receipt_count, 0L),
            length(audit$jobs) == 1L, length(audit$members) == 1L, nrow(audit$results) == 0L,
            identical(frozen$schema_version, 13L), identical(frozen$run_spec_version, 3L),
            identical(frozen$execution$mode, "batch_native"),
            identical(lapply(frozen$trait_groups, unlist), list(fixture$traits)),
            identical(frozen$generation$settings, requested))
  artifact_dir <- dirname(run$batch$manifest)
  member <- audit$members[[1L]]$preparation
  prompt <- study_artifact_bytes(artifact_dir, member$prompt)
  payload <- rawToChar(study_artifact_bytes(artifact_dir, member$payload))
  row <- study_artifact_bytes(artifact_dir, audit$jobs[[1L]]$preparation$input)
  expected_row <- paste0('{"custom_id":"', member$member_key,
                         '","method":"POST","url":"/v1/responses","body":', payload, "}\n")
  stopifnot(identical(row, study_text_bytes(expected_row)),
            identical(length(row), member$row_bytes),
            identical(study_sha256(row), member$row_sha256),
            identical(study_text_bytes(view$text), prompt),
            isTRUE(jsonlite::validate(payload)))

  body <- jsonlite::parse_json(payload)
  check_openai_projection(commitment$projection$format_fragment_text, payload, body)
  message <- body$input[[1L]]
  native <- body$text$format
  order <- c("explanations", "scores")
  text <- rawToChar(prompt)
  stopifnot(length(body$input) == 1L, identical(message$role, "user"), length(message$content) == 1L,
            identical(study_text_bytes(message$content[[1L]]$text), prompt),
            grepl('Include "explanations" before "scores".', text, fixed = TRUE),
            identical(body$model, model), identical(body$max_output_tokens, 8192L),
            identical(body$prompt_cache_options, list(mode = "explicit")),
            !anyDuplicated(names(body)), !any(c("temperature", "top_p") %in% names(body)),
            identical("reasoning" %in% names(body), !is.null(effort)),
            identical(body$reasoning, requested$reasoning),
            identical(native$type, "json_schema"), identical(native$strict, TRUE),
            identical(names(native$schema$properties), order),
            identical(unlist(native$schema$required), order),
            identical(native$schema$properties$explanations$items$properties$trait_id$enum,
                      as.list(fixture$traits)))
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  positions <- match(paste0("Exemplar ", ids, " (reference data):"), lines)
  stopifnot(!anyNA(positions), positions[[1L]] < positions[[2L]],
            identical(lines[positions + 1L], vapply(references, `[[`, "", "text")),
            all(startsWith(lines[positions + 2L], "Scores: ")),
            identical(lapply(substring(lines[positions + 2L], 9L), jsonlite::parse_json),
                      lapply(references, function(reference) as.list(reference$scores))),
            startsWith(lines[positions[[1L]] + 3L], "Rationales: "),
            identical(jsonlite::parse_json(substring(lines[positions[[1L]] + 3L], 13L)),
                      as.list(references[[1L]]$rationales)),
            identical(lines[positions[[2L]] + 3L], "Rationales: {}"))
  branches <- native$schema$properties$scores$items$anyOf
  stopifnot(identical(vapply(branches, function(branch) branch$properties$trait_id$enum[[1L]], ""),
                      fixture$traits),
            all(vapply(branches, function(branch) {
              identical(branch$properties$category_label$enum, as.list(fixture$labels))
            }, logical(1))))
  cat(sprintf("#17 OpenAI Responses Batch %s effort=%s: one sealed row, zero accepted jobs.\n",
              model, if (is.null(effort)) "omitted" else effort))
  cat("Prompt SHA-256", member$prompt$sha256, "\nBody SHA-256", member$payload$sha256, "\n")
  list(prompt = prompt, format = openai_text_value(payload, body),
       other_fields = body[setdiff(names(body), "reasoning")],
       generation_sha256 = frozen$generation$requested_sha256,
       request_uid = member$request_uid, row_sha256 = member$row_sha256)
}

check_openai_combined_study <- function(console, study) {
  fixture <- read_study_rubric(study)
  original <- file.path(fixture$sources, "prompts", "all_12_score_explanation.txt")
  lines <- readLines(original, encoding = "UTF-8")
  rubric_line <- which(lines == "{{ rubric }}")
  stopifnot(length(rubric_line) == 1L)
  # Add the protected reference block in a scratch copy of the #39 template.
  template <- tempfile("combined-template-", fileext = ".txt")
  on.exit(unlink(template), add = TRUE)
  writeLines(append(lines, c("", "{{ exemplars }}"), after = rubric_line),
             template, useBytes = TRUE)
  # Keep the expected values independent of what the R constructors return.
  references <- list(
    list(exemplar_id = "synthetic-anchor-a",
         text = "Reference A. The internet helps me plan trips. Visiting lets me meet people.",
         scores = setNames(rep("1", length(fixture$traits)), fixture$traits),
         rationales = setNames("The reference gives a position supported by an example.",
                               fixture$traits[[1L]])),
    list(exemplar_id = "synthetic-anchor-b",
         text = "Reference B. Online maps show the route. Travel can still teach us about a place.",
         scores = setNames(rep("2", length(fixture$traits)), fixture$traits))
  )

  for (model in c("gpt-6-luna", "gpt-6.1-terra")) {
    efforts <- list(omitted = NULL, medium = "medium", high = "high")
    if (model == "gpt-6.1-terra") efforts$none <- "none"
    cases <- lapply(efforts, function(effort) {
      check_openai_combined_case(console, fixture, template, references, model, effort)
    })
    omitted <- cases$omitted
    for (explicit in cases[-1L]) {
      stopifnot(identical(explicit$prompt, omitted$prompt),
                identical(explicit$format, omitted$format),
                identical(explicit$other_fields, omitted$other_fields))
    }
    for (field in c("generation_sha256", "request_uid", "row_sha256")) {
      stopifnot(!anyDuplicated(vapply(cases, `[[`, "", field)))
    }
  }
}

args <- commandArgs(trailingOnly = TRUE)
check_openai_combined_study(args[[1L]], args[[2L]])
