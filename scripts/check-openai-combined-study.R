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
  ids <- c("synthetic-anchor-a", "synthetic-anchor-b")
  anchors <- c("Reference A. The internet helps me plan trips. Visiting lets me meet people.",
               "Reference B. Online maps show the route. Travel can still teach us about a place.")
  rationale <- "The reference gives a position supported by an example."
  scores <- lapply(c("1", "2"), function(label) {
    setNames(rep(label, length(fixture$traits)), fixture$traits)
  })
  rationales <- setNames(rationale, fixture$traits[[1L]])
  examples <- rubric_exemplars(list(
    rubric_exemplar(ids[[1L]], anchors[[1L]], scores[[1L]], rationales),
    rubric_exemplar(ids[[2L]], anchors[[2L]], scores[[2L]])
  ), fixture$rubric)
  model <- "gpt-6.1-terra"
  mechanism <- "openai.responses.text.format"
  make_spec <- function(effort) {
    scoring_spec("openai", "responses", model,
      file.path(fixture$sources, "responses_demo.csv"), fixture$rubric,
      exemplars = examples, capture = "full", strict_capabilities = FALSE,
      generation = generation_spec(max_output_tokens = 8192L, effort = effort),
      execution = execution_spec(mode = "batch_native", grouping = "grouped",
                                 explanations = TRUE, cache_policy = "off"),
      prompt = prompt_spec(file = template, output_order = "explanations_first",
                           structured_output = "native", native_mechanism = mechanism))
  }
  requested_generation <- function(spec) jsonlite::parse_json(scoring_json(spec))$generation
  stopifnot(identical(requested_generation(make_spec(NULL)), list(max_output_tokens = 8192L)),
            identical(requested_generation(make_spec("medium")),
                      list(max_output_tokens = 8192L, reasoning = list(effort = "medium"))))
  spec <- make_spec("none")
  view <- preview_scoring(spec, "essay_demo_001", fixture$traits[[1L]], console)$data
  commitment <- view$output_commitment
  stopifnot(identical(view$exemplar_ids, as.list(ids)),
            identical(commitment$selection$mechanism, mechanism),
            identical(commitment$contract$output_order, "explanations_first"),
            identical(commitment$reasoning_policy$capabilities$documented_default_effort, "medium"),
            identical(commitment$reasoning_policy$requested, list(effort = "none")))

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
  stopifnot(identical(report$run_id, run$run_id),
            identical(audit$manifest$cut$source_manifest_sha256, run$batch$manifest_sha256),
            identical(audit$manifest$cut$operation_count, 0L),
            length(audit$jobs) == 1L, length(audit$members) == 1L,
            identical(lapply(frozen$trait_groups, unlist), list(fixture$traits)),
            identical(frozen$generation$settings, requested_generation(spec)))
  artifact_dir <- dirname(run$batch$manifest)
  member <- audit$members[[1L]]$preparation
  prompt <- study_artifact_bytes(artifact_dir, member$prompt)
  payload <- rawToChar(study_artifact_bytes(artifact_dir, member$payload))
  row <- study_artifact_bytes(artifact_dir, audit$jobs[[1L]]$preparation$input)
  expected_row <- paste0('{"custom_id":"', member$member_key,
                         '","method":"POST","url":"/v1/responses","body":', payload, "}\n")
  stopifnot(identical(row, study_text_bytes(expected_row)),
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
            identical(body$model, model), identical(body$reasoning, list(effort = "none")),
            !any(c("temperature", "top_p") %in% names(body)),
            identical(native$type, "json_schema"), identical(native$strict, TRUE),
            identical(names(native$schema$properties), order),
            identical(unlist(native$schema$required), order),
            identical(native$schema$properties$explanations$items$properties$trait_id$enum,
                      as.list(fixture$traits)))
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  positions <- match(paste0("Exemplar ", ids, " (reference data):"), lines)
  stopifnot(!anyNA(positions), positions[[1L]] < positions[[2L]],
            identical(lines[positions + 1L], anchors),
            all(startsWith(lines[positions + 2L], "Scores: ")),
            identical(lapply(substring(lines[positions + 2L], 9L), jsonlite::parse_json),
                      lapply(scores, as.list)),
            startsWith(lines[positions[[1L]] + 3L], "Rationales: "),
            identical(jsonlite::parse_json(substring(lines[positions[[1L]] + 3L], 13L)),
                      as.list(rationales)),
            identical(lines[positions[[2L]] + 3L], "Rationales: {}"))
  branches <- native$schema$properties$scores$items$anyOf
  stopifnot(identical(vapply(branches, function(branch) branch$properties$trait_id$enum[[1L]], ""),
                      fixture$traits),
            all(vapply(branches, function(branch) {
              identical(branch$properties$category_label$enum, as.list(fixture$labels))
            }, logical(1))))
  cat("#17 OpenAI Responses Batch Terra: one grouped explanations-first request with references,",
      "explicit reasoning and matching preview; zero accepted jobs.\n")
  cat("Prompt SHA-256", member$prompt$sha256, "\nBody SHA-256", member$payload$sha256, "\n")
}

args <- commandArgs(trailingOnly = TRUE)
check_openai_combined_study(args[[1L]], args[[2L]])
