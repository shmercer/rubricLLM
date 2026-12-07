# Run with the installed package and saved-audit wheel under socket isolation.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

check_openai_study_member <- function(view, member, row, run_dir, golden, traits,
                                      labels, explanations, cap, cell) {
  commitment <- view$output_commitment
  original <- golden$files
  prompt <- study_text_bytes(original[["00.prompt.txt"]])
  if (!identical(study_text_bytes(view$text), prompt) ||
      !identical(study_artifact_bytes(run_dir, member$prompt), prompt)) {
    stop(cell, " prompt differs from the archive for ", traits[[1L]], call. = FALSE)
  }
  stopifnot(identical(member$prompt$sha256, golden$prompt_sha256),
            identical(grepl("Provide exactly one concise sentence per scored trait",
                            view$text, fixed = TRUE), explanations))

  schema <- original[["00.schema.json"]]
  projection_text <- original[["00.projection.json"]]
  projection <- jsonlite::parse_json(projection_text)
  mechanism <- "openai.responses.text.format"
  stopifnot(identical(study_sha256(study_text_bytes(schema)), golden$schema_sha256),
            identical(study_sha256(study_text_bytes(projection_text)), golden$projection_sha256),
            identical(commitment$schema_sha256, golden$schema_sha256),
            identical(study_text_bytes(commitment$schema_text), study_text_bytes(schema)),
            identical(commitment$selection$mechanism, mechanism),
            identical(projection$neutral_schema_sha256, golden$schema_sha256),
            identical(commitment$projection$native_schema_sha256, projection$native_schema_sha256),
            identical(commitment$projection$format_fragment_text, projection$format_fragment_text))

  historical <- original[["00.payload.json"]]
  marker <- ',"store":false,'
  stopifnot(identical(study_sha256(study_text_bytes(historical)), golden$payload_sha256),
            grepl(marker, historical, fixed = TRUE))
  # The accepted Batch compiler adds the cache-OFF control to the archived body.
  # Compare bytes with this single addition, including all omitted fields.
  expected <- study_text_bytes(sub(marker, ',"prompt_cache_options":{"mode":"explicit"},"store":false,',
                                   historical, fixed = TRUE))
  payload <- study_artifact_bytes(run_dir, member$payload)
  if (!identical(payload, expected)) {
    stop(cell, " prepared body differs for ", traits[[1L]], " (expected SHA-256 ",
         study_sha256(expected), ", observed ", member$payload$sha256, ").", call. = FALSE)
  }
  expected_row <- paste0('{"custom_id":"', member$member_key,
                         '","method":"POST","url":"/v1/responses","body":', rawToChar(payload), "}")
  row_bytes <- study_text_bytes(paste0(row, "\n"))
  stopifnot(identical(row_bytes, study_text_bytes(paste0(expected_row, "\n"))),
            length(row_bytes) == member$row_bytes, identical(study_sha256(row_bytes), member$row_sha256))
  body <- jsonlite::parse_json(rawToChar(payload))
  native <- body$text$format
  fragment <- jsonlite::parse_json(projection$format_fragment_text)
  stopifnot(identical(body$model, golden$model), identical(body$service_tier, "default"),
            identical(body$max_output_tokens, cap), identical(body$stream, FALSE),
            identical(body$store, FALSE), identical(body$truncation, "disabled"),
            identical(body$prompt_cache_options, list(mode = "explicit")),
            !any(c("reasoning", "temperature", "top_p") %in% names(body)),
            identical(body$text, fragment$text), identical(native$type, "json_schema"),
            identical(native$strict, TRUE))
  branches <- native$schema$properties$scores$items$anyOf
  fields <- c("trait_id", "category_label", if (explanations) "explanation")
  stopifnot(length(branches) == length(traits))
  for (i in seq_along(branches)) {
    branch <- branches[[i]]
    stopifnot(identical(names(branch$properties), fields),
              identical(unlist(branch$required), fields),
              identical(branch$properties$trait_id$enum, list(traits[[i]])),
              identical(branch$properties$category_label$type, "string"),
              identical(branch$properties$category_label$enum, as.list(labels)))
  }
}

check_openai_study_inputs <- function(console, study) {
  fixture <- read_study_input_fixture(study)
  essay <- file.path(fixture$sources, "responses_demo.csv")
  for (model in c("gpt-6-luna", "gpt-6.1-terra")) {
    # The saved study ledger already covers both grouped Luna inputs.
    cases <- fixture$cases
    if (model == "gpt-6-luna") cases <- cases[cases$grouping == "independent", ]
    for (i in seq_len(nrow(cases))) {
      case <- cases[i, ]
      cell <- paste(model, case$scenario)
      groups <- if (case$grouping == "grouped") list(fixture$traits) else as.list(fixture$traits)
      count <- length(groups)
      goldens <- Filter(function(row) identical(row$model, model) &&
        identical(row$scenario, case$scenario) && identical(row$tier, "default"), fixture$goldens)
      stopifnot(length(goldens) == count)
      template <- file.path(fixture$sources, "prompts", paste0(case$template, ".txt"))
      spec <- scoring_spec("openai", "responses", model, essay, fixture$rubric,
        prompt = prompt_spec(file = template, structured_output = "native", output_order = "together",
          native_mechanism = "openai.responses.text.format"),
        generation = generation_spec(max_output_tokens = case$cap),
        execution = execution_spec(mode = "batch_native", grouping = case$grouping,
          cache_policy = "off", explanations = case$explanations, concurrency = 4L),
        strict_capabilities = FALSE, capture = "full")
      requested <- jsonlite::parse_json(scoring_json(spec))
      stopifnot(identical(requested$generation, list(max_output_tokens = case$cap)),
                !"tier" %in% names(requested$execution), !"account_scope" %in% names(requested))
      plan <- plan_scoring(spec, console)$data
      stopifnot(identical(plan$response_count, 1L),
                identical(plan$logical_tasks, length(fixture$traits)),
                identical(plan$requests, count), identical(lapply(plan$trait_groups, unlist), groups))

      run <- prepare_scoring_batch(spec, paste(model, case$scenario, sep = "-"), console)
      stopifnot(identical(run$batch$summary$accepted_jobs, 0L),
                identical(run$batch$summary$unresolved_operations, 0L))
      reply <- processx::run(console, c("results", "provenance", "--run", run$run_id,
        "--store", run$store, "--json"), timeout = 30000)
      report <- jsonlite::parse_json(reply$stdout)
      stopifnot(identical(report$schema_version, 1L), identical(report$run_id, run$run_id))
      audit <- read_rubric_audit(report$data$manifest_path)
      cut <- audit$manifest$cut
      run_dir <- dirname(run$batch$manifest)
      frozen <- jsonlite::read_json(run$batch$manifest)
      stopifnot(identical(audit$manifest$schema_version, 2L),
                identical(cut$source_manifest_sha256, run$batch$manifest_sha256),
                identical(cut$operation_count, 0L), identical(cut$member_receipt_count, 0L),
                length(audit$jobs) == 1L, length(audit$members) == count, nrow(audit$results) == 0L,
                identical(frozen$schema_version, 13L), identical(frozen$run_spec_version, 3L),
                identical(frozen$output_commitment_version, 4L),
                identical(frozen$batch_context$protocol, "openai-native-batch-v1"),
                identical(frozen$batch_context$model, model),
                identical(frozen$batch_context$endpoint, "responses"),
                identical(frozen$batch_context$sdk_version, "3.42.1"),
                identical(frozen$execution$mode, "batch_native"),
                identical(frozen$execution$grouping, case$grouping),
                identical(frozen$execution$explanations, case$explanations),
                identical(frozen$execution$cache_policy, "off"), is.null(frozen$execution$tier),
                identical(frozen$generation$settings, requested$generation),
                identical(lapply(frozen$trait_groups, unlist), groups),
                identical(vapply(frozen$traits, `[[`, "", "trait_id"), fixture$traits))
      job <- audit$jobs[[1L]]
      stopifnot(is.null(job$submission_id), is.null(job$remote_id),
                identical(job$preparation$member_count, count))
      input <- study_artifact_bytes(run_dir, job$preparation$input)
      rows <- strsplit(rawToChar(input), "\n", fixed = TRUE)[[1L]]
      stopifnot(length(rows) == count, identical(tail(input, 1L), charToRaw("\n")))
      for (trait in frozen$traits) {
        stopifnot(identical(vapply(trait$categories, `[[`, 0, "numeric_value"), fixture$codes))
      }
      for (j in seq_along(groups)) {
        view <- preview_scoring(spec, "essay_demo_001", groups[[j]][[1L]], console)$data
        member <- audit$members[[j]]$preparation
        stopifnot(identical(member$position, j - 1L))
        check_openai_study_member(view, member, rows[[j]], run_dir, goldens[[j]],
                                  groups[[j]], fixture$labels, case$explanations, case$cap, cell)
      }
      cat(sprintf("#17 OpenAI Responses Batch %s: %d exact local requests; zero accepted jobs.\n",
                  cell, count))
    }
  }
}

args <- commandArgs(trailingOnly = TRUE)
check_openai_study_inputs(args[[1L]], args[[2L]])
