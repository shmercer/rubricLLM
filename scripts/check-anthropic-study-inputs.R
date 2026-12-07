# Run with the installed package and saved-audit wheel under socket isolation.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

check_anthropic_study_member <- function(view, member, run_dir, golden, traits,
                                         labels, explanations, cap, mechanism, cell) {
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

  schema <- study_text_bytes(original[["00.schema.json"]])
  projection_text <- original[["00.projection.json"]]
  projection <- jsonlite::parse_json(projection_text)
  stopifnot(identical(study_sha256(schema), golden$schema_sha256),
            identical(study_sha256(study_text_bytes(projection_text)), golden$projection_sha256),
            identical(commitment$schema_sha256, golden$schema_sha256),
            identical(study_text_bytes(commitment$schema_text), schema),
            identical(commitment$selection$mechanism, mechanism),
            identical(projection$neutral_schema_sha256, golden$schema_sha256),
            identical(commitment$projection$native_schema_sha256, projection$native_schema_sha256),
            identical(commitment$projection$native_schema_text, projection$native_schema_text),
            identical(commitment$projection$format_fragment_text, projection$format_fragment_text))

  # The native projection leaves these constraints to the local validator.
  local <- commitment$projection$local_constraints
  constraints <- c("unique_json_keys", "array_cardinality", "trait_uniqueness_completeness",
                   if (explanations) "nonblank_explanation")
  stopifnot(isTRUE(commitment$local_validation_required),
            setequal(vapply(local, `[[`, "", "constraint"), constraints),
            all(vapply(local, function(x) identical(x$represented, FALSE), logical(1))))

  payload <- study_artifact_bytes(run_dir, member$payload)
  if (!identical(payload, study_text_bytes(original[["00.payload.json"]]))) {
    stop(cell, " prepared body differs for ", traits[[1L]], " (expected SHA-256 ",
         golden$payload_sha256, ", observed ", member$payload$sha256, ").", call. = FALSE)
  }
  body <- jsonlite::parse_json(rawToChar(payload))
  fragment <- jsonlite::parse_json(projection$format_fragment_text)
  native <- body$output_config$format
  stopifnot(identical(member$payload$sha256, golden$payload_sha256),
            identical(body$model, golden$model), identical(body$service_tier, "standard_only"),
            identical(body$max_tokens, cap), identical(body$stream, FALSE),
            !any(c("thinking", "temperature", "top_p", "cache_control", "effort") %in% names(body)),
            identical(body$output_config, fragment$output_config),
            identical(native$type, "json_schema"))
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

  row <- paste0('{"custom_id":"', member$member_key, '","params":', rawToChar(payload), "}")
  bytes <- study_text_bytes(row)
  stopifnot(length(bytes) == member$row_bytes, identical(study_sha256(bytes), member$row_sha256))
  row
}

read_anthropic_study_cut <- function(console, run, run_dir, count) {
  provenance <- function(args = character()) {
    reply <- processx::run(console, c("results", "provenance", "--run", run$run_id,
      "--store", run$store, "--json", args), timeout = 30000)
    report <- jsonlite::parse_json(reply$stdout)
    stopifnot(identical(report$schema_version, 1L), identical(report$status, "ok"),
              identical(report$run_id, run$run_id))
    report$data
  }
  report <- provenance()
  audit <- report$manifest
  cut <- audit$cut
  stopifnot(identical(audit$schema_version, 3L),
            identical(audit$kind, "native_batch_audit"), identical(audit$run_id, run$run_id),
            identical(audit$normalized_result_schema, 1L),
            identical(cut$source_manifest_sha256, run$batch$manifest_sha256),
            identical(cut$operation_count, 0L), identical(cut$member_receipt_count, 0L),
            identical(cut$result_high_water_mark, 0L),
            identical(provenance(c("--bundle-id", audit$bundle_id)), report))
  files <- setNames(audit$files, vapply(audit$files, `[[`, "", "name"))
  counts <- c(jobs = 1L, members = count, operations = 0L, controls = 0L, results = 0L)
  rows <- lapply(names(counts), function(name) {
    file <- files[[paste0(name, ".jsonl")]]
    bytes <- study_artifact_bytes(run_dir, file$artifact)
    lines <- strsplit(rawToChar(bytes), "\n", fixed = TRUE)[[1L]]
    stopifnot(identical(file$rows, counts[[name]]), length(lines) == counts[[name]])
    lapply(lines, jsonlite::parse_json)
  })
  setNames(rows, names(counts))
}

check_anthropic_study_inputs <- function(console, study) {
  fixture <- read_study_input_fixture(study)
  essay <- file.path(fixture$sources, "responses_demo.csv")
  mechanism <- "anthropic.messages.output_config.format"
  for (model in c("claude-haiku-5-5", "claude-sonnet-5-5")) {
    for (i in seq_len(nrow(fixture$cases))) {
      case <- fixture$cases[i, ]
      cell <- paste(model, case$scenario)
      groups <- if (case$grouping == "grouped") list(fixture$traits) else as.list(fixture$traits)
      count <- length(groups)
      goldens <- Filter(function(row) identical(row$model, model) &&
        identical(row$scenario, case$scenario) && identical(row$tier, "standard_only"), fixture$goldens)
      stopifnot(length(goldens) == count)
      template <- file.path(fixture$sources, "prompts", paste0(case$template, ".txt"))
      spec <- scoring_spec("anthropic", "messages", model, essay, fixture$rubric,
        prompt = prompt_spec(file = template, structured_output = "native", output_order = "together",
          native_mechanism = mechanism),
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
      stopifnot(identical(run$outcome, "prepared"), !length(run$batch$accepted_jobs),
                identical(run$batch$summary$accepted_jobs, 0L),
                identical(run$batch$summary$unresolved_operations, 0L))
      run_dir <- dirname(run$batch$manifest)
      frozen <- jsonlite::read_json(run$batch$manifest)
      context <- frozen$batch_context
      stopifnot(identical(frozen$schema_version, 14L), identical(frozen$run_spec_version, 3L),
                identical(frozen$output_commitment_version, 5L),
                identical(frozen$run_id, run$run_id),
                identical(frozen$batch_member_count, count), identical(frozen$batch_shard_count, 1L),
                identical(context$protocol, "anthropic-native-batch-v1"),
                identical(context$model, model), identical(context$endpoint, "messages"),
                identical(context$sdk_version, "2.3.0"), identical(context$http_version, "2.16.0"),
                identical(frozen$execution$mode, "batch_native"),
                identical(frozen$execution$grouping, case$grouping),
                identical(frozen$execution$explanations, case$explanations),
                identical(frozen$execution$cache_policy, "off"), is.null(frozen$execution$tier),
                identical(frozen$generation$settings, requested$generation),
                identical(lapply(frozen$trait_groups, unlist), groups),
                identical(vapply(frozen$traits, `[[`, "", "trait_id"), fixture$traits))
      for (trait in frozen$traits) {
        stopifnot(identical(vapply(trait$categories, `[[`, 0, "numeric_value"), fixture$codes))
      }

      audit <- read_anthropic_study_cut(console, run, run_dir, count)
      job <- audit$jobs[[1L]]
      shard <- job$preparation
      stopifnot(is.null(job$submission_id), is.null(job$remote_id),
                identical(shard$member_count, count), identical(shard$run_id, run$run_id),
                identical(shard$context, context), identical(shard$input$media_type, "application/json"))
      keys <- vapply(audit$members, function(row) row$preparation$member_key, character(1))
      stopifnot(!anyDuplicated(keys), all(grepl("^[0-9a-f]{64}$", keys)))
      rows <- character(count)
      for (j in seq_along(groups)) {
        view <- preview_scoring(spec, "essay_demo_001", groups[[j]][[1L]], console)$data
        record <- audit$members[[j]]
        member <- record$preparation
        stopifnot(is.null(record$evidence), !length(record$result_ids),
                  identical(member$position, j - 1L), identical(member$run_id, run$run_id),
                  identical(member$shard_id, shard$shard_id))
        rows[[j]] <- check_anthropic_study_member(view, member, run_dir, goldens[[j]],
          groups[[j]], fixture$labels, case$explanations, case$cap, mechanism, cell)
      }
      expected <- study_text_bytes(paste0('{"requests":[', paste(rows, collapse = ","), "]}"))
      stopifnot(identical(study_artifact_bytes(run_dir, shard$input), expected))
      cat(sprintf("#17 Anthropic Messages Batch %s: %d exact local requests, zero submissions.\n",
                  cell, count))
    }
  }
}

args <- commandArgs(trailingOnly = TRUE)
check_anthropic_study_inputs(args[[1L]], args[[2L]])
