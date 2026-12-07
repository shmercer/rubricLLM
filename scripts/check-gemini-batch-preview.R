# Run with the installed package and hash-verified console under socket isolation.
library(rubricLLM)

check_gemini_batch_preview <- function(console, study = NULL) {
  directory <- tempfile("gemini-batch-preview-")
  dir.create(directory)
  before <- setwd(directory)
  on.exit({
    setwd(before)
    unlink(directory, recursive = TRUE)
  })

  cli <- function(args, status = 0L) {
    result <- rubricLLM:::run_backend_process(console, c(args, "--json"),
      env = c(rubricLLM:::backend_process_env(), PYTHONUTF8 = "1", PYTHONDONTWRITEBYTECODE = "1"))
    stopifnot(identical(result$status, status))
    jsonlite::parse_json(result$stdout)
  }
  artifact_bytes <- function(run_dir, artifact) {
    path <- file.path(run_dir, artifact$relative_path)
    bytes <- readBin(path, "raw", n = file.size(path))
    stopifnot(length(bytes) == artifact$byte_length,
              identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), artifact$sha256))
    bytes
  }
  prepare <- function(config, store, count) {
    selection <- c("--store", store, "--run", "fixture")
    prepared <- cli(c("batch", "prepare", "--enable-remote", "--config", config, selection))
    stopifnot(identical(prepared$data$batch$accepted_jobs, 0L))
    audit <- cli(c("results", "provenance", selection))$data$manifest
    stopifnot(identical(audit$schema_version, 4L))
    entry <- Filter(function(file) identical(file$name, "members.jsonl"), audit$files)
    stopifnot(length(entry) == 1L, identical(entry[[1L]]$rows, count))
    run_dir <- prepared$artifacts$run_directory
    lines <- strsplit(rawToChar(artifact_bytes(run_dir, entry[[1L]]$artifact)),
                      "\n", fixed = TRUE)[[1L]]
    stopifnot(length(lines) == count)
    list(members = lapply(lines, jsonlite::parse_json), run_dir = run_dir,
         manifest = prepared$artifacts$manifest, manifest_sha256 = audit$cut$source_manifest_sha256)
  }
  if (!is.null(study)) {
    return(check_gemini_study(console, study, prepare, artifact_bytes))
  }

  essay <- "  Synthetic caf\u00e9.\nSecond line.  "
  anchor <- "Synthetic exemplar: two observations."
  write_item <- function(text) {
    writeLines(jsonlite::toJSON(list(schema_version = 1L, item_id = "007", text = text),
                               auto_unbox = TRUE), "items.jsonl", useBytes = TRUE)
  }
  write_item(essay)
  rubric <- rubric_spec("001", "Fixture", lapply(c("01", "02"), function(id) {
    rubric_trait(id, paste("Trait", id), paste("Protected trait", id),
      list(rubric_level("00", "Basic evidence.", 1), rubric_level("01", "Strong evidence.", 7)))
  }))
  writeLines(c("Assess this response.", "{{ rubric }}", "{{ exemplars }}",
               "{{ output_instructions }}", "{{ response }}"), "prompt.txt")

  for (model in c("gemini-3.5-flash-lite", "gemini-3.8-flash")) {
    spec <- scoring_spec("gemini", "models.generate_content", model, "items.jsonl", rubric,
      prompt = prompt_spec(file = "prompt.txt", structured_output = "native",
        output_order = "together", native_mechanism = "gemini.generate_content.response_json_schema"),
      generation = generation_spec(max_output_tokens = 128L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped",
        groups = list(c("02", "01")), cache_policy = "off", explanations = FALSE),
      exemplars = list(rubric_exemplar("008", anchor, scores = c("01" = "00", "02" = "01"))),
      capture = "full", output_path = "unused-output")
    writeLines(scoring_json(spec), "scoring.json", useBytes = TRUE)
    preview_args <- c("templates", "preview", "--config", "scoring.json", "--item-id", "007",
                      "--trait", "01")
    original_files <- list.files(all.files = TRUE)
    report <- preview_scoring(spec, "007", "01", backend = console)
    direct <- cli(preview_args)
    stopifnot(identical(attr(report, "backend_version"), "0.1.0a3"),
              identical(attr(report, "exit_status"), 0L))
    attr(report, "backend_version") <- attr(report, "exit_status") <- NULL
    view <- report$data
    stopifnot(identical(report, direct), identical(view$gemini_batch_preview_version, 1L),
              identical(view$availability, "exact"),
              all(vapply(c(essay, anchor, "Protected trait 01", "Protected trait 02"),
                         grepl, logical(1), x = view$text, fixed = TRUE)),
              identical(view, preview_scoring(spec, "007", "02", backend = console)$data))

    refusal <- cli(c(preview_args, "--prepared"), status = 2L)
    r_refusal <- tryCatch(preview_scoring(spec, "007", "01", backend = console, prepared = TRUE),
                          error = identity)
    stopifnot(identical(refusal$error$category, "unsupported_capability"), !length(refusal$data),
              inherits(r_refusal, "rubricllm_backend_command_error"),
              identical(r_refusal$category, refusal$error$category),
              identical(list.files(all.files = TRUE), original_files))

    # Seal a separate local V16 fixture and inspect its exported audit.
    prepared <- prepare("scoring.json", model, 1L)
    member <- prepared$members[[1L]]$preparation
    prompt_bytes <- artifact_bytes(prepared$run_dir, member$prompt)
    stopifnot(identical(charToRaw(enc2utf8(view$text)), prompt_bytes))
    cat(sprintf("Gemini Developer Batch %s: exact CLI and sealed prompt bytes, prepared refusal.\n",
                model))
  }

  write_item("`/synthetic/private/fixture.txt`")
  withheld <- preview_scoring(spec, "007", "01", backend = console)$data
  stopifnot(identical(withheld, cli(preview_args)$data),
            identical(withheld$availability, "withheld"), identical(withheld$text, "[withheld]"))
  cat("Gemini Developer Batch preview: withholding preserves the backend redaction marker.\n")
}

check_gemini_study <- function(console, study, prepare, artifact_bytes) {
  sources <- file.path(study, "sources", "rubric")
  rubric <- read_rubric(file.path(sources, "rubric_12_traits.yaml"))
  traits <- vapply(rubric$traits, `[[`, "", "trait_id")
  labels <- c("0", "1", "2")
  codes <- c(0, 1, 2)
  stopifnot(length(traits) == 12L, !anyDuplicated(traits),
            identical(as_rubric_table(rubric)$label, rep(labels, 12L)))
  formats <- c("md", "yaml", "json", "csv", "tsv")
  if (requireNamespace("openxlsx2", quietly = TRUE)) formats <- c(formats, "xlsx")
  for (format in formats) {
    path <- paste0("rubric.", format)
    write_rubric(rubric, path)
    stopifnot(identical(read_rubric(path), rubric))
  }
  cat("Original rubric round trips:", paste(formats, collapse = ", "), "\n")

  archive <- readLines(file.path(study, "native-previews.jsonl.gz.base64"))
  archive <- memDecompress(jsonlite::base64_dec(paste0(archive, collapse = "")),
                           "gzip", asChar = TRUE)
  goldens <- lapply(strsplit(archive, "\n", fixed = TRUE)[[1L]], jsonlite::parse_json)
  cases <- data.frame(
    scenario = c("grouped_scores", "grouped_explanations",
                 "independent_scores", "independent_explanations"),
    template = c("all_12_score_only", "all_12_score_explanation",
                 "one_trait_score_only", "one_trait_score_explanation"),
    grouping = rep(c("grouped", "independent"), each = 2L),
    explanations = rep(c(FALSE, TRUE), 2L),
    cap = c(4096L, 8192L, 2048L, 4096L)
  )
  sha256 <- function(bytes) digest::digest(bytes, algo = "sha256", serialize = FALSE)
  text_bytes <- function(text) charToRaw(enc2utf8(text))
  endpoint <- "models.generate_content"
  mechanism <- "gemini.generate_content.response_json_schema"
  for (model in c("gemini-3.5-flash-lite", "gemini-3.8-flash")) {
    for (i in seq_len(nrow(cases))) {
      case <- cases[i, ]
      cell <- paste(model, case$scenario)
      groups <- if (case$grouping == "grouped") list(traits) else as.list(traits)
      count <- length(groups)
      expected <- Filter(function(row) identical(row$model, model) &&
        identical(row$scenario, case$scenario) && identical(row$tier, "standard"), goldens)
      stopifnot(length(expected) == count)
      spec <- scoring_spec("gemini", endpoint, model, file.path(sources, "responses_demo.csv"), rubric,
        prompt = prompt_spec(file = file.path(sources, "prompts", paste0(case$template, ".txt")),
          structured_output = "native", output_order = "together", native_mechanism = mechanism),
        generation = generation_spec(max_output_tokens = case$cap),
        execution = execution_spec(mode = "batch_native", grouping = case$grouping,
          cache_policy = "off", explanations = case$explanations),
        strict_capabilities = FALSE, capture = "full")
      wire <- scoring_json(spec)
      requested <- jsonlite::parse_json(wire)
      stopifnot(identical(requested$generation, list(max_output_tokens = case$cap)),
                !"tier" %in% names(requested$execution), !"account_scope" %in% names(requested))
      plan <- plan_scoring(spec, console)$data
      stopifnot(identical(plan$response_count, 1L), identical(plan$logical_tasks, length(traits)),
                identical(plan$requests, count), identical(lapply(plan$trait_groups, unlist), groups))
      store <- paste(model, case$scenario, sep = "-")
      config <- paste0(store, ".json")
      writeLines(wire, config, useBytes = TRUE)
      prepared <- prepare(config, store, count)
      frozen <- jsonlite::read_json(prepared$manifest)
      stopifnot(identical(digest::digest(prepared$manifest, algo = "sha256", file = TRUE),
                          prepared$manifest_sha256),
                identical(frozen$schema_version, 16L), identical(frozen$run_spec_version, 3L),
                identical(frozen$batch_context$model, model),
                identical(frozen$batch_context$endpoint, endpoint),
                identical(frozen$execution$mode, "batch_native"),
                identical(frozen$execution$grouping, case$grouping),
                identical(frozen$execution$explanations, case$explanations),
                identical(frozen$execution$cache_policy, "off"), is.null(frozen$execution$tier),
                identical(frozen$generation$settings, requested$generation),
                identical(lapply(frozen$trait_groups, unlist), groups),
                identical(vapply(frozen$traits, `[[`, "", "trait_id"), traits))
      for (trait in frozen$traits) {
        stopifnot(identical(vapply(trait$categories, `[[`, 0, "numeric_value"), codes))
      }

      for (j in seq_along(groups)) {
        golden <- expected[[j]]
        member <- prepared$members[[j]]$preparation
        view <- preview_scoring(spec, "essay_demo_001", groups[[j]][[1L]], console)$data
        prompt <- text_bytes(golden$files[["00.prompt.txt"]])
        if (!identical(view$availability, "exact") || !identical(text_bytes(view$text), prompt)) {
          stop(cell, " preview differs from the original for ", groups[[j]][[1L]], call. = FALSE)
        }
        stopifnot(identical(grepl("Provide exactly one concise sentence per scored trait",
                                  view$text, fixed = TRUE), case$explanations),
                  identical(member$position, j - 1L), identical(member$prompt$sha256, golden$prompt_sha256),
                  identical(artifact_bytes(prepared$run_dir, member$prompt), prompt))

        projection <- jsonlite::parse_json(golden$files[["00.projection.json"]])
        stopifnot(identical(sha256(text_bytes(golden$files[["00.schema.json"]])), golden$schema_sha256),
                  identical(projection$neutral_schema_sha256, golden$schema_sha256))
        fragment <- jsonlite::parse_json(projection$format_fragment_text)
        schema <- fragment$responseJsonSchema$properties$scores
        branches <- schema$items$anyOf
        fields <- c("trait_id", "category_label", if (case$explanations) "explanation")
        stopifnot(identical(schema$minItems, length(groups[[j]])),
                  identical(schema$maxItems, length(groups[[j]])), length(branches) == length(groups[[j]]))
        for (k in seq_along(branches)) {
          branch <- branches[[k]]
          stopifnot(identical(names(branch$properties), fields),
                    identical(unlist(branch$required), fields),
                    identical(branch$properties$trait_id$enum, list(groups[[j]][[k]])),
                    identical(branch$properties$category_label$type, "string"),
                    identical(branch$properties$category_label$enum, as.list(labels)))
        }
        # The accepted Batch compiler omits the archived Standard live tier.
        historical <- golden$files[["00.payload.json"]]
        stopifnot(identical(jsonlite::parse_json(historical)$serviceTier, "standard"))
        expected_body <- text_bytes(sub(', "serviceTier": "standard"', "", historical, fixed = TRUE))
        payload <- artifact_bytes(prepared$run_dir, member$payload)
        if (!identical(payload, expected_body)) {
          stop(cell, " prepared payload differs for ", groups[[j]][[1L]], " (expected SHA-256 ",
               sha256(expected_body), ", observed ", member$payload$sha256, ").", call. = FALSE)
        }
        generation <- jsonlite::parse_json(rawToChar(payload))$generationConfig
        stopifnot(identical(generation, c(list(candidateCount = 1L, maxOutputTokens = case$cap), fragment)))
      }
      cat(sprintf("#17 Gemini Developer Batch %s: matched prompt and payload bytes for %d requests; zero accepted jobs.\n",
                  cell, count))
    }
  }
}

args <- commandArgs(trailingOnly = TRUE)
check_gemini_batch_preview(args[[1L]], if (length(args) == 2L) args[[2L]])
