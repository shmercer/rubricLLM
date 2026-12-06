# Run in the socket-isolated saved Batch audit lane with the upstream SDK fixture.
check_study_ledger <- function(console, python, fixture, root, original, run_cli) {
  conditions <- c("grouped_scores", "grouped_explanations")
  item <- "essay_demo_001"
  rubric <- file.path(original, "rubric_12_traits.yaml")
  traits <- vapply(read_rubric(rubric)$traits, `[[`, "", "trait_id")
  stopifnot(length(traits) == 12L, !anyDuplicated(traits))

  archive <- readLines(file.path(original, "native-previews.jsonl.gz.base64"))
  archive <- memDecompress(jsonlite::base64_dec(paste0(archive, collapse = "")), "gzip",
                           asChar = TRUE)
  previews <- lapply(strsplit(archive, "\n", fixed = TRUE)[[1L]], jsonlite::parse_json)
  sha256 <- function(path) digest::digest(path, algo = "sha256", file = TRUE)
  cases <- Map(function(condition, source, cap) {
    archived <- yaml::read_yaml(file.path(original, "configs", paste0("gpt_6_luna__", source, ".yaml")))
    explanations <- identical(condition, "grouped_explanations")
    stopifnot(identical(archived$execution$explanations, explanations))
    spec <- scoring_spec(archived$provider, archived$endpoint, archived$model,
      file.path(original, "responses_demo.csv"), rubric, capture = "full",
      strict_capabilities = archived$strict_capabilities,
      generation = generation_spec(max_output_tokens = cap),
      execution = execution_spec(mode = "batch_native", grouping = archived$execution$grouping,
        explanations = explanations, cache_policy = archived$execution$cache_policy,
        concurrency = archived$execution$concurrency),
      prompt = prompt_spec(file = file.path(original, "prompts", basename(archived$prompt$file)),
        output_order = archived$prompt$output_order, structured_output = "native",
        native_mechanism = "openai.responses.text.format"))
    plan <- plan_scoring(spec, console)$data
    preview <- preview_scoring(spec, item, traits[[1L]], console)$data
    expected <- Filter(function(entry) identical(entry$model, spec$model) &&
                         identical(entry$scenario, condition) && identical(entry$tier, "default"), previews)
    stopifnot(identical(plan$response_count, 1L), identical(plan$logical_tasks, length(traits)),
              identical(plan$requests, 1L), length(expected) == 1L)
    expected <- expected[[1L]]
    stopifnot(identical(preview$text, expected$files[["00.prompt.txt"]]),
              identical(preview$output_commitment$schema_text, expected$files[["00.schema.json"]]),
              identical(preview$output_commitment$selection$mechanism, spec$prompt$native_mechanism))

    case <- file.path(root, condition)
    store <- file.path(case, "store")
    dir.create(store, recursive = TRUE, mode = "0700")
    config <- file.path(case, "config.json")
    writeLines(scoring_json(spec), config, useBytes = TRUE)
    # The upstream `configure` command targets run 001 in each fixture store.
    run_id <- "001"
    selection <- c("--run", run_id, "--store", store, "--json")
    local_cli <- function(...) run_cli(console, c(..., selection))
    fixture_cli <- function(..., expected = 0L) {
      run_cli(python, c(fixture, "cli", case, console, ..., selection), expected,
              env = c(JUDGMENTLLM_TEST_OPENAI_STUDY = "1", OPENAI_API_KEY = "synthetic-batch-key"))
    }
    prepared <- local_cli("batch", "prepare", "--config", config)
    seal <- sha256(prepared$artifacts$manifest)
    run_cli(python, c(fixture, "configure", case))
    prepared_audit <- read_rubric_audit(local_cli("results", "provenance")$data$manifest_path)
    stopifnot(length(prepared_audit$members) == 1L)
    member <- prepared_audit$members[[1L]]$preparation
    payload <- file.path(prepared$artifacts$run_directory, member$payload$relative_path)
    body <- jsonlite::read_json(payload)
    stopifnot(identical(member$prompt$sha256, expected$prompt_sha256),
              identical(sha256(payload), member$payload$sha256),
              identical(body$prompt_cache_options, list(mode = "explicit")))
    body$prompt_cache_options <- NULL
    stopifnot(identical(body, jsonlite::parse_json(expected$files[["00.payload.json"]])))

    expires <- format(Sys.time() + 600, "%Y-%m-%dT%H:%M:%S+00:00", tz = "UTC")
    fixture_cli("batch", "approve-openai-submit", "--manifest-sha256", seal,
                "--credential-selector", "OPENAI_API_KEY", "--expires-at", expires,
                "--max-members", "1", "--max-input-bytes", as.character(member$row_bytes + 1L),
                "--max-output-tokens", as.character(cap))
    submitted <- fixture_cli("batch", "submit", "--openai-study-seal", seal)
    stopifnot(identical(submitted$data$batch$accepted_jobs, 1L))
    cut <- function() {
      report <- local_cli("results", "provenance")
      stopifnot(identical(report$run_id, run_id))
      audit <- read_rubric_audit(report$data$manifest_path)
      stopifnot(identical(audit$manifest$cut$source_manifest_sha256, seal),
                length(audit$members) == 1L,
                identical(audit$members[[1L]]$preparation, member))
      audit
    }
    pending <- cut()
    stopifnot(nrow(pending$results) == 0L, is.null(pending$members[[1L]]$evidence))
    fixture_cli("batch", "status", "--openai-study-seal", seal, "--refresh")
    fixture_cli("batch", "collect", "--openai-study-seal", seal, expected = 3L)
    fixture_cli("batch", "resume", "--openai-study-seal", seal)
    stopifnot(!file.exists(file.path(case, "forbidden-io")))
    final <- cut()
    csv <- Filter(function(file) identical(file$name, "results_r.csv"), final$manifest$files)[[1L]]$artifact
    csv_path <- file.path(prepared$artifacts$run_directory, csv$relative_path)
    imported <- read_rubric_results(csv_path, format = "csv")
    stopifnot(identical(sha256(csv_path), csv$sha256), identical(imported$results, final$results))
    scores <- as_score_table(imported)
    stopifnot(identical(scores$trait_id, traits), all(scores$item_id == item),
              all(scores$run_id == run_id), all(scores$manifest_sha256 == seal),
              all(scores$provider == "openai"), all(scores$endpoint == "responses"),
              all(scores$model == "gpt-6-luna"), all(scores$mode == "batch_native"),
              all(scores$status == "complete"), all(scores$selected_attempt),
              all(scores$request_uid == member$request_uid), all(scores$attempt_id == member$attempt_id),
              is.character(scores$category_label), all(scores$category_label == "0"),
              is.numeric(scores$numeric_category_value), all(scores$numeric_category_value == 0),
              all(is.na(scores$expected_value)), all(is.na(scores$modal_category_label)),
              all(vapply(scores$probabilities, is.null, logical(1))),
              all(is.na(scores$explanation) == !explanations),
              all(nzchar(scores$explanation[!is.na(scores$explanation)])))
    levels_ok <- vapply(scores$resolved_levels, function(levels) {
      identical(levels$label, as.character(0:2)) && identical(levels$numeric_value, as.numeric(0:2))
    }, logical(1))
    stopifnot(all(levels_ok), length(final$members[[1L]]$result_ids) == length(traits))
    list(planned = data.frame(condition, manifest_sha256 = seal, run_id, item_id = item, trait_id = traits,
                              provider = spec$provider, endpoint = spec$endpoint, model = spec$model,
                              mode = spec$execution$mode, request_uid = member$request_uid),
         pending = pending, final = final)
  }, conditions, c("all_12_score_only", "all_12_score_explanation"), c(4096L, 8192L))

  planned <- do.call(rbind, lapply(cases, `[[`, "planned"))
  keys <- c("manifest_sha256", "run_id", "item_id", "trait_id", "request_uid")
  scores <- cases[[1L]]$final$results
  partial <- rbind(scores, cases[[2L]]$pending$results)
  complete <- rbind(scores, cases[[2L]]$final$results)
  stopifnot(nrow(planned) == 24L, length(unique(planned$manifest_sha256)) == 2L,
            !anyDuplicated(planned[keys]), !anyDuplicated(complete[keys]))
  observed_fields <- c(keys, "status", "category_label", "numeric_category_value", "explanation")
  ledger <- merge(planned, partial[observed_fields], by = keys, all.x = TRUE)
  missing <- ledger$condition == "grouped_explanations"
  stopifnot(nrow(ledger) == 24L, sum(missing) == 12L, identical(is.na(ledger$status), missing),
            all(is.na(ledger$category_label[missing])), all(is.na(ledger$numeric_category_value[missing])),
            all(is.na(ledger$explanation)), all(ledger$category_label[!missing] == "0"),
            nrow(merge(planned, complete[keys], by = keys)) == 24L)

  check_usage <- function(cuts) {
    usage <- Map(function(case, audit) {
      member <- audit$members[[1L]]
      receipt <- member$evidence$usage
      if (!is.null(receipt)) {
        stopifnot(identical(receipt$run_id, member$preparation$run_id),
                  identical(receipt$request_uid, member$preparation$request_uid),
                  identical(receipt$attempt_id, member$preparation$attempt_id),
                  identical(receipt$requested_model, case$planned$model[[1L]]),
                  identical(receipt$reported_model, "synthetic-reported-model"),
                  identical(receipt$sdk_version, "3.42.1"), identical(receipt$invocation_kind, "native_batch"))
      }
      data.frame(manifest_sha256 = audit$manifest$cut$source_manifest_sha256,
                 run_id = member$preparation$run_id, request_uid = member$preparation$request_uid,
                 total_tokens = if (is.null(receipt$total_tokens)) NA_integer_ else receipt$total_tokens,
                 cost = if (is.null(receipt$reported_cost)) NA_real_ else receipt$reported_cost)
    }, cases, cuts)
    usage <- do.call(rbind, usage)
    request_keys <- c("manifest_sha256", "run_id", "request_uid")
    stopifnot(nrow(usage) == 2L, !anyDuplicated(usage[request_keys]),
              nrow(merge(unique(planned[request_keys]), usage)) == 2L, all(is.na(usage$cost)))
    usage$total_tokens
  }
  stopifnot(identical(check_usage(list(cases[[1L]]$final, cases[[2L]]$pending)), c(30L, NA_integer_)),
            identical(check_usage(lapply(cases, `[[`, "final")), c(30L, 30L)))
  cat("#17 offline: gpt-6-luna openai/responses batch_native, 24 planned slots across two stores (run 001 each).\n",
      "Partial cut: 12 scored, 12 missing, usage 30/unknown. Final: 24 scored, two requests, 60 tokens, unknown cost.\n",
      sep = "")
}
