live_result_fixture <- function(root, settled = TRUE, scheduled = TRUE, invalid_last = FALSE) {
  store <- normalizePath(root, winslash = "/")
  run <- list(store = store, run_id = "fixture", mode = "bulk_live", provider = "openai",
              endpoint = "responses", model = "gpt-6-luna")
  seal <- strrep("1", 64L)
  bundle <- strrep("2", 64L)
  directory <- file.path(store, "runs", strrep("3", 64L))
  dir.create(directory, recursive = TRUE)
  artifact <- function(lines) {
    bytes <- if (length(lines)) charToRaw(paste0(paste(lines, collapse = "\n"), "\n")) else raw()
    hash <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    relative <- file.path("objects", substr(hash, 1L, 2L), hash)
    path <- file.path(directory, relative)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeBin(bytes, path)
    list(path = path, sha256 = hash, byte_length = length(bytes), relative_path = relative)
  }
  json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
                                                   digits = NA))
  canonical <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
    lapply(x, canonical)
  }
  plan <- list(
    list(item_id = "001", trait_id = "organization", task_id = "task1", request_uid = "request1"),
    list(item_id = "001", trait_id = "evidence", task_id = "task2", request_uid = "request1"),
    list(item_id = "002", trait_id = "organization", task_id = "task3", request_uid = "request2")
  )
  template <- jsonlite::parse_json(readLines(test_path("fixtures", "rubric-results.jsonl"), n = 1L))
  results <- if (settled) lapply(1:2, function(i) {
    row <- modifyList(template, c(run[c("run_id", "mode", "provider", "endpoint", "model")],
      plan[[i]], list(attempt_id = "attempt1", manifest_sha256 = seal)), keep.null = TRUE)
    if (i == 2L) {
      row$status <- "invalid"
      row[c("primary_score", "primary_score_kind", "numeric_category_value", "category_label")] <-
        list(NULL, NULL, NULL, NULL)
    }
    json(canonical(row))
  }) else list()
  physical <- lapply(1:2, function(i) {
    attempted <- settled && i == 1L
    uncertain <- settled && i == 2L
    usage <- if (attempted) list(
      run_id = run$run_id, invocation_kind = "managed_bulk_live", attempt_id = "attempt1",
      request_uid = "request1", submission_id = "submission1", observation_id = "observation1",
      provider = run$provider, endpoint = run$endpoint, requested_model = run$model,
      semantics_version = 1L, usage_source = "openai.responses.usage", input_tokens = 40L,
      output_tokens = 0L, total_tokens = NULL
    )
    list(run_id = run$run_id, request_uid = paste0("request", i), attempt_id = paste0("attempt", i),
         attempt_number = 1L, authorization_id = NULL,
         attempt_state = if (attempted) "normalized" else if (uncertain) "uncertain" else "prepared",
         payload_sha256 = strrep("4", 64L), submission_id = if (settled) paste0("submission", i),
         submission_state = if (attempted) "resolved" else if (uncertain) "uncertain",
         certainty = if (attempted) "accepted" else if (uncertain) "unknown",
         observation_id = if (attempted) "observation1", selected_usage = usage,
         members = lapply(if (i == 1L) 1:2 else 3L, function(k) {
           list(task_id = plan[[k]]$task_id, result_seq = if (attempted) k,
                result_sha256 = if (attempted) digest::digest(charToRaw(paste0(
                  '[1,"normalized-result",', results[[k]], ']')), algo = "sha256", serialize = FALSE))
         }))
  })
  companion <- function(name, lines) {
    value <- artifact(lines)
    list(schema_version = 1L, name = name, rows = length(lines), artifact = c(
      value[c("sha256", "byte_length", "relative_path")],
      list(schema_version = 1L, media_type = "application/x-ndjson")))
  }
  files <- list(companion("physical.jsonl", vapply(physical, json, "")), list(name = "physical.csv"))
  if (scheduled) files[[3L]] <- companion("assessments.jsonl", vapply(plan, function(x) {
    json(c(list(schema_version = 1L), x))
  }, ""))
  # Corrupt a member digest through otherwise valid file metadata and framing.
  if (invalid_last) results[[2L]] <- sub('"status":"invalid"', '"status":"errored"', results[[2L]], fixed = TRUE)
  result <- artifact(results)
  manifest <- list(schema_version = 1L, normalized_result_schema = 1L,
    kind = "generative_bulk_live", run_id = run$run_id, source_manifest_sha256 = seal,
    bundle_id = bundle, result_high_water_mark = length(results), usage_high_water_mark = as.integer(settled),
    event_high_water_mark = 3L, files = files)
  target <- list(run = run, seal = seal, status = list(artifacts = list(run_directory = directory)))
  provenance <- list(run_id = run$run_id, data = list(manifest = manifest, bundle_id = bundle))
  export <- list(schema_version = 1L, command = "results export", status = "ok", run_id = run$run_id,
    run_status = "partial", artifacts = list(store = store), error = NULL,
    data = list(export_id = "export", format = "jsonl", view = "canonical", row_count = length(results),
                result_high_water_mark = length(results), incomplete_source = TRUE,
                files = list(result[c("path", "sha256", "byte_length")])))
  list(target = target, provenance = provenance, export = export)
}

test_that("generative cuts preserve original plan coverage, outcomes and once-only usage", {
  fixture <- live_result_fixture(withr::local_tempdir())
  local_mocked_bindings(original_scoring_target = function(...) fixture$target,
    original_scoring_query = function(target, command, ...) {
      if (command[[2L]] == "provenance") fixture$provenance else fixture$export
    })
  cut <- read_scoring_live_results("original")
  expect_identical(cut$results$status, c("complete", "invalid"))
  expect_identical(cut$assessments$item_id, c("001", "001", "002"))
  expect_identical(cut$assessments$trait_id, c("organization", "evidence", "organization"))
  expect_identical(cut$assessments$status, c("complete", "invalid", NA_character_))
  expect_equal(as.list(cut$coverage$overall), list(planned = 3, admitted = 1, unsuccessful = 1, missing = 1))
  expect_identical(cut$coverage$by_essay$item_id, c("001", "002"))
  expect_equal(cut$coverage$by_essay$missing, c(0, 1))
  usage <- scoring_usage(cut)
  expect_identical(usage$submission_id, c("submission1", "submission2"))
  expect_identical(usage$observation_id, c("observation1", NA_character_))
  expect_identical(usage$submission_state, c("resolved", "uncertain"))
  expect_identical(usage$submission_certainty, c("accepted", "unknown"))
  expect_identical(usage$attempt_state, c("normalized", "uncertain"))
  expect_identical(usage$usage_source, c("openai.responses.usage", NA_character_))
  expect_identical(usage$n_score_slots, c(2L, 1L))
  expect_identical(usage$input_tokens, c(40, NA_real_))
  expect_identical(usage$output_tokens, c(0, NA_real_))
  expect_true(all(is.na(usage$total_tokens)))
  expect_true(all(is.na(usage$reported_cost_amount)))
  expect_true(all(is.na(usage$estimated_cost_amount)))
  chunks <- list()
  projected <- read_scoring_live_results("original", chunk_size = 1L, on_chunk = function(rows) {
    chunks[[length(chunks) + 1L]] <<- rows
  })
  expect_length(chunks, 2L)
  expect_identical(do.call(rbind, chunks), cut$results)
  expect_null(projected$results)
  expect_identical(projected$usage, cut$usage)
  expect_identical(projected$coverage, cut$coverage)
})

test_that("generative zero and historical cuts distinguish unavailable schedule and evidence", {
  fixture <- live_result_fixture(withr::local_tempdir(), settled = FALSE)
  local_mocked_bindings(original_scoring_target = function(...) fixture$target,
    original_scoring_query = function(target, command, ...) {
      if (command[[2L]] == "provenance") fixture$provenance else fixture$export
    })
  cut <- read_scoring_live_results("original")
  expect_equal(nrow(cut$results), 0L)
  expect_equal(cut$coverage$overall$missing, 3L)
  expect_equal(nrow(scoring_usage(cut)), 2L)
  expect_true(all(is.na(scoring_usage(cut)$input_tokens)))
  expect_identical(scoring_usage(cut)$attempt_state, c("prepared", "prepared"))
  fixture <- live_result_fixture(withr::local_tempdir(), scheduled = FALSE)
  cut <- read_scoring_live_results("original")
  expect_equal(nrow(cut$results), 2L)
  expect_null(cut$assessments)
  expect_null(cut$coverage)
})

test_that("generative callbacks wait for whole-cut scientific verification", {
  fixture <- live_result_fixture(withr::local_tempdir(), invalid_last = TRUE)
  local_mocked_bindings(original_scoring_target = function(...) fixture$target,
    original_scoring_query = function(target, command, ...) {
      if (command[[2L]] == "provenance") fixture$provenance else fixture$export
    })
  assert_no_callback <- function(rows) stop("Unexpected unverified callback")
  expect_error(read_scoring_live_results("original", chunk_size = 1L, on_chunk = assert_no_callback),
               class = "rubricllm_run_identity_error")
  result <- fixture$export$data$files[[1L]]
  bytes <- readBin(result$path, "raw", n = result$byte_length)
  bytes[[4L]] <- as.raw(32L)
  writeBin(bytes, result$path)
  expect_error(read_scoring_live_results("original", on_chunk = assert_no_callback),
               class = "rubricllm_run_identity_error")
})
