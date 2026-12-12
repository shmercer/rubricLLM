test_that("the backend three-row rubric audit retains every score distinction", {
  path <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
  imported <- read_rubric_results(path)
  expect_identical(imported, read_rubric_results(test_path("fixtures", "rubric-results.jsonl")))
  expect_null(imported$export)
  scores <- imported$results

  expect_identical(scores$item_id, rep("001", 3))
  expect_identical(scores$trait_id, c("organization", "evidence", "evidence"))
  expect_identical(scores$attempt_id, c("attempt-1", "attempt-1", "attempt-2"))
  expect_identical(scores$task_id[2:3], rep("rubric-task-002", 2))
  expect_identical(scores$category_label, c("Proficient", "2", "3"))
  expect_identical(scores$numeric_category_value, c(2, 3, 8))
  expect_identical(scores$modal_category_label, c(NA, "3", NA))
  expect_identical(scores$modal_numeric_category_value, c(NA, 8, NA))
  expect_identical(scores$primary_score_kind, c("category_code", "expected", "category_code"))
  expect_equal(scores$primary_score, c(2, 6.05, 8))
  expect_equal(scores$expected_value, c(NA, 6.05, NA))
  expect_identical(scores$provider_expected_index, c(NA, 1.55, NA))
  expect_identical(scores$resolved_levels[[2L]],
                   data.frame(label = c("1", "2", "3"), numeric_value = c(1, 3, 8)))
  expect_identical(scores$probabilities[[2L]], c("1" = 0.1, "2" = 0.25, "3" = 0.65))
  expect_null(scores$probabilities[[1L]])
  expect_null(scores$probabilities[[3L]])
})

test_that("grouped contract failures stay beside successful members", {
  scores <- read_rubric_results(test_path("fixtures", "assessment-contract-r.csv"))$results
  partial <- scores[scores$run_id == "contract-partial", ]
  expect_identical(partial$item_id, c("001", "001"))
  expect_identical(partial$trait_id, c("001", "002"))
  expect_length(unique(partial$request_uid), 1L)
  expect_length(unique(partial$attempt_id), 1L)
  expect_identical(partial$status, c("complete", "invalid"))
  expect_identical(partial$error_kind, c(NA, "missing_output"))
  expect_identical(partial$primary_score, c(3, NA_real_))
  expect_identical(partial$explanation, c("Assessment for 001.", NA))
  expect_true(all(is.na(partial$input_tokens)))
})

test_that("result JSONL rejects ambiguous identities and malformed evidence", {
  source <- test_path("fixtures", "rubric-results.jsonl")
  path <- withr::local_tempfile(fileext = ".jsonl")
  json <- readLines(source)
  row <- jsonlite::parse_json(json[[2L]])
  write_row <- function(row) {
    writeLines(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA), path)
  }

  writeLines(c(json, json[[1L]]), path)
  expect_error(read_rubric_results(path), "Duplicate rubric result")
  writeLines(c(json[[1L]], ""), path)
  expect_error(read_rubric_results(path), "JSONL line 2")
  writeLines(sub('"item_id": "001"', '"item_id":1', json[[1L]], fixed = TRUE), path)
  expect_error(read_rubric_results(path), "item_id")
  writeLines(sub('"item_id": "001"', '"item_id": "001","item_id":"002"', json[[1L]],
                 fixed = TRUE), path)
  expect_error(read_rubric_results(path), "fields do not match")
  wrong_version <- row
  wrong_version$schema_version <- 2L
  write_row(wrong_version)
  expect_error(read_rubric_results(path), "unsupported normalized result schema_version")
  reversed <- row
  reversed$probabilities <- rev(row$probabilities)
  write_row(reversed)
  expect_error(read_rubric_results(path), "every level in rubric order")
  missing <- row
  missing$probabilities <- row$probabilities[-1L]
  write_row(missing)
  expect_error(read_rubric_results(path), "every level in rubric order")
  inconsistent <- row
  inconsistent$numeric_category_value <- 2
  write_row(inconsistent)
  expect_error(read_rubric_results(path), "must agree with resolved_levels")

  # A failed logical outcome may still carry observed distribution evidence.
  row$status <- "invalid"
  row[c("primary_score", "primary_score_kind")] <- list(NULL, NULL)
  write_row(row)
  failed <- read_rubric_results(path)$results
  expect_identical(failed$status, "invalid")
  expect_identical(failed$probabilities[[1L]], c("1" = 0.1, "2" = 0.25, "3" = 0.65))
  expect_identical(failed$primary_score, NA_real_)
})

test_that("native distributions validate mapped expectations and first modes", {
  path <- withr::local_tempfile(fileext = ".jsonl")
  fixture <- readLines(test_path("fixtures", "rubric-results.jsonl"))[[2L]]
  row <- jsonlite::parse_json(fixture)
  write_row <- function(row) {
    writeLines(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA), path)
  }

  wrong_expected <- row
  wrong_expected$expected_value <- wrong_expected$primary_score <- 99
  write_row(wrong_expected)
  expect_error(read_rubric_results(path), "expected_value.*mapped")

  wrong_mode <- row
  wrong_mode$modal_category_label <- "2"
  wrong_mode$modal_numeric_category_value <- 3
  write_row(wrong_mode)
  expect_error(read_rubric_results(path), "modal_category_label.*first")

  row$probabilities <- list(list(level_label = "1", probability = 0.375),
                            list(level_label = "2", probability = 0.375),
                            list(level_label = "3", probability = 0.25))
  row$expected_value <- row$primary_score <- 3.5
  row$modal_category_label <- "1"
  row$modal_numeric_category_value <- 1
  write_row(row)
  scores <- read_rubric_results(path)$results
  expect_identical(scores$modal_category_label, "1")
  expect_identical(scores$category_label, "2")
  expect_identical(scores$expected_value, 3.5)
  row$modal_category_label <- "2"
  row$modal_numeric_category_value <- 3
  write_row(row)
  expect_error(read_rubric_results(path), "modal_category_label.*first")
})

test_that("distribution validation uses the exported absolute tolerance only for the sum", {
  path <- withr::local_tempfile(fileext = ".jsonl")
  fixture <- readLines(test_path("fixtures", "rubric-results.jsonl"))[[2L]]
  row <- jsonlite::parse_json(fixture)
  row$probabilities[[1L]]$probability <- 0.25
  row$probabilities[[2L]]$probability <- 0.375
  row$probabilities[[3L]]$probability <- 0.4375
  row$expected_value <- row$primary_score <- 4.875
  row$probability_sum_tolerance <- 0.0625
  write_row <- function(row) {
    writeLines(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA), path)
  }

  write_row(row)
  scores <- read_rubric_results(path)$results
  expect_identical(scores$probabilities[[1L]], c("1" = 0.25, "2" = 0.375, "3" = 0.4375))
  expect_identical(scores$expected_value, 4.875)

  adjacent <- gsub("4.875", "4.8750000000000009", readLines(path), fixed = TRUE)
  writeLines(adjacent, path)
  expect_error(read_rubric_results(path), "expected_value.*mapped")

  row$probabilities[[1L]]$probability <- 0.25
  row$probabilities[[2L]]$probability <- 0.5
  row$probabilities[[3L]]$probability <- 0.25
  row$probability_sum_tolerance <- 0
  write_row(row)
  off_sum <- sub('"probability":0.25', '"probability":0.25000000000000022',
                 readLines(path), fixed = TRUE)
  writeLines(off_sum, path)
  expect_error(read_rubric_results(path), "probabilities.*valid sum")

  row$resolved_levels[[1L]]$numeric_value <- -4e16
  row$resolved_levels[[2L]]$numeric_value <- 2
  row$resolved_levels[[3L]]$numeric_value <- 4e16
  row$numeric_category_value <- row$modal_numeric_category_value <- 2
  row$modal_category_label <- "2"
  row$expected_value <- row$primary_score <- 1
  write_row(row)
  expect_identical(read_rubric_results(path)$results$expected_value, 1)
})

test_that("the R CSV marker and aliases are explicit", {
  source <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
  path <- withr::local_tempfile(fileext = ".csv")
  csv <- readLines(source)
  writeLines(gsub("\\bNA\\b", "MISSING", csv), path)
  expect_error(read_rubric_results(path), "invalid JSON")
  expect_identical(read_rubric_results(path, na_string = "MISSING"), read_rubric_results(source))

  writeLines(c(csv[[1L]], sub("^001,", "002,", csv[[2L]])), path)
  expect_error(read_rubric_results(path), "response_id.*must match")
  writeLines(c(csv[[1L]], sub("^001,", "NA,", csv[[2L]])), path)
  expect_error(read_rubric_results(path), "response_id.*must match")
  writeLines(c(csv[[1L]], paste0(csv[[2L]], ",extra")), path)
  expect_error(read_rubric_results(path), "same number of fields")
})

test_that("canonical CSV preserves escaped text, empty strings and reported zeros", {
  source <- test_path("fixtures", "batch-results-csv.csv")
  csv <- readLines(source)
  csv[[2L]] <- sub("Synthetic mock assessment.", "\\\\N", csv[[2L]], fixed = TRUE)
  csv[[3L]] <- sub("Synthetic mock assessment.", '"Line 1\r\n""Line 2"""',
                   csv[[3L]], fixed = TRUE)
  csv[[2L]] <- sub("complete,\\N,\\N,", "complete,\\N,,", csv[[2L]], fixed = TRUE)
  path <- withr::local_tempfile(fileext = ".csv")
  # Preserve the embedded CRLF even on Windows, where text output translates LF.
  writeBin(charToRaw(enc2utf8(paste(c(csv, ""), collapse = "\n"))), path)
  scores <- read_rubric_results(path)$results
  expect_identical(scores$explanation, c("\\N", 'Line 1\r\n"Line 2"'))
  expect_identical(scores$error_message, c("", NA_character_))

  json <- readLines(test_path("fixtures", "rubric-results.jsonl"))[[1L]]
  json <- sub('"cache_write_tokens": null', '"cache_write_tokens": 0', json, fixed = TRUE)
  path <- withr::local_tempfile(fileext = ".jsonl")
  writeLines(json, path)
  scores <- read_rubric_results(path)$results
  expect_identical(scores$cache_write_tokens, 0)
  expect_identical(scores$cache_read_tokens, NA_real_)
})

test_that("empty exports retain typed results and an unknown cut", {
  path <- withr::local_tempfile(fileext = ".jsonl")
  file.create(path)
  empty <- read_rubric_results(path)
  expect_identical(nrow(empty$results), 0L)
  expect_type(empty$results$attempt_id, "character")
  expect_type(empty$results$expected_value, "double")
  expect_length(empty$results$probabilities, 0L)
  expect_null(empty$export)

  original <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
  header <- withr::local_tempfile(fileext = ".csv")
  writeLines(readLines(original, n = 1L), header)
  expect_identical(read_rubric_results(header), empty)
})

test_that("the installed CLI formats retain the same grouped audit rows", {
  fixture <- function(name) test_path("fixtures", paste0("batch-", name))
  canonical <- read_rubric_results(fixture("results-jsonl.jsonl"),
                                  export = fixture("results-jsonl-envelope.json"))
  expect_identical(read_rubric_results(fixture("results-csv.csv"))$results, canonical$results)
  expect_identical(read_rubric_results(fixture("results-r.csv"))$results, canonical$results)
  expect_identical(canonical$export$run_id, "007")
  expect_false(canonical$export$data$incomplete_source)
  expect_identical(canonical$results$item_id, c("001", "001"))
  expect_true(all(is.na(canonical$results$input_tokens)))
  expect_length(unique(canonical$results$attempt_id), 1L)
  expect_error(read_rubric_results(fixture("results-r.csv"),
                                   export = fixture("results-jsonl-envelope.json")), "SHA-256")

  partial <- read_rubric_results(fixture("partial.jsonl"),
                                 export = fixture("partial-envelope.json"))
  expect_true(partial$export$data$incomplete_source)
  expect_identical(partial$export$data$result_high_water_mark, 0L)
  expect_identical(nrow(partial$results), 0L)

  # A valid file fingerprint alone does not establish the claimed cut metadata.
  path <- withr::local_tempfile(fileext = ".json")
  envelope <- canonical$export
  envelope$data$row_count <- 1L
  jsonlite::write_json(envelope, path, auto_unbox = TRUE, null = "null")
  expect_error(read_rubric_results(fixture("results-jsonl.jsonl"), export = path), "row count")

  envelope <- canonical$export
  envelope$data$result_high_water_mark <- 0L
  jsonlite::write_json(envelope, path, auto_unbox = TRUE, null = "null")
  expect_error(read_rubric_results(fixture("results-jsonl.jsonl"), export = path),
               "row count exceeds the result high-water mark")
})

copy_audit_fixture <- function(kind, root) {
  manifest_path <- test_path("fixtures", paste0(kind, "-audit.json"))
  manifest <- jsonlite::read_json(manifest_path)
  for (entry in manifest$files) {
    if (!endsWith(entry$name, ".jsonl")) {
      next
    }
    fixture <- if (kind == "batch" && entry$name == "results.jsonl") "batch-results-jsonl.jsonl" else
      paste(kind, entry$name, sep = "-")
    path <- file.path(root, entry$artifact$relative_path)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(test_path("fixtures", fixture), path, overwrite = TRUE)) {
      stop("Cannot copy audit fixture.")
    }
  }
  manifest_path
}

replace_audit_companion <- function(manifest_path, root, name, bytes, rows) {
  manifest <- jsonlite::read_json(manifest_path)
  index <- match(name, vapply(manifest$files, `[[`, "", "name"))
  entry <- manifest$files[[index]]
  sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  entry$artifact$relative_path <- file.path("objects", substr(sha, 1L, 2L), sha, fsep = "/")
  entry$artifact$sha256 <- sha
  entry$artifact$byte_length <- length(bytes)
  entry$rows <- rows
  manifest$files[[index]] <- entry
  path <- file.path(root, entry$artifact$relative_path)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeBin(bytes, path)
  manifest_path <- tempfile(tmpdir = root, fileext = ".json")
  jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, null = "null")
  manifest_path
}

test_that("Batch usage stays on one physical member receipt for two traits", {
  root <- withr::local_tempdir()
  manifest <- copy_audit_fixture("batch", root)
  bundle <- read_rubric_audit(manifest, run_dir = root)

  expect_identical(bundle$verification, "not_verified")
  expect_identical(bundle$manifest$run_id, "007")
  expect_identical(bundle$manifest$cut$member_receipt_count, 1L)
  expect_identical(bundle$results$trait_id, c("evidence", "clarity"))
  expect_length(bundle$members, 1L)
  member <- bundle$members[[1L]]
  expect_identical(bundle$results$attempt_id, rep(member$preparation$attempt_id, 2))
  expect_identical(member$evidence$usage$input_tokens, 7L)
  expect_identical(member$evidence$usage$output_tokens, 3L)
  expect_null(member$evidence$usage$reported_cost)
  expect_true(all(is.na(bundle$results$input_tokens)))

  entry <- Filter(function(x) x$name == "members.jsonl", bundle$manifest$files)[[1L]]
  cat(" ", file = file.path(root, entry$artifact$relative_path), append = TRUE)
  expect_error(read_rubric_audit(manifest, run_dir = root), "members.jsonl.*SHA-256")
})

test_that("Batch summaries count grouped results and physical evidence independently", {
  root <- withr::local_tempdir()
  audit <- read_rubric_audit(copy_audit_fixture("batch", root), root)
  class(audit) <- "rubric_batch_audit"
  expect_error(summary(audit), "Expected a verified audit")
  # Start at the verified reader's in-memory boundary with the grouped fixture.
  audit$verification <- "verified"
  audit$manifest$bundle_id <- strrep("b", 64L)
  local_mocked_bindings(scoring_batch_provenance = function(...) stop("Unexpected audit read"))

  overview <- summary(audit)
  expect_identical(overview$run_id, "007")
  expect_identical(overview$bundle_id, audit$manifest$bundle_id)
  expect_identical(overview$source_manifest_sha256, audit$manifest$cut$source_manifest_sha256)
  expect_equal(sum(overview$outcomes), 2L)
  expect_identical(overview$scores$trait_id, c("evidence", "clarity"))
  expect_identical(overview$scores$min_score, audit$results$primary_score)
  expect_identical(audit$results$item_id, c("001", "001"))
  expect_equal(overview$n_observed_attempts, 1L)
  expect_identical(overview$tokens$total, c(7, 3, rep(NA_real_, 4L)))
  expect_equal(nrow(overview$reported_charges), 0L)
  expect_equal(overview$n_observed_attempts_without_reported_charge, 1L)
  expect_identical(overview$estimated_cost, NA_real_)

  member <- audit$members[[1L]]
  member$evidence$usage$output_tokens <- 0
  member$evidence$usage$cache_read_tokens <- 0
  charge <- list(amount = "0.0000", currency = "USD", source = "synthetic.reported_cost")
  member$evidence$usage$reported_cost <- charge
  audit$members[[1L]] <- member
  add_attempt <- function(id, reported_charge, kind = "response") {
    extra <- member
    extra$preparation$member_key <- id
    extra$preparation$attempt_id <- id
    extra$preparation$parent_receipt_sha256 <- strrep("a", 64L)
    extra$result_ids <- list()
    extra$evidence$member_key <- id
    extra$evidence$kind <- kind
    extra$evidence$identity$attempt_id <- extra$evidence$usage$attempt_id <- id
    extra$evidence$identity$observation_id <- extra$evidence$usage$observation_id <- id
    extra$evidence$usage["reported_cost"] <- list(reported_charge)
    extra
  }
  audit$members[[2L]] <- add_attempt("retry-1", utils::modifyList(charge, list(currency = "CAD")))
  audit$members[[3L]] <- add_attempt("retry-2", NULL, "provider_error")
  audit$members[[3L]]$evidence$usage["cache_read_tokens"] <- list(NULL)
  audit$manifest$cut$member_receipt_count <- 3L

  usage <- batch_usage_rows(audit)
  expect_identical(usage$cache_read_tokens, c(0, 0, NA_real_))
  expect_identical(usage$reported_cost_amount, c("0.0000", "0.0000", NA_character_))

  overview <- summary(audit)
  expect_equal(sum(overview$outcomes), 2L)
  expect_equal(overview$n_observed_attempts, 3L)
  expect_identical(overview$tokens$n_attempts_reporting, c(3, 3, 0, 2, 0, 0))
  expect_identical(overview$tokens$total, c(21, 0, rep(NA_real_, 4L)))
  expect_identical(overview$reported_charges$reported_cost_amount, rep("0.0000", 2L))
  expect_identical(overview$reported_charges$reported_cost_currency, c("USD", "CAD"))
  expect_identical(overview$reported_charges$reported_cost_source, rep("synthetic.reported_cost", 2L))
  expect_identical(overview$reported_charges$n_attempts, c(1L, 1L))
  expect_equal(overview$n_observed_attempts_without_reported_charge, 1L)
  expect_output(print(overview), "3 of 3 prepared member attempts with receipts")
  expect_output(print(overview), "output_tokens +3 +0")
  expect_output(print(overview), "cache_read_tokens +2 +unavailable")

  pending <- add_attempt("retry-3", NULL)
  pending["evidence"] <- list(NULL)
  audit$members[[4L]] <- pending
  overview <- summary(audit)
  expect_equal(overview$members[["pending"]], 1L)
  expect_identical(overview$tokens$n_attempts_reporting, c(3, 3, 0, 2, 0, 0))
  expect_true(all(is.na(overview$tokens$total)))
  expect_equal(overview$n_observed_attempts_without_reported_charge, 1L)

  audit$members[[4L]]$preparation$attempt_id <- member$preparation$attempt_id
  expect_error(summary(audit), "duplicate member or shard identity")
})

test_that("detached OpenAI Batch v2 retains unresolved and control evidence", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("openai-batch", root)
  audit <- read_rubric_audit(path, root)
  expect_identical(audit$verification, "not_verified")
  expect_identical(audit$manifest$run_id, "007")
  expect_identical(audit$manifest$cut$member_receipt_count, 0L)
  expect_length(audit$members, 2L)
  expect_true(all(vapply(audit$members, function(member) {
    is.null(member$evidence) && identical(member$result_ids, list())
  }, logical(1))))
  expect_identical(audit$controls[[1L]]$kind, "stop")
  expect_equal(nrow(audit$results), 0L)
  expect_error(scoring_batch_usage(audit, audit$manifest$bundle_id, "fixture"), "run_dir")
})

test_that("named OpenAI Batch inspection binds the exact receipt and cut", {
  # Match the canonical store path returned by read_scoring_run().
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  run_dir <- file.path(store, "runs", strrep("a", 64))
  fixture_manifest <- copy_audit_fixture("openai-batch", run_dir)
  manifest <- jsonlite::read_json(fixture_manifest)
  id <- manifest$bundle_id
  path <- file.path(run_dir, "batch", "audits", paste0(id, ".json"))
  run <- structure(list(store = store, run_id = "007", provider = "openai",
                        endpoint = "responses", mode = "batch_native",
                        batch = list(manifest = file.path(run_dir, "manifest.json"),
                                     manifest_sha256 = manifest$cut$source_manifest_sha256,
                                     accepted_jobs = list())), class = "rubricllm_run")
  envelope <- list(schema_version = 1L, command = "results provenance", status = "ok",
                   run_id = run$run_id, run_status = "submitted",
                   artifacts = list(store = store, export = path),
                   data = list(manifest_path = path, manifest = manifest), error = NULL)
  returned <- envelope
  exit <- 0L
  calls <- 0L
  console <- normalizePath(file.path(R.home("bin"), if (.Platform$OS.type == "windows") {
    "Rscript.exe"
  } else "Rscript"), winslash = "/", mustWork = TRUE)
  pin <- read_backend_pin("named_batch_audit_backend")
  identity_reply <- list(
    schema_version = 1L, command = "installed-identity", status = "ok",
    run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
    data = list(installed_identity_version = 1L, package_version = pin$version,
                package_payload_sha256 = pin$package_payload_sha256,
                named_batch_audit_verification = list(schema_version = 1L,
                                                       audit_schema_versions = list(1L, 2L, 3L, 4L))),
    error = NULL
  )
  identity_metadata <- identity_reply
  identity_status <- 0L
  withr::local_options(rubricllm.backend = console)
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    run_backend_process = function(executable, args, env = backend_process_env(), ...) {
      expect_identical(executable, console)
      expect_false("OPENAI_API_KEY" %in% names(env))
      if (identical(args, "--version")) {
        return(list(status = 0L, stdout = paste("judgmentllm", pin$version)))
      }
      if (identical(args, c("installed-identity", "--json"))) {
        return(list(status = identity_status, stdout = rubric_encode_json(identity_metadata)))
      }
      expect_identical(args, c("results", "provenance", "--run", "007", "--store", store,
                              "--bundle-id", id, "--json"))
      calls <<- calls + 1L
      list(status = exit, stdout = rubric_encode_json(returned))
    }
  )
  run$backend_version <- pin$version
  original <- run
  withr::local_envvar(OPENAI_API_KEY = "synthetic-inspection-key")
  unsupported <- "rubricllm_scoring_batch_unsupported"
  identity_status <- 2L
  expect_error(scoring_batch_provenance(original, id), "installed build identity", class = unsupported)
  identity_status <- 0L
  identity_metadata$artifacts <- list()
  expect_error(scoring_batch_usage(original, id), "invalid installed identity envelope", class = unsupported)
  identity_metadata <- identity_reply
  identity_metadata$data$installed_identity_version <- 2L
  expect_error(scoring_batch_usage(original, id), "incompatible installed identity metadata", class = unsupported)
  identity_metadata <- identity_reply
  identity_metadata$data$package_payload_sha256 <- strrep("b", 64)
  expect_error(scoring_batch_usage(original, id), "reviewed package payload fingerprint", class = unsupported)
  expect_error(scoring_batch_usage(original, id, console), "reviewed package payload fingerprint",
               class = unsupported)
  identity_metadata <- identity_reply
  identity_metadata$data$named_batch_audit_verification$schema_version <- 2L
  expect_error(scoring_batch_usage(original, id), "named audit protocol and schema", class = unsupported)
  identity_metadata$data$named_batch_audit_verification <- list(schema_version = 1L,
                                                               audit_schema_versions = list(1L, 3L, 4L))
  expect_error(scoring_batch_usage(original, id), "named audit protocol and schema", class = unsupported)
  expect_identical(calls, 0L)
  identity_metadata <- identity_reply
  audit <- scoring_batch_provenance(original, id)
  expect_identical(audit$verification, "verified")
  expect_identical(audit$manifest$cut, manifest$cut)
  expect_identical(audit$manifest$bundle_id, id)
  before_summary <- calls
  overview <- summary(audit)
  expect_identical(calls, before_summary)
  expect_equal(sum(overview$outcomes), 0L)
  expect_equal(overview$members[["no_accepted_job"]], 2L)
  expect_equal(overview$n_observed_attempts, 0L)
  expect_true(all(is.na(overview$tokens$total)))

  usage <- scoring_batch_usage(original, id, rubricllm_backend(console))
  expect_identical(scoring_batch_usage(original, id), usage)
  expect_identical(usage$member_state, rep("no_accepted_job", 2))
  expect_identical(usage$input_tokens, rep(NA_real_, 2))
  expect_identical(usage$n_results, c(0L, 0L))
  expect_identical(usage$bundle_id, rep(id, 2))

  # Exercise the R boundary even if a console returns updated companion
  # hashes alongside contradictory member identities.
  member_rows <- audit$members
  member_rows[[2L]]$preparation$member_key <- member_rows[[1L]]$preparation$member_key
  member_manifest <- function(rows) {
    jsonl <- vapply(rows, function(row) {
      jsonlite::toJSON(row, auto_unbox = TRUE, null = "null")
    }, "")
    jsonlite::read_json(replace_audit_companion(
      fixture_manifest, run_dir, "members.jsonl",
      charToRaw(paste0(jsonl, "\n", collapse = "")), length(rows)
    ))
  }
  returned$data$manifest <- member_manifest(member_rows)
  expect_error(scoring_batch_usage(original, id, console), "duplicate member or shard identity")
  member_rows <- audit$members
  member_rows[[2L]]$preparation$shard_id <- "different-shard"
  returned$data$manifest <- member_manifest(member_rows)
  expect_error(scoring_batch_usage(original, id, console), "mismatched or duplicate member")

  invalid <- "rubricllm_backend_protocol_error"
  returned <- envelope
  returned$data$manifest$bundle_id <- strrep("b", 64)
  expect_error(scoring_batch_usage(original, id, console), class = invalid)
  returned <- envelope
  returned$data$manifest$cut$source_manifest_sha256 <- strrep("c", 64)
  expect_error(scoring_batch_provenance(original, id, console), class = invalid)
  returned <- envelope
  returned$artifacts$store <- dirname(store)
  expect_error(scoring_batch_provenance(original, id, console), class = invalid)
  returned <- envelope
  returned$run_id <- "008"
  expect_error(scoring_batch_provenance(original, id, console), class = invalid)
  returned <- envelope
  run$batch$accepted_jobs <- list(list(shard_id = "shard", submission_id = "job", remote_id = "remote"))
  expect_error(scoring_batch_provenance(store, id, console), class = invalid)
  count <- calls
  expect_error(scoring_batch_provenance(original, id, console), class = "rubricllm_run_identity_error")
  expect_error(scoring_batch_provenance(store, "../other", console), "bundle_id")
  expect_identical(calls, count)

  exit <- 1L
  returned$status <- "error"
  returned$error <- list(category = "execution", message = "Synthetic unattested cut", retryable = FALSE)
  expect_error(scoring_batch_provenance(store, id, console), class = "rubricllm_backend_command_error")
})

test_that("named Anthropic audits bind the sealed model before backend selection", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  path <- file.path(store, "manifest.json")
  id <- strrep("a", 64L)
  proof <- strrep("b", 64L)
  job <- list(shard_id = "shard", submission_id = strrep("c", 64L), remote_id = "job")
  receipt <- list(schema_version = 1L, instance_id = job$submission_id,
    intent_sha256 = strrep("d", 64L), outcome = "accepted", remote_id = job$remote_id,
    fence = NULL, created_at = "2030-01-01T00:00:00Z", expires_at = "2030-01-02T00:00:00Z")
  save_preparation <- function(manifest) {
    writeLines(rubric_encode_json(manifest), path)
    digest::digest(path, algo = "sha256", file = TRUE)
  }
  calls <- character()
  local_mocked_bindings(
    scoring_saved_handle = function(...) saved,
    scoring_run_backend = function(...) {
      calls <<- c(calls, "discovery")
      list(executable = "fixture", version = pin$version)
    },
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(args, c("installed-identity", "--json"))
      expect_false(any(c("ANTHROPIC_API_KEY", "OPENAI_API_KEY") %in% names(env)))
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, command = "installed-identity", status = "ok",
        run_id = NULL, run_status = NULL, artifacts = setNames(list(), character()),
        data = list(installed_identity_version = 1L, package_version = pin$version,
          package_payload_sha256 = pin$package_payload_sha256,
          named_batch_audit_verification = list(schema_version = 1L, audit_schema_versions = list(3L))),
        error = NULL
      )))
    },
    batch_call = function(action, run, backend, extra, ...) {
      calls <<- c(calls, action)
      if (action == "provenance") {
        cut_path <- file.path(store, "batch", "audits", paste0(id, ".json"))
        return(list(status = "ok", run_id = run$run_id, artifacts = list(export = cut_path),
          data = list(manifest = audit$manifest, manifest_path = cut_path)))
      }
      expect_identical(action, "create-proof")
      expect_identical(extra, c("--manifest-sha256", seal, "--expected-create-proof-sha256", proof))
      list(status = "ok", run_id = run$run_id, data = list(
        proof_version = 1L, source_manifest_sha256 = seal, state = "accepted",
        acceptance = list(schema_version = 1L, run_id = run$run_id, source_manifest_sha256 = seal,
          shard_id = job$shard_id, submission_id = job$submission_id, create_receipt = receipt),
        create_proof_sha256 = proof))
    },
    read_audit_bundle = function(...) audit
  )

  for (scope in c("preparation", "direct", "historical", "sonnet")) {
    model <- if (scope == "sonnet") "claude-sonnet-5-5" else "claude-haiku-5-5"
    accepted <- scope != "preparation"
    preparation <- list(schema_version = 14L, run_id = "001", task_kind = "rubric",
      generation = list(provider = "anthropic", endpoint = "messages", model = model,
                        settings = list(max_output_tokens = 2048L)),
      batch_context = list(endpoint = "messages", model = model),
      execution = list(mode = "batch_native", cache_policy = "off", explanations = FALSE,
                       grouping = if (scope %in% c("preparation", "direct")) "grouped" else "independent"),
      batch_shard_count = 1L, batch_member_count = 1L)
    seal <- save_preparation(preparation)
    saved <- list(store = store, mode = "batch_native", provider = "anthropic",
      endpoint = "messages", model = model, run_id = "001",
      batch = list(manifest = path, manifest_sha256 = seal,
        accepted_jobs = if (accepted) list(job) else list(),
        create_receipt = if (accepted) receipt,
        create_proof_sha256 = if (scope == "direct") proof))
    audit <- list(manifest = list(kind = "native_batch_audit", schema_version = 3L,
      run_id = "001", bundle_id = id, cut = list(source_manifest_sha256 = seal,
        result_high_water_mark = 0L, member_receipt_count = 0L)),
      jobs = list(list(schema_version = 1L, preparation = list(run_id = "001", shard_id = job$shard_id),
        submission_id = if (accepted) job$submission_id, remote_id = if (accepted) job$remote_id)),
      operations = if (accepted) list(list(intent = list(kind = "create", instance_id = job$submission_id,
        run_id = "001", shard_id = job$shard_id, manifest_sha256 = seal), receipt = receipt)) else list(),
      results = data.frame(provider = character(), endpoint = character(), model = character(),
        mode = character(), attempt_id = character(), request_uid = character()),
      members = list(list(preparation = list(member_key = "member", shard_id = job$shard_id,
        request_uid = "request", attempt_id = "attempt", parent_receipt_sha256 = NULL), result_ids = list())))
    pin <- read_backend_pin(switch(scope, historical = "named_batch_audit_backend",
      sonnet = "ordinary_sonnet_batch_backend", "ordinary_anthropic_batch_backend"))
    calls <- character()
    expect_identical(scoring_batch_provenance(store, id)$verification, "verified")
    expect_identical(scoring_batch_usage(store, id)$member_state,
                     if (accepted) "pending" else "no_accepted_job")
    expect_identical(calls, rep(c("discovery", "provenance", if (scope == "direct") "create-proof"), 2L))
    if (scope == "preparation") {
      invalid <- "rubricllm_backend_protocol_error"
      calls <- character()
      saved$model <- "claude-sonnet-5-5"
      expect_error(scoring_batch_provenance(store, id), class = invalid)
      expect_error(scoring_batch_usage(store, id), class = invalid)
      saved$model <- model
      preparation$batch_context$model <- "different-synthetic-model"
      saved$batch$manifest_sha256 <- save_preparation(preparation)
      expect_error(scoring_batch_provenance(store, id), class = invalid)
      expect_identical(calls, character())
    }
  }
})

test_that("Decisions question links and unavailable physical usage stay intact", {
  root <- withr::local_tempdir()
  manifest <- copy_audit_fixture("decisions", root)
  bundle <- read_rubric_audit(manifest, run_dir = root)

  expect_length(bundle$questions, 2L)
  expect_length(bundle$physical, 1L)
  physical <- bundle$physical[[1L]]
  expect_identical(lapply(bundle$questions, function(x) x$identity$submission_id),
                   rep(list(physical$identity$submission_id), 2))
  expect_identical(bundle$questions[[1L]]$source_record_id, "001")
  expect_null(bundle$questions[[1L]]$status)
  expect_null(physical$selected_usage)
  expect_null(bundle$manifest$totals$input_tokens)
  expect_identical(bundle$manifest$totals$known_invocations, 0L)
})

test_that("Decisions usage keeps prepared slots and unavailable evidence", {
  root <- withr::local_tempdir()
  audit <- read_rubric_audit(copy_audit_fixture("decisions", root), root)
  usage <- scoring_usage(audit)

  expect_equal(nrow(usage), 1L)
  expect_identical(usage$n_score_slots, 2L)
  expect_identical(usage$task_ids[[1L]], vapply(audit$questions, function(row) {
    row$question$task_id
  }, character(1)))
  expect_identical(usage$invocation_evidence, "not_started")
  expect_identical(usage$usage_selection, "unavailable")
  expect_identical(usage$input_tokens, NA_real_)
  expect_identical(usage$total_tokens, NA_real_)
  expect_identical(usage$reported_cost_amount, NA_character_)

  # Model two independent stores with the same local IDs.
  independent <- audit
  independent$manifest$source_manifest_sha256 <- digest::digest("another run", algo = "sha256")
  independent$manifest$bundle_id <- digest::digest("another bundle", algo = "sha256")
  combined <- scoring_usage(list(first = audit, second = independent))
  expect_identical(combined$run_id, rep(usage$run_id, 2L))
  expect_identical(combined$submission_id, rep(usage$submission_id, 2L))
  expect_false(anyDuplicated(combined[c("source_manifest_sha256", "run_id", "submission_id")]) > 0L)
  expect_error(scoring_usage(list(audit, audit)), "only one audit snapshot per run")

  later <- audit
  later$manifest$bundle_id <- independent$manifest$bundle_id
  expect_error(scoring_usage(list(audit, later)), "only one audit snapshot per run")
  later$questions[[1L]]$identity$attempt_id <- "other-attempt"
  expect_error(scoring_usage(later), "match their physical submission")
})

test_that("request usage requires Decisions rubric evidence", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("batch", root)
  batch <- read_rubric_audit(path, root)
  expect_error(scoring_usage(batch), "Decisions v1 rubric audit bundle")
  expect_error(scoring_usage(NULL), "Decisions v1 rubric audit bundle")
  expect_error(read_rubric_audit(path, root, usage_only = TRUE), "requires a synthetic Decisions")
  expect_error(read_rubric_audit(path, root, usage_only = NA), "must be TRUE or FALSE")
})

test_that("a usage projection retains score identities and uses the physical byte budget", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("decisions", root)
  full <- read_rubric_audit(path, root)
  cap <- full$manifest$files[[3L]]$artifact$byte_length
  expect_error(read_rubric_audit(path, root, cap), "questions.jsonl.*max_companion_bytes")
  expect_error(read_rubric_audit(path, root, cap - 1L, usage_only = TRUE),
               "physical.jsonl.*max_companion_bytes")

  projected <- read_rubric_audit(path, root, cap, usage_only = TRUE)
  expect_identical(projected$manifest, full$manifest)
  expect_identical(projected$physical, full$physical)
  expect_named(projected$questions[[1L]], c("identity", "question"))
  expect_named(projected$questions[[1L]]$identity, c("run_id", "submission_id", "request_uid", "attempt_id"))
  expect_named(projected$questions[[1L]]$question, c("kind", "trait_id", "task_id"))
  expect_identical(scoring_usage(projected), scoring_usage(full))
  expect_error(scoring_usage(list(projected, full)), "only one audit snapshot per run")
})

test_that("usage projection requires v1 provenance records and nonempty score IDs", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("decisions", root)
  audit <- read_rubric_audit(path, root)
  replace <- function(name, rows) {
    lines <- vapply(rows, function(row) {
      as.character(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null"))
    }, "")
    bytes <- charToRaw(paste0(paste(lines, collapse = "\n"), "\n"))
    replace_audit_companion(path, root, paste0(name, ".jsonl"), bytes, length(rows))
  }

  for (kind in c("question", "physical")) {
    name <- if (kind == "question") "questions" else "physical"
    provenance_version <- paste0(kind, "_provenance_version")
    for (field in c("schema_version", provenance_version)) {
      rows <- audit[[name]]
      rows[[1L]][[field]] <- 2L
      changed <- replace(name, rows)
      expect_identical(read_rubric_audit(changed, root)[[name]][[1L]][[field]], 2L)
      expect_error(read_rubric_audit(changed, root, usage_only = TRUE),
                   paste("Expected v1 Decisions", kind, "provenance records"))
    }
  }

  for (field in c("trait_id", "task_id")) {
    rows <- audit$questions
    rows[[1L]]$question[[field]] <- ""
    changed <- replace("questions", rows)
    expect_identical(read_rubric_audit(changed, root)$questions[[1L]]$question[[field]], "")
    expect_error(read_rubric_audit(changed, root, usage_only = TRUE),
                 "Expected nonempty Decisions rubric trait and task IDs")
  }
})

test_that("usage projection verifies exact bytes and record counts across chunks", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("decisions", root)
  lines <- readLines(test_path("fixtures", "decisions-questions.jsonl"))
  # The second line spans the read boundary and ends at exactly 64 KiB with CRLF.
  padding <- strrep(" ", 64L * 1024L - nchar(lines[[2L]], type = "bytes") - 2L)
  first <- paste0(lines[[1L]], "\n")
  second <- paste0(lines[[2L]], padding, "\r\n")
  bytes <- charToRaw(paste0(first, second))
  changed <- replace_audit_companion(path, root, "questions.jsonl", bytes, 2L)
  report <- function(path) scoring_usage(read_rubric_audit(path, root, usage_only = TRUE))
  expect_identical(report(changed), report(path))

  extra <- replace_audit_companion(path, root, "questions.jsonl",
                                   charToRaw(paste0(first, second, "\n")), 2L)
  expect_error(report(extra), "JSONL line 3 contains invalid JSON")
  wrong_count <- replace_audit_companion(path, root, "questions.jsonl", bytes, 1L)
  expect_error(report(wrong_count), "published record count or shape")
  oversized <- replace_audit_companion(path, root, "questions.jsonl",
                                       charToRaw(paste0(first, " ", second)), 2L)
  expect_error(report(oversized), "record exceeds the 64 KiB usage projection limit")

  manifest <- jsonlite::read_json(changed)
  companion <- file.path(root, manifest$files[[1L]]$artifact$relative_path)
  bytes[[1L]] <- charToRaw("!")
  writeBin(bytes, companion)
  expect_error(report(changed), "questions.jsonl.*published byte length or SHA-256")
  manifest$files[[1L]]$artifact$byte_length <- 32L * 1024L^2 + 1L
  jsonlite::write_json(manifest, changed, auto_unbox = TRUE, null = "null")
  expect_error(report(changed), "questions.jsonl.*32 MiB usage projection limit")
})

test_that("usage projection rejects conflicting attribution and duplicate task slots", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("decisions", root)
  questions <- read_rubric_audit(path, root)$questions
  check <- function(rows) {
    lines <- vapply(rows, function(row) {
      as.character(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null"))
    }, "")
    bytes <- charToRaw(paste0(paste(lines, collapse = "\n"), "\n"))
    changed <- replace_audit_companion(path, root, "questions.jsonl", bytes, length(rows))
    scoring_usage(read_rubric_audit(changed, root, usage_only = TRUE))
  }
  for (field in c("submission_id", "request_uid", "attempt_id")) {
    mismatched <- questions
    mismatched[[1L]]$identity[[field]] <- "another-id"
    expect_error(check(mismatched), "match their physical submission identities")
  }
  mismatched <- questions
  mismatched[[1L]]$identity$run_id <- "another-run"
  expect_error(check(mismatched), "conflicting or duplicate submission_id identities")
  mismatched[[1L]]$identity$request_uid <- list("another-request")
  expect_error(check(mismatched), "missing or invalid submission identities")
  choice <- questions
  choice[[1L]]$question$kind <- "choice"
  expect_error(check(choice), "Expected Decisions rubric score questions")
  expect_error(check(c(questions, questions[1L])), "Duplicate score task in one Decisions submission")
})

test_that("usage projection refuses source length changes after checking the file", {
  root <- withr::local_tempdir()
  path <- copy_audit_fixture("decisions", root)
  artifact <- jsonlite::read_json(path)$files[[1L]]$artifact
  companion <- file.path(root, artifact$relative_path)
  size <- audit_regular_file_size
  local_mocked_bindings(audit_regular_file_size = function(path, label) {
    if (label == "questions.jsonl") artifact$byte_length else size(path, label)
  })
  read <- function() read_rubric_audit(path, root, usage_only = TRUE)
  bytes <- readBin(companion, "raw", n = artifact$byte_length)
  writeBin(c(bytes, charToRaw(" ")), companion)
  expect_error(read(), "questions.jsonl.*published byte length or SHA-256")
  writeBin(head(bytes, -1L), companion)
  expect_error(read(), "questions.jsonl.*published byte length or SHA-256")
})

test_that("synthetic audits accept companion links within the run directory", {
  root <- withr::local_tempdir()
  manifest <- copy_audit_fixture("decisions", root)
  entry <- jsonlite::read_json(manifest)$files[[1L]]
  companion <- file.path(root, entry$artifact$relative_path)
  inside <- file.path(root, "questions.jsonl")
  expect_true(file.rename(companion, inside))
  if (!isTRUE(suppressWarnings(file.symlink(inside, companion)))) {
    skip("Cannot create a companion symlink within the run directory")
  }
  expect_identical(scoring_usage(read_rubric_audit(manifest, root))$n_score_slots, 2L)
})

test_that("synthetic audits reject companion links outside the run directory", {
  parent <- withr::local_tempdir()
  root <- file.path(parent, "run")
  outside <- file.path(parent, "run-other")
  dir.create(outside)
  manifest <- copy_audit_fixture("decisions", root)
  entry <- jsonlite::read_json(manifest)$files[[1L]]
  companion <- file.path(root, entry$artifact$relative_path)

  # Keep the exact bytes so only the resolved location distinguishes the cases.
  external <- file.path(outside, "questions.jsonl")
  expect_true(file.rename(companion, external))
  expect_false(file.exists(companion))
  if (!isTRUE(suppressWarnings(file.symlink(external, companion)))) {
    skip("Cannot create a companion symlink to a file outside the run directory")
  }
  expect_identical(fs::path_real(companion), fs::path_real(external))
  expect_error(read_rubric_audit(manifest, root), "questions.jsonl.*inside the audit run directory")
  expect_error(read_rubric_audit(manifest, root, usage_only = TRUE),
               "questions.jsonl.*inside the audit run directory")
})

test_that("local synthetic audit reads reject oversize files before reading bytes", {
  root <- withr::local_tempdir()
  manifest <- copy_audit_fixture("decisions", root)
  entry <- jsonlite::read_json(manifest)$files[[1L]]
  cap <- entry$artifact$byte_length
  expect_identical(scoring_usage(read_rubric_audit(manifest, root, cap))$n_score_slots, 2L)

  large_manifest <- file.path(root, "large.json")
  writeBin(raw(scoring_handle_max_bytes + 1L), large_manifest)
  read_bytes <- read_audit_bytes
  local_mocked_bindings(read_audit_bytes = function(path, size) {
    if (path == fs::path_real(manifest)) return(read_bytes(path, size))
    stop("An oversized file must be rejected before reading")
  })
  expect_error(read_rubric_audit(large_manifest, root), "manifest exceeds the 1 MiB size limit")
  expect_error(read_rubric_audit(manifest, root, cap - 1L), "questions.jsonl.*max_companion_bytes")
  cat(" ", file = file.path(root, entry$artifact$relative_path), append = TRUE)
  expect_error(read_rubric_audit(manifest, root, cap), "questions.jsonl.*max_companion_bytes")
  expect_error(read_rubric_audit(manifest, root, Inf), "nonnegative whole number")
})

test_that("local synthetic audit reads reject non-regular manifests and companions", {
  root <- withr::local_tempdir()
  manifest <- copy_audit_fixture("decisions", root)
  entry <- jsonlite::read_json(manifest)$files[[1L]]
  companion <- file.path(root, entry$artifact$relative_path)
  unlink(companion)
  dir.create(companion)
  read_bytes <- read_audit_bytes
  local_mocked_bindings(read_audit_bytes = function(path, size) {
    if (path == fs::path_real(manifest)) return(read_bytes(path, size))
    stop("A non-regular file must be rejected before reading")
  })
  expect_error(read_rubric_audit(root), "Audit manifest must be a regular file")
  expect_error(read_rubric_audit(manifest, root), "questions.jsonl must be a regular file")
  expect_error(read_rubric_audit(manifest, root, usage_only = TRUE),
               "questions.jsonl must be a regular file")

  mkfifo <- Sys.which("mkfifo")
  if (.Platform$OS.type != "windows" && nzchar(mkfifo)) {
    unlink(companion, recursive = TRUE)
    # Create the FIFO without opening it. The mock above prevents a blocking read.
    expect_identical(system2(mkfifo, shQuote(companion)), 0L)
    expect_error(read_rubric_audit(companion), "Audit manifest must be a regular file")
    expect_error(read_rubric_audit(manifest, root), "questions.jsonl must be a regular file")
  }
})

test_that("provenance requires snapshot fields even when companion bytes match", {
  batch_root <- withr::local_tempdir()
  batch <- jsonlite::read_json(copy_audit_fixture("batch", batch_root))
  decisions_root <- withr::local_tempdir()
  decisions <- jsonlite::read_json(copy_audit_fixture("decisions", decisions_root))
  path <- withr::local_tempfile(fileext = ".json")
  write_manifest <- function(x) {
    jsonlite::write_json(x, path, auto_unbox = TRUE, null = "null")
  }

  missing_cut <- batch
  missing_cut$cut <- NULL
  write_manifest(missing_cut)
  expect_error(read_rubric_audit(path, run_dir = batch_root), "Batch audit cut")
  renamed_cut <- batch
  names(renamed_cut)[names(renamed_cut) == "cut"] <- "cut_backup"
  write_manifest(renamed_cut)
  expect_error(read_rubric_audit(path, run_dir = batch_root), "Batch audit cut")
  missing_mark <- batch
  missing_mark$cut$result_high_water_mark <- NULL
  write_manifest(missing_mark)
  expect_error(read_rubric_audit(path, run_dir = batch_root), "Batch audit cut")

  batch$cut$result_high_water_mark <- 0L
  write_manifest(batch)
  expect_error(read_rubric_audit(path, run_dir = batch_root),
               "row count exceeds the result high-water mark")

  missing_totals <- decisions
  missing_totals$totals <- NULL
  write_manifest(missing_totals)
  expect_error(read_rubric_audit(path, run_dir = decisions_root), "Decisions audit totals")
  renamed_totals <- decisions
  names(renamed_totals)[names(renamed_totals) == "totals"] <- "totals_backup"
  write_manifest(renamed_totals)
  expect_error(read_rubric_audit(path, run_dir = decisions_root), "Decisions audit totals")
  missing_tokens <- decisions
  missing_tokens$totals$input_tokens <- NULL
  write_manifest(missing_tokens)
  expect_error(read_rubric_audit(path, run_dir = decisions_root), "Decisions audit totals")

  renamed_hash <- decisions
  names(renamed_hash)[names(renamed_hash) == "source_manifest_sha256"] <-
    "source_manifest_sha256_backup"
  write_manifest(renamed_hash)
  expect_error(read_rubric_audit(path, run_dir = decisions_root), "Decisions audit snapshot marks")

  decisions$usage_high_water_mark <- -1L
  write_manifest(decisions)
  expect_error(read_rubric_audit(path, run_dir = decisions_root), "Decisions audit snapshot marks")
})

test_that("audit companion metadata requires exact keys", {
  root <- withr::local_tempdir()
  manifest <- jsonlite::read_json(copy_audit_fixture("batch", root))
  path <- withr::local_tempfile(fileext = ".json")
  jobs_index <- which(vapply(manifest$files, `[[`, character(1), "name") == "jobs.jsonl")
  artifact <- manifest$files[[jobs_index]]$artifact
  names(artifact)[names(artifact) == "byte_length"] <- "byte_length_backup"
  manifest$files[[jobs_index]]$artifact <- artifact
  jsonlite::write_json(manifest, path, auto_unbox = TRUE, null = "null")
  expect_error(read_rubric_audit(path, run_dir = root), "jobs.jsonl.*byte length")
})
