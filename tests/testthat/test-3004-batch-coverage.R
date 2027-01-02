test_that("coverage joins reordered cut rows to the original plan by identity", {
  run <- list(model = "gpt-6-luna", batch = list(manifest_sha256 = strrep("c", 64L)))
  plan <- lapply(seq_len(4L), function(i) {
    essay <- if (i < 3L) "001" else "002"
    list(task_id = paste0("task", i), item_id = essay,
         trait_id = c("02", "01")[[1L + (i - 1L) %% 2L]],
         request_uid = paste0("request", essay), shard_id = "shard",
         member_key = strrep(substr(essay, 3L, 3L), 64L), score_requested = TRUE,
         explanation_requested = i != 3L)
  })
  usage <- data.frame(member_key = vapply(plan[c(1L, 3L)], `[[`, "", "member_key"),
                      request_uid = c("request001", "request002"), shard_id = "shard",
                      attempt_id = c("attempt1", "attempt2"), parent_receipt_sha256 = NA_character_)
  results <- data.frame(task_id = c("task4", "task2", "task3"), item_id = c("002", "001", "002"),
                        trait_id = c("01", "01", "02"), request_uid = usage$request_uid[c(2, 1, 2)],
                        attempt_id = usage$attempt_id[c(2, 1, 2)], status = c("invalid", "complete", "complete"),
                        primary_score = c(NA, 0, 7), explanation = c("Audit text", " \t", "Unrequested"),
                        manifest_sha256 = run$batch$manifest_sha256)
  audit <- list(results = results)
  rows <- rubric_batch_assessments(plan, audit, usage, run)
  expect_identical(rows$result_status, c(NA, "complete", "complete", "invalid"))
  expect_identical(rows$score_admitted, c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(rows$primary_score, c(NA, 0, 7, NA))
  expect_false(any(rows$explanation_available))
  essays <- rubric_batch_counts_by(rows, "item_id")
  expect_identical(essays$item_id, c("001", "002"))
  expect_identical(essays$requested_explanations, c(2L, 1L))
  expect_identical(essays$missing_explanations, c(2L, 1L))
  expect_identical(essays$results_absent, c(1L, 0L))

  audit$results <- results[c(1L, 2L, 2L), ]
  expect_error(rubric_batch_assessments(plan, audit, usage, run),
               class = "rubricllm_backend_protocol_error")
  audit$results <- results
  audit$results$request_uid[[1L]] <- usage$request_uid[[1L]]
  expect_error(rubric_batch_assessments(plan, audit, usage, run),
               class = "rubricllm_backend_protocol_error")

  original_failure <- results[2L, ]
  original_failure$status <- "errored"
  original_failure$primary_score <- NA_real_
  retry <- results[2L, ]
  retry$attempt_id <- "retry1"
  retry$explanation <- "Verified explanation"
  audit$results <- rbind(retry, results[3L, ], original_failure, results[1L, ])
  attempts <- rbind(usage, transform(usage[1L, ], attempt_id = "retry1",
                                    member_key = strrep("3", 64L),
                                    parent_receipt_sha256 = strrep("a", 64L)))
  combined <- rubric_batch_assessments(plan, audit, attempts, run, include_retries = TRUE)
  expect_identical(combined$result_status, rows$result_status)
  expect_identical(combined$primary_score, rows$primary_score)
  expect_identical(combined$explanation_available, c(FALSE, TRUE, FALSE, FALSE))
  expect_error(rubric_batch_assessments(plan, audit, attempts, run),
               class = "rubricllm_backend_protocol_error")
  audit$results <- rbind(audit$results, results[2L, ])
  expect_error(rubric_batch_assessments(plan, audit, attempts, run, include_retries = TRUE),
               class = "rubricllm_backend_protocol_error")
})

test_that("the Batch usage summary preserves reported zero and partial coverage", {
  usage <- as.data.frame(stats::setNames(rep(list(c(0, NA_real_)), length(batch_usage_counters)),
                                        batch_usage_counters))
  usage$observation_id <- c("obs1", "obs2")
  usage$member_state <- c("response", "response")
  usage$reported_cost_amount <- c("0.00", NA)
  usage$reported_cost_currency <- c("USD", NA)
  usage$reported_cost_source <- c("provider", NA)
  audit <- list(manifest = list(), results = rubric_result_frame(list()))
  overview <- batch_audit_summary(audit, usage, known_tokens = TRUE)
  expect_identical(overview$tokens$known_total, rep(0, length(batch_usage_counters)))
  expect_true(all(is.na(overview$tokens$total)))
  expect_true(all(overview$tokens$n_attempts_reporting == 1))
  expect_identical(overview$reported_charges$reported_cost_amount, "0.00")
  expect_equal(overview$n_observed_attempts_without_reported_charge, 1)
  expect_true(is.na(overview$estimated_cost))
  expect_identical(overview$tokens[names(batch_audit_summary(audit, usage)$tokens)],
                   batch_audit_summary(audit, usage)$tokens)
})

test_that("the Batch usage summary reports retained estimates and separate TTL write counts", {
  usage <- as.data.frame(stats::setNames(rep(list(rep(NA_real_, 4L)), length(batch_usage_counters)),
                                        batch_usage_counters))
  usage$observation_id <- c("obs1", "obs2", "obs3", NA)
  usage$member_state <- c("response", "response", "response", "pending")
  usage$cache_write_tokens <- c(10, 5, 0, NA)
  usage$cache_write_5m_tokens <- c(3, NA, 0, NA)
  usage$cache_write_1h_tokens <- c(7, NA, NA, NA)
  usage$reported_cost_amount <- c("0.23", NA, NA, NA)
  usage$reported_cost_currency <- c("USD", NA, NA, NA)
  usage$reported_cost_source <- c("provider", NA, NA, NA)
  usage$estimated_cost_amount <- c("0.000100", "0.000100", NA, NA)
  usage$estimated_cost_currency <- c("USD", "USD", NA, NA)
  usage$estimated_cost_source <- c("reviewed rates", "reviewed rates", NA, NA)
  usage$estimated_cost_pricing_date <- c("2026-12-20", "2026-12-20", NA, NA)
  audit <- list(manifest = list(run_id = "test", bundle_id = "cut"),
                results = rubric_result_frame(list()))
  overview <- batch_audit_summary(audit, usage, known_tokens = TRUE)
  tokens <- overview$tokens[match(c("cache_write_tokens", "cache_write_5m_tokens",
                                   "cache_write_1h_tokens"), overview$tokens$counter), ]
  expect_identical(tokens$n_attempts_reporting, c(3, 2, 1))
  expect_identical(tokens$known_total, c(15, 3, 7))
  expect_true(all(is.na(tokens$total)))
  expect_identical(overview$reported_charges$reported_cost_amount, "0.23")
  expect_identical(overview$estimated_cost$estimated_cost_amount, "0.000100")
  expect_identical(overview$estimated_cost$estimated_cost_currency, "USD")
  expect_identical(overview$estimated_cost$estimated_cost_source, "reviewed rates")
  expect_identical(overview$estimated_cost$estimated_cost_pricing_date, "2026-12-20")
  expect_identical(overview$estimated_cost$n_attempts, 2L)
  expect_equal(overview$n_attempts_reporting_estimated_cost, 2)
  expect_equal(overview$n_observed_attempts_without_estimated_cost, 1)
  output <- paste(capture.output(print(overview)), collapse = "\n")
  expect_match(output, "Retained cost estimates", fixed = TRUE)
  expect_match(output, "0.000100", fixed = TRUE)
  expect_match(output, "1 observed attempts without an estimate", fixed = TRUE)
})

test_that("named Batch coverage verifies short and long retained audit paths", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  bundle_id <- strrep("b", 64L)
  manifest <- list(bundle_id = bundle_id, run_id = strrep("c", 64L), schema_version = 3L)
  run <- list(mode = "batch_native", provider = "anthropic", endpoint = "messages",
              model = "claude-haiku-5-5", run_id = manifest$run_id)
  verified_digest <- digest::digest(charToRaw(rubric_encode_json(manifest)),
                                    algo = "sha256", serialize = FALSE)
  resolve <- windows_retained_real_path
  resolved_paths <- character()
  schedule_calls <- 0L

  # Use the real filesystem and audit reader. Stand in for the installed
  # backend's binding of the named manifest to its registered digest.
  testthat::local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    scoring_run_backend = function(...) list(),
    check_study_batch_backend = function(...) list(),
    windows_retained_real_path = function(path) {
      resolved_paths <<- c(resolved_paths, path)
      resolve(path)
    },
    batch_call = function(command, run, backend, args) {
      schedule_calls <<- schedule_calls + 1L
      arg <- function(flag) args[[match(flag, args) + 1L]]
      expect_identical(command, "rubric-schedule")
      expect_identical(arg("--source-manifest-sha256"), run$batch$manifest_sha256)
      expect_identical(arg("--bundle-id"), bundle_id)
      if (!identical(arg("--audit-manifest-sha256"), verified_digest)) {
        return(structure(
          list(status = "error", command = "batch rubric-schedule",
               error = list(category = "validation", message = "Audit digest differs."),
               data = list()), exit_status = 1L
        ))
      }
      stop(errorCondition("Verified schedule request", class = "fixture_verified_schedule"))
    },
    .package = "rubricLLM"
  )

  audit_suffix <- file.path("batch", "audits", paste0(bundle_id, ".json"))
  padding <- max(1L, 275L - nchar(file.path(root, audit_suffix), type = "bytes") - 1L)
  stores <- file.path(root, c("short", strrep("x", padding)))
  paths <- file.path(stores, audit_suffix)
  expect_lt(nchar(paths[[1L]], type = "bytes"), 260L)
  expect_gte(nchar(paths[[2L]], type = "bytes"), 275L)
  withr::defer({
    for (path in paths) {
      native <- windows_retained_path(path)
      if (file.exists(native)) file.remove(native)
    }
  })

  for (index in seq_along(stores)) {
    run$store <- stores[[index]]
    run$batch <- list(study_jobs = list("first", "second"),
                      manifest = file.path(run$store, "manifest.json"),
                      manifest_sha256 = strrep("d", 64L))
    path <- paths[[index]]
    native <- windows_retained_path(path)
    if (.Platform$OS.type == "windows" && index == 2L) expect_false(identical(native, path))
    expect_true(dir.create(dirname(path), recursive = TRUE))
    write_manifest <- function(value) writeBin(charToRaw(rubric_encode_json(value)), native)
    write_manifest(manifest)

    resolved_paths <- character()
    expect_error(scoring_batch_coverage(run, bundle_id), class = "fixture_verified_schedule")
    expect_identical(head(resolved_paths, 1L), path)

    schedule_calls <- 0L
    expect_error(scoring_batch_coverage(run, strrep("a", 64L)),
                 class = "rubricllm_result_reference_error")
    write_manifest(utils::modifyList(manifest, list(bundle_id = strrep("a", 64L))))
    expect_error(scoring_batch_coverage(run, bundle_id), class = "rubricllm_backend_protocol_error")
    expect_identical(schedule_calls, 0L)

    write_manifest(c(manifest, list(extra = TRUE)))
    error <- expect_error(scoring_batch_coverage(run, bundle_id),
                          class = "rubricllm_backend_command_error")
    expect_identical(error$category, "validation")
    expect_identical(schedule_calls, 1L)
  }
})

test_that("historical Haiku coverage fails before opening a backend", {
  run <- list(mode = "batch_native", provider = "anthropic", endpoint = "messages",
              model = "claude-haiku-5-5", batch = list(create_receipt = list()))
  historical <- TRUE
  testthat::local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    check_anthropic_batch_scope = function(run, allow_audit_only) historical,
    scoring_run_backend = function(...) stop("Unexpected backend command"),
    .package = "rubricLLM"
  )
  expect_error(scoring_batch_coverage(run), "create binding",
               class = "rubricllm_scoring_batch_unsupported")
  historical <- FALSE
  expect_error(scoring_batch_coverage(run), "create binding",
               class = "rubricllm_scoring_batch_unsupported")
})

test_that("only Responses coverage accepts the earlier schedule console", {
  run <- list(mode = "batch_native", provider = "openai", endpoint = "responses",
              model = "gpt-6-luna")
  backend <- list(version = "0.1.0a3")
  pin <- read_backend_pin("openai_rubric_batch_schedule_backend")
  testthat::local_mocked_bindings(
    probe_backend_identity = function(backend, deadline = NULL) {
      identity <- list(installed_identity_version = 1L, package_version = pin$version,
                       package_payload_sha256 = pin$package_payload_sha256,
                       named_batch_audit_verification =
                         list(schema_version = 1L, audit_schema_versions = list(2L, 3L)))
      response <- list(schema_version = 1L, command = "installed-identity", status = "ok",
                       run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
                       data = identity, error = NULL)
      list(status = 0L, stdout = rubric_encode_json(response))
    },
    .package = "rubricLLM"
  )
  expect_no_error(check_named_batch_audit_backend(
    backend, batch_audit_schema(run), run, rubric_batch_schedule_backend_roles(run)
  ))
  run$batch <- list(original_shards = list("first", "second"))
  expect_error(check_named_batch_audit_backend(
    backend, batch_audit_schema(run), run, rubric_batch_schedule_backend_roles(run)
  ), "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
  run$batch <- NULL
  run$provider <- "anthropic"
  run$endpoint <- "messages"
  run$model <- "claude-sonnet-5-5"
  expect_error(check_named_batch_audit_backend(
    backend, batch_audit_schema(run), run, rubric_batch_schedule_backend_roles(run)
  ), "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
})

test_that("Anthropic wave coverage binds its backend role to the verified input seal", {
  run <- list(mode = "batch_native", provider = "anthropic", endpoint = "messages",
              model = "claude-haiku-5-5", run_id = strrep("c", 64L),
              store = normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE))
  run$batch <- list(original_shards = list("first", "second"),
                    manifest = file.path(run$store, "manifest.json"))
  manifest <- list(schema_version = 14L, run_id = run$run_id, task_kind = "rubric",
                   capture = "full", execution = list(mode = run$mode, cache_policy = "off"),
                   generation = run[c("provider", "endpoint", "model")],
                   batch_context = run[c("endpoint", "model")],
                   batch_shard_count = 2L, batch_member_count = 4L,
                   ordinary_partition = list(max_requests = 512L, max_input_bytes = 4194304L,
                                             max_result_source_bytes = 33554432L))
  seal <- function() {
    bytes <- charToRaw(rubric_encode_json(manifest))
    writeBin(bytes, run$batch$manifest)
    digest::digest(bytes, algo = "sha256", serialize = FALSE)
  }
  run$batch$manifest_sha256 <- seal()

  pin <- NULL
  dispatches <- character()
  testthat::local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    scoring_run_backend = function(...) {
      dispatches <<- c(dispatches, "discover")
      list(version = pin$version)
    },
    probe_backend_identity = function(backend, deadline = NULL) {
      dispatches <<- c(dispatches, "identity")
      info <- list(installed_identity_version = 1L, package_version = pin$version,
                   package_payload_sha256 = pin$package_payload_sha256,
                   named_batch_audit_verification =
                     list(schema_version = 1L, audit_schema_versions = list(3L)))
      response <- list(schema_version = 1L, command = "installed-identity", status = "ok",
                       run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
                       data = info, error = NULL)
      list(status = 0L, stdout = rubric_encode_json(response))
    },
    verified_rubric_batch_schedule = function(...) stop("Unexpected rubric schedule dispatch"),
    .package = "rubricLLM"
  )
  old_roles <- c("anthropic_wave_rubric_schedule_backend", anthropic_retry_wait_role)
  expect_identical(rubric_batch_schedule_backend_roles(run), old_roles)
  expect_identical(rubric_batch_schedule_backend_roles(run, include_retries = TRUE), old_roles)
  expect_error(scoring_batch_coverage(run, include_retries = TRUE),
               "published combined Anthropic Batch bundle_id",
               class = "rubricllm_result_reference_error")

  bundle_id <- strrep("b", 64L)
  pin <- read_backend_pin(anthropic_large_input_retry_role)
  expect_error(anthropic_retry_backend(run, NULL), "package payload fingerprint",
               class = "rubricllm_scoring_batch_unsupported")
  expect_error(scoring_batch_coverage(run, bundle_id, include_retries = TRUE),
               "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
  dispatches <- character()
  manifest$ordinary_partition$max_input_bytes <- 33554432L
  changed_digest <- seal()
  expect_error(scoring_batch_coverage(run, bundle_id), class = "rubricllm_backend_protocol_error")
  run$batch$manifest_sha256 <- changed_digest
  expect_identical(rubric_batch_schedule_backend_roles(run),
                   c(anthropic_large_input_wave_role, anthropic_large_input_retry_wait_role))
  expect_identical(rubric_batch_schedule_backend_roles(run, include_retries = TRUE),
                   c(anthropic_large_input_retry_role, anthropic_large_input_retry_wait_role))
  expect_error(scoring_batch_coverage(run, include_retries = TRUE),
               "published combined Anthropic Batch bundle_id", class = "rubricllm_result_reference_error")
  expect_length(dispatches, 0L)
  expect_error(anthropic_retry_backend(run, NULL, waiting = TRUE),
               anthropic_large_input_retry_wait_role, class = "rubricllm_scoring_batch_unsupported")
  expect_identical(dispatches, c("discover", "identity"))

  for (role in old_roles) {
    pin <- read_backend_pin(role)
    dispatches <- character()
    expect_error(scoring_batch_coverage(run, bundle_id), "package payload fingerprint",
                 class = "rubricllm_scoring_batch_unsupported")
    expect_identical(dispatches, c("discover", "identity"))
  }
  for (role in c("anthropic_retry_wait_backend", "anthropic_partitioned_retry_backend")) {
    pin <- read_backend_pin(role)
    dispatches <- character()
    expect_error(anthropic_retry_backend(run, NULL), "package payload fingerprint",
                 class = "rubricllm_scoring_batch_unsupported")
    expect_error(scoring_batch_coverage(run, bundle_id, include_retries = TRUE),
                 "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
    expect_identical(dispatches, rep(c("discover", "identity"), 2L))
  }
})

test_that("the exact schedule build is accepted for the direct lifecycle", {
  pin <- read_backend_pin("rubric_batch_schedule_backend")
  backend <- list(version = pin$version)
  run <- list()
  payload <- pin$package_payload_sha256
  testthat::local_mocked_bindings(
    probe_backend_identity = function(backend, deadline = NULL) {
      response <- list(schema_version = 1L, command = "installed-identity", status = "ok",
                       run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
                       data = list(installed_identity_version = 1L, package_version = pin$version,
                         package_payload_sha256 = payload,
                         named_batch_audit_verification = list(schema_version = 1L,
                                                               audit_schema_versions = list(2L, 3L))),
                       error = NULL)
      list(status = 0L, stdout = rubric_encode_json(response))
    }, .package = "rubricLLM"
  )
  for (role in c("ordinary_anthropic_batch_backend", "ordinary_openai_batch_backend",
                 "settled_direct_batch_backend")) {
    expect_no_error(check_named_batch_audit_backend(backend, 3L, run, role))
  }
  payload <- strrep("a", 64L)
  expect_error(check_named_batch_audit_backend(backend, 3L, run, "ordinary_anthropic_batch_backend"),
               "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
})

test_that("Gemini coverage selects only the verified schedule console", {
  run <- list(mode = "batch_native", provider = "gemini", endpoint = "models.generate_content",
              model = "gemini-3.8-flash")
  backend <- list(version = "0.1.0a3")
  pin <- read_backend_pin("gemini_rubric_batch_schedule_backend")
  payload <- pin$package_payload_sha256
  testthat::local_mocked_bindings(
    probe_backend_identity = function(backend, deadline = NULL) {
      response <- list(schema_version = 1L, command = "installed-identity", status = "ok",
                       run_id = NULL, run_status = NULL, artifacts = structure(list(), names = character()),
                       data = list(installed_identity_version = 1L, package_version = pin$version,
                         package_payload_sha256 = payload,
                         named_batch_audit_verification = list(schema_version = 1L,
                                                               audit_schema_versions = list(4L))),
                       error = NULL)
      list(status = 0L, stdout = rubric_encode_json(response))
    }, .package = "rubricLLM"
  )
  expect_no_error(check_named_batch_audit_backend(
    backend, batch_audit_schema(run), run, rubric_batch_schedule_backend_roles(run)
  ))
  payload <- read_backend_pin("gemini_batch_stream_backend")$package_payload_sha256
  expect_error(check_named_batch_audit_backend(
    backend, batch_audit_schema(run), run, rubric_batch_schedule_backend_roles(run)
  ), "package payload fingerprint", class = "rubricllm_scoring_batch_unsupported")
})

test_that("Gemini V16 and V18 reject fabricated saved references before opening a backend", {
  # The saved-handle mock bypasses the canonical store path from read_scoring_run().
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  manifest <- file.path(store, "manifest.json")
  run <- list(store = store, run_id = "001", mode = "batch_native", provider = "gemini",
              endpoint = "models.generate_content", model = "gemini-3.8-flash")
  testthat::local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    scoring_run_backend = function(...) stop("Unexpected backend command"),
    .package = "rubricLLM"
  )
  for (version in c(16L, 18L)) {
    writeLines(rubric_encode_json(list(schema_version = version)), manifest)
    seal <- digest::digest(manifest, algo = "sha256", file = TRUE)
    run$batch <- list(manifest = manifest, manifest_sha256 = seal, accepted_jobs = list(list()))
    forged <- list(schema_version = 1L, run_id = run$run_id, provider = run$provider,
                   model = run$model, source_manifest_sha256 = seal,
                   store_sha256 = strrep("a", 64L), create_proof_sha256 = strrep("b", 64L),
                   bundle_id = strrep("c", 64L), audit_manifest_sha256 = strrep("d", 64L))
    writeLines(rubric_encode_json(forged), batch_result_reference_path(run))
    expect_error(scoring_batch_coverage(run), "Supply the published audit bundle_id",
                 class = "rubricllm_result_reference_error")
  }
})
