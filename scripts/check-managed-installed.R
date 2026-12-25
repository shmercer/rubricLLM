# Invoked once per phase by JudgmentLLM's offline managed CI driver.
library(rubricLLM)
phase <- commandArgs(TRUE)[[1L]]
console <- normalizePath(Sys.getenv("MANAGED_R_CONSOLE"), mustWork = TRUE)
stopifnot(identical(normalizePath(getNamespaceInfo(asNamespace("rubricLLM"), "path")),
                    normalizePath(file.path(Sys.getenv("MANAGED_R_LIBRARY"), "rubricLLM"))))
options(rubricllm.backend = console)

check_installed_case <- function(file, name) {
  path <- system.file("tests", "testthat", file, package = "rubricLLM", mustWork = TRUE)
  result <- as.data.frame(testthat::test_file(path, package = "rubricLLM", desc = name,
                                           stop_on_failure = TRUE, stop_on_warning = TRUE))
  stopifnot(nrow(result) == 1L, identical(result$test, name), !result$skipped, result$passed > 0)
  cat("Verified installed test:", name, "(", result$passed, "assertions)\n")
}

make_rubric <- function() {
  rubric_spec("park", "Park proposals", list(
    rubric_trait("01", "Clarity", "Assess clarity.", c(low = 0, middle = 4)),
    rubric_trait("02", "Support", "Assess the reason.", c(low = 0, middle = 7))
  ))
}
samples <- c("Add a bench by the gate.", "Plant a maple.", "Leave room to walk.", "Paint the sign.")
batch_spec <- function(provider, policy = "off") {
  route <- switch(provider,
    anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
    gemini = c("models.generate_content", "gemini-3.5-flash-lite",
               "gemini.generate_content.response_json_schema"),
    openai = c("responses", "gpt-6-luna", "openai.responses.text.format"))
  inputs <- rubric_responses(data.frame(ID = c("001", "1", "003", "4"), text = samples))
  execution <- do.call(execution_spec, c(
    list(mode = "batch_native", grouping = "grouped", explanations = TRUE, cache_policy = policy),
    if (provider == "anthropic" && policy == "off") list(concurrency = 1L)
  ))
  scoring_spec(provider, route[[1L]], route[[2L]], inputs, make_rubric(),
    capture = "full", generation = generation_spec(max_output_tokens = 500L),
    execution = execution,
    prompt = prompt_spec(structured_output = "native", native_mechanism = route[[3L]],
      cache_breakpoints = if (policy == "explicit") list(list(after = "output_instructions"))))
}

preview_batch_case <- function(spec, provider, policy = "off") {
  preview <- preview_scoring(spec, item_id = "001", prepared = TRUE)$data
  stopifnot(identical(preview$availability, "exact"), length(preview$requests) == 1L)
  entry <- preview$requests[[1L]]
  schema <- switch(provider,
    anthropic = entry$body$output_config$format$schema,
    gemini = entry$body$generationConfig$responseJsonSchema,
    openai = entry$body$text$format$schema)
  stopifnot(identical(preview$provider, provider),
            identical(entry$body, jsonlite::parse_json(entry$payload_text)),
            identical(schema$type, "object"),
            identical(vapply(entry$tasks, `[[`, "", "trait_id"), c("01", "02")),
            grepl(samples[[1L]], entry$prompt_text, fixed = TRUE))
  if (provider == "openai") {
    stopifnot(identical(entry$body$prompt_cache_options, list(mode = "explicit")))
  }
  if (policy == "explicit") {
    prefix <- entry$cache$prefixes[[1L]]
    prefix_text <- rawToChar(charToRaw(enc2utf8(entry$prompt_text))[seq_len(prefix$prefix$byte_length)])
    stopifnot(identical(entry$cache$qualification, "offline_candidate"),
              identical(prefix$matching_requests, 4L),
              !any(vapply(samples, grepl, logical(1L), x = prefix_text, fixed = TRUE)))
  } else {
    stopifnot(is.null(entry$cache))
  }
  cat("Verified installed exact preview:", provider, policy, "\n")
}

prepare_batch_case <- function(provider, folder, policy = "off") {
  spec <- batch_spec(provider, policy)
  preview_batch_case(spec, provider, policy)
  run <- prepare_scoring_batch(spec, folder, max_job_requests = 2L)
  status <- scoring_status(folder)
  stopifnot(run$outcome == "prepared", identical(status$run_id, run$run_id),
            identical(status$data$source_manifest_sha256, run$batch$manifest_sha256),
            status$data$batch$accepted_jobs == 0L, status$data$batch$unresolved_operations == 0L,
            status$data$batch$jobs == 2L)
  cat("Verified installed local preparation:", provider, policy, "\n")
  run
}

assert_refused <- function(action, message) {
  error <- tryCatch(action(), error = identity)
  stopifnot(inherits(error, "rubricllm_scoring_batch_unsupported"),
            grepl(message, conditionMessage(error), fixed = TRUE))
}

reopen <- function(run, digest, folder) scoring_results(run, digest, destination = folder)
collect <- function(advance = FALSE) {
  collect_scoring_batch("batch-store", advance_waves = advance, wait_seconds = 12,
                        progress = FALSE, save_reference = TRUE)
}

switch(phase,
  setup = {
    options(rubricllm.backend = NULL)
    pins <- jsonlite::read_json(system.file("compatibility.json", package = "rubricLLM",
                                           mustWork = TRUE))
    setup <- check_setup(details = TRUE, quiet = TRUE)$build
    role <- if ("managed_study_backend_h" %in% setup$roles) {
      "managed_study_backend_h"
    } else if ("managed_study_backend_g3" %in% setup$roles) {
      "managed_study_backend_g3"
    } else if ("managed_study_backend_g2" %in% setup$roles) {
      "managed_study_backend_g2"
    } else {
      "managed_study_backend"
    }
    stopifnot(identical(rubricllm_backend(managed = TRUE)$executable, console),
              setup$status == "verified", role %in% setup$roles,
              identical(setup$package_payload_sha256, pins[[role]]$package_payload_sha256))
    cat("Verified managed backend payload", setup$package_payload_sha256, "\n")
    Sys.setenv(RUBRICLLM_BACKEND = console)
    stopifnot(identical(rubricllm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    print(sessionInfo())
    preview_batch_case(batch_spec("openai"), "openai")
    gemini <- prepare_batch_case("gemini", "gemini-store")
    if (role %in% c("managed_study_backend_h", "managed_study_backend_g3")) {
      pending <- retry_scoring_batch(gemini$store, inspect = TRUE)
      stopifnot(pending$dispatch_qualified, pending$eligible_explicit$physical_requests == 0L)
      err <- tryCatch(retry_scoring_batch(gemini$store, item_ids = "001"), error = identity)
      stopifnot(inherits(err, "rubricllm_backend_command_error"), err$category == "validation")
    } else {
      assert_refused(function() retry_scoring_batch(gemini$store, item_ids = "001"),
                     "Gemini Developer Batch production retry is not enabled")
    }
    check_installed_case("test-0113-prepared-membership.R",
                        "prepared scoring verifies complete physical grouping and native rubric schema")
    check_installed_case("test-0113-prepared-membership.R",
                        "prepared Decisions grouping applies numeric wire question limits")
  },
  interrupt = {
    utils::write.csv(data.frame(item_id = c("01", "002", "3"), text = samples[1:3]),
                     "input.csv", row.names = FALSE)
    spec <- scoring_spec("mock", "synthetic", "synthetic-decisions", "input.csv",
      make_rubric(), schema_version = 4L, execution = execution_spec("live", concurrency = 1L,
        request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
    fault <- tryCatch(score_responses(spec, "store", progress = FALSE), error = identity)
    if (!inherits(fault, "rubricllm_backend_protocol_error") || fault$exit_status != 77L) stop(fault)
    stopifnot(file.exists("interrupted"))
    run <- read_scoring_run("store")
    # Inspect and export from the undisturbed installed console.
    options(rubricllm.backend = Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE"))
    status <- scoring_status(run)
    stopifnot(identical(status$run_id, run$run_id), status$data$results == 2L,
              status$data$submission_certainty$accepted == 2L)
    digest <- publish_scoring_results(run, destination = "partial")
    part <- reopen(run, digest, "partial")
    stopifnot(nrow(part$results) == 2L, nrow(part$usage) >= 1L,
              all(part$results$attempt_id == readLines("admitted-attempt.txt", warn = FALSE)))
    saveRDS(list(run = run, digest = digest, results = part$results), "partial.rds")
  },
  continue = {
    prior <- readRDS("partial.rds")
    status <- resume_scoring(prior$run, progress = FALSE)
    stopifnot(identical(status$run_id, prior$run$run_id), status$run_status == "completed",
              status$data$attempts == 3L)
    digest <- publish_scoring_results(prior$run, save_reference = TRUE, destination = "settled")
    cut <- reopen(prior$run, digest, "settled")
    saved <- reopen(prior$run, prior$digest, "partial")
    expected_scores <- c("01" = 2, "02" = 3.5)
    expected_assessments <- as.vector(outer(c("01", "002", "3"), names(expected_scores), paste))
    stopifnot(identical(saved$results, prior$results), nrow(cut$results) == 6L,
              setequal(paste(cut$results$item_id, cut$results$trait_id), expected_assessments),
              all(cut$results$status == "complete"),
              all(cut$results$primary_score == expected_scores[cut$results$trait_id]),
              nrow(cut$usage) == 3L, !anyDuplicated(cut$usage$attempt_id),
              identical(prior$results, cut$results[cut$results$attempt_id %in% prior$results$attempt_id, ]),
              all(cut$results$attempt_id %in% cut$usage$attempt_id))
    saveRDS(list(digest = digest, results = cut$results, usage = cut$usage), "settled.rds")
    writeLines(as.character(nrow(cut$usage)), "physical-count.txt")
  },
  reopen = {
    prior <- readRDS("partial.rds")
    settled <- readRDS("settled.rds")
    stopifnot(file.rename("store", "inactive-store"))
    cut <- reopen(prior$run, settled$digest, "settled")
    stopifnot(identical(cut$results, settled$results), identical(cut$usage, settled$usage))
  },
  publication = {
    check_installed_case("test-2000-live-scoring.R",
                        "discovered managed scoring can recover its exact detached publication")
  },
  `batch-prepare` = {
    prepare_batch_case("anthropic", "batch-store")
    explicit <- lapply(c("openai", "anthropic"), function(provider) {
      prepare_batch_case(provider, paste0(provider, "-explicit-store"), "explicit")
    })
    saveRDS(explicit, "explicit-preparations.rds")
  },
  `batch-submit` = {
    run <- submit_scoring_batch("batch-store")
    stopifnot(run$batch$summary$accepted_jobs == 1L)
  },
  `batch-collect` = {
    partial <- collect()
    stopifnot(partial$status == "partial", partial$data$batch$accepted_jobs == 1L,
              is.null(attr(partial, "result_reference")))
    report <- scoring_batch_coverage("batch-store", attr(partial, "bundle_id"))
    stopifnot(report$overall$planned_scores == 8L, report$overall$admitted_scores == 4L)
  },
  `batch-advance` = {
    final <- collect(TRUE)
    stopifnot(final$status == "ok", final$data$batch$accepted_jobs == 2L,
              !is.null(attr(final, "result_reference")))
    saveRDS(attr(final, "bundle_id"), "batch-cut.rds")
  },
  `batch-reopen` = {
    reopened <- scoring_batch_coverage("batch-store", readRDS("batch-cut.rds"))
    results <- reopened$results
    usage <- reopened$usage
    keys <- paste(results$item_id, results$trait_id)
    expected <- as.vector(outer(c("001", "1", "003", "4"), c("01", "02"), paste))
    scores <- c("01" = 4, "02" = 7)
    stopifnot(reopened$overall$planned_scores == 8L, reopened$overall$admitted_scores == 8L,
              nrow(results) == 8L, setequal(keys, expected),
              all(results$primary_score == unname(scores[results$trait_id])),
              all(results$explanation == "A supporting phrase."),
              nrow(usage) == 4L, !anyNA(usage$observation_id), !anyDuplicated(usage$observation_id),
              !anyDuplicated(usage$attempt_id), setequal(usage$attempt_id, results$attempt_id),
              all(usage$input_tokens == 7), all(usage$output_tokens == 3))

    ordinary <- any(c("managed_study_backend_g2", "managed_study_backend_g3", "managed_study_backend_h") %in%
      check_setup(details = TRUE, quiet = TRUE)$build$roles)
    for (run in readRDS("explicit-preparations.rds")) {
      status <- scoring_status(run$store)
      stopifnot(identical(status$run_id, run$run_id), status$data$batch$jobs == 2L,
                identical(status$data$source_manifest_sha256, run$batch$manifest_sha256),
                status$data$batch$accepted_jobs == 0L, status$data$batch$unresolved_operations == 0L)
      if (ordinary) {
        stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")), !nzchar(Sys.getenv("ANTHROPIC_API_KEY")))
        stopifnot(inherits(tryCatch(submit_scoring_batch(run$store), error = identity), "error"))
        after <- scoring_status(run$store)
        stopifnot(after$data$batch$accepted_jobs == 0L, after$data$batch$unresolved_operations == 0L)
      } else {
        for (action in list(submit_scoring_batch, collect_scoring_batch, resume_scoring_batch,
                            retry_scoring_batch)) {
          assert_refused(function() action(run$store), "Provider operations require separate qualification")
        }
      }
    }
    cat("Verified fresh explicit-cache reopening and credential-free admission boundaries\n")
    check_installed_case("test-3004-batch-coverage.R",
                        "the Batch usage summary reports retained estimates and separate TTL write counts")
    check_installed_case("test-3007-batch-terminal-outcomes.R",
                        "terminal diagnostics are joined to original attempts at the verified cut")
  },
  stop("Unknown managed CI phase: ", phase)
)
cat("Verified rubricLLM", phase, "\n")
