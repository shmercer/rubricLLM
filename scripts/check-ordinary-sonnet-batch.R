# Run each phase in a fresh R session with the installed package.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))
source(file.path(dirname(script), "check-settled-batch.R"))
args <- commandArgs(trailingOnly = TRUE)
backend <- rubricllm_backend(args[[1L]])
study <- args[[2L]]
root <- args[[3L]]
phase <- args[[4L]]
legacy <- args[[5L]]
settled <- phase == "collect" && identical(args[6L], "settled")
store <- file.path(root, "store")
case <- basename(root)
haiku <- identical(case, "haiku")
grouped <- case %in% c("grouped", "haiku")
fixture <- read_study_rubric(study)
traits <- if (grouped) fixture$traits else "introductory_sentence"
item <- "essay_demo_001"
model <- if (haiku) "claude-haiku-5-5" else "claude-sonnet-5-5"
mechanism <- "anthropic.messages.output_config.format"
explanations <- paste0("Synthetic explanation for ", traits, ".")
stopifnot(Sys.getenv("ANTHROPIC_API_KEY") == "")
options(rubricllm.backend = backend$executable)

if (phase == "settled-audit") {
  check_saved_batch_reference(root, store, args[[6L]], rows = length(traits), input = 7, output = 3)
  if (length(args) >= 7L && identical(args[[7L]], "coverage")) {
    run <- read_scoring_run(store)
    saved <- jsonlite::read_json(batch_fixture_reference(store))
    coverage <- scoring_batch_coverage(store)
    named <- scoring_batch_coverage(store, readLines(file.path(root, "partial-cut.txt")))
    stopifnot(coverage$cut$selection == "saved_settled", named$cut$selection == "named",
              identical(coverage$cut$run_id, run$run_id),
              identical(coverage$cut$bundle_id, saved$bundle_id),
              identical(coverage$cut$source_manifest_sha256, run$batch$manifest_sha256),
              coverage$overall$planned_scores == length(traits),
              coverage$overall$admitted_scores == length(traits),
              coverage$overall$requested_explanations == length(traits),
              coverage$overall$available_explanations == length(traits),
              nrow(coverage$usage) == 1L, coverage$usage$input_tokens == 7,
              coverage$usage$output_tokens == 3, is.na(coverage$usage$total_tokens),
              identical(named$cut$run_id, run$run_id),
              identical(named$cut$bundle_id, readLines(file.path(root, "partial-cut.txt"))),
              identical(named$cut$source_manifest_sha256, run$batch$manifest_sha256),
              named$overall$planned_scores == length(traits))
    cat(model, "fresh R reopened coverage from saved and named cuts.\n")
  }
  quit(save = "no")
}

fails_as <- function(expr, class) {
  failure <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(failure, class))
  invisible(failure)
}

publish <- function(run) {
  reply <- processx::run(backend$executable, c("results", "provenance", "--run", run$run_id,
    "--store", run$store, "--json"), timeout = 30000)
  payload <- jsonlite::parse_json(reply$stdout)
  stopifnot(identical(payload$status, "ok"), identical(payload$run_id, run$run_id))
  payload$data$manifest$bundle_id
}

manifest_hash <- file.path(root, "manifest.sha256")
prepared_bundle <- file.path(root, "prepared-bundle.txt")
if (phase %in% c("prepare", "prepare-audit")) {
  if (haiku && phase == "prepare") {
    source(file.path(dirname(script), "check-haiku-direct-preflight.R"))
    check_haiku_direct_preflight(fixture, root, model, mechanism, publish)
  }
  rubric <- fixture$rubric
  if (!grouped) {
    rubric <- rubric_spec(rubric$rubric_id, rubric$name, rubric$traits[fixture$traits %in% traits],
                          rubric$description)
  }
  template <- file.path(fixture$sources, "prompts",
                       if (grouped) "all_12_score_explanation.txt" else "one_trait_score_only.txt")
  if (grouped) {
    lines <- readLines(template, encoding = "UTF-8")
    slot <- which(lines == "{{ rubric }}")
    stopifnot(length(slot) == 1L)
    template <- file.path(root, "grouped-template.txt")
    writeLines(append(lines, c("", "{{ exemplars }}"), after = slot), template, useBytes = TRUE)
  }
  ids <- c("synthetic-anchor-a", "synthetic-anchor-b")
  texts <- c("Reference A. The internet helps me plan trips.",
             "Reference B. Travel can teach us about a place.")
  rationale <- setNames("The reference gives a position supported by an example.", traits[[1L]])
  scores <- lapply(c("1", "2"), function(label) as.list(setNames(rep(label, length(traits)), traits)))
  exemplars <- if (grouped) rubric_exemplars(list(
    rubric_exemplar(ids[[1L]], texts[[1L]], unlist(scores[[1L]]), rationale),
    rubric_exemplar(ids[[2L]], texts[[2L]], unlist(scores[[2L]]))
  ), rubric) else list()
  spec <- function(output = "native", cap = if (grouped) 8192L else 2048L) {
    scoring_spec("anthropic", "messages", model,
      file.path(fixture$sources, "responses_demo.csv"), rubric, capture = "full",
      exemplars = exemplars,
      prompt = prompt_spec(file = template, structured_output = output, native_mechanism = mechanism,
        output_order = if (grouped) "explanations_first" else "together"),
      execution = execution_spec("batch_native", grouping = if (grouped) "grouped" else "independent",
        explanations = grouped, cache_policy = "off"),
      generation = if (grouped) generation_spec(max_output_tokens = cap, effort = "high", mode = "adaptive")
        else generation_spec(max_output_tokens = cap))
  }
  if (case == "independent") {
    over_cap <- prepare_scoring_batch(spec(cap = 8193L), file.path(root, "over-cap"))
    fails_as(submit_scoring_batch(over_cap), "rubricllm_scoring_batch_unsupported")
    stopifnot(identical(read_scoring_run(over_cap$store)$outcome, "prepared"))
    text <- prepare_scoring_batch(spec(output = "text"), file.path(root, "text"))
    fails_as(submit_scoring_batch(text, api_key = "synthetic-anthropic-carrier-alpha-key"),
             "rubricllm_scoring_batch_unsupported")
  }
  if (haiku) {
    over_cap <- prepare_scoring_batch(spec(cap = 8193L), file.path(root, "over-cap"))
    fails_as(submit_scoring_batch(over_cap, api_key = 1L), "rubricllm_scoring_batch_unsupported")
    stopifnot(identical(read_scoring_run(over_cap$store)$outcome, "prepared"))
  }

  view <- preview_scoring(spec(), item, traits[[1L]])$data
  run <- prepare_scoring_batch(spec(), store)
  snapshot <- scoring_status(store)$data$batch
  stopifnot(identical(run$outcome, "prepared"), snapshot$jobs == 1L, snapshot$accepted_jobs == 0L)
  fails_as(collect_scoring_batch(store, progress = FALSE), "rubricllm_run_identity_error")
  bundle_id <- publish(run)
  audit <- scoring_batch_provenance(store, bundle_id)
  stopifnot(audit$manifest$cut$operation_count == 0L, nrow(audit$results) == 0L)
  member <- audit$members[[1L]]$preparation
  dir <- dirname(run$batch$manifest)
  payload <- study_artifact_bytes(dir, member$payload)
  shard <- study_artifact_bytes(dir, audit$jobs[[1L]]$preparation$input)
  body <- jsonlite::parse_json(rawToChar(payload))
  order <- if (grouped) c("explanations", "scores") else "scores"
  native <- body$output_config$format
  stopifnot(length(audit$members) == 1L,
    identical(study_text_bytes(view$text), study_artifact_bytes(dir, member$prompt)),
    identical(body$messages[[1L]]$content, view$text),
    identical(view$output_commitment$selection$mechanism, mechanism),
    identical(native, jsonlite::parse_json(
      view$output_commitment$projection$format_fragment_text)$output_config$format),
    identical(names(native$schema$properties), order), identical(unlist(native$schema$required), order),
    identical(body$model, model), identical(body$service_tier, "standard_only"),
    identical(shard, study_text_bytes(paste0('{"requests":[{"custom_id":"', member$member_key,
      '","params":', rawToChar(payload), '}]}'))),
    identical(vapply(native$schema$properties$scores$items$anyOf,
                     function(x) x$properties$trait_id$enum[[1L]], ""), traits))
  if (grouped) {
    lines <- strsplit(view$text, "\n", fixed = TRUE)[[1L]]
    anchors <- match(paste0("Exemplar ", ids, " (reference data):"), lines)
    stopifnot(identical(view$exemplar_ids, as.list(ids)), !anyNA(anchors), diff(anchors) > 0L,
      identical(lines[anchors + 1L], texts),
      identical(lapply(substring(lines[anchors + 2L], 9L), jsonlite::parse_json), scores),
      identical(jsonlite::parse_json(substring(lines[anchors[[1L]] + 3L], 13L)), as.list(rationale)),
      grepl('Include "explanations" before "scores".', view$text, fixed = TRUE),
      identical(body$thinking, list(type = "adaptive")), identical(body$output_config$effort, "high"),
      identical(body$max_tokens, 8192L))
  } else {
    gold <- read_study_input_fixture(study)$goldens
    original <- Filter(function(row) identical(row$model, model) &&
      identical(row$scenario, "independent_scores") && row$tier == "standard_only" &&
      grepl('Trait ID: `introductory_sentence`', row$files[["00.prompt.txt"]], fixed = TRUE), gold)
    stopifnot(length(original) == 1L,
      identical(payload, study_text_bytes(original[[1L]]$files[["00.payload.json"]])),
      identical(body$max_tokens, 2048L), !("thinking" %in% names(body)),
      !("effort" %in% names(body$output_config)))
  }
  assessment <- c(if (grouped) list(explanations = unname(Map(function(trait, text) {
    list(trait_id = trait, text = text)
  }, traits, explanations))),
    list(scores = lapply(traits, function(trait) list(trait_id = trait, category_label = "2"))))
  jsonlite::write_json(assessment, file.path(root, "assessment.json"), auto_unbox = TRUE)
  writeBin(shard, file.path(root, "sealed-request.json"))
  writeLines(run$batch$manifest_sha256, manifest_hash)
  writeLines(bundle_id, prepared_bundle)
  quit(save = "no")
}

run <- read_scoring_run(store)
stopifnot(identical(digest::digest(run$batch$manifest, algo = "sha256", file = TRUE),
                    readLines(manifest_hash)))
if (phase == "audit-binding") {
  stopifnot(Sys.getenv("OPENAI_API_KEY") == "", length(run$batch$accepted_jobs) == 1L)
  bundle_id <- readLines(file.path(root, "accepted-bundle.txt"))
  readers <- list(scoring_batch_provenance, scoring_batch_usage)
  reject_cut <- function() {
    for (reader in readers) fails_as(reader(store, bundle_id), "rubricllm_backend_protocol_error")
  }
  check_audit_binding <- function() {
    path <- file.path(store, "run-handle.json")
    saved <- readBin(path, "raw", n = file.size(path))
    on.exit(writeBin(saved, path), add = TRUE)
    if (haiku) {
      # Simulate an accepted cut from a CLI submission while R still has
      # only the original preparation receipt in this synthetic store.
      prepared <- file.path(store, ".batch-preparation.json")
      claim <- file.path(store, ".batch-submit-attempted")
      hidden <- file.path(root, "saved-submit-claim")
      stopifnot(file.rename(claim, hidden))
      on.exit(stopifnot(file.rename(hidden, claim)), add = TRUE)
      writeBin(readBin(prepared, "raw", n = file.size(prepared)), path)
      stopifnot(identical(read_scoring_run(store)$batch$accepted_jobs, list()))
      unbound_cut <- readLines(prepared_bundle)
      stopifnot(identical(scoring_batch_provenance(store, unbound_cut)$verification, "verified"),
                identical(scoring_batch_usage(store, unbound_cut)$member_state, "no_accepted_job"))
      reject_cut()
      cat("Haiku: zero-job cut readable and accepted cut rejected by both unbound readers.\n")
    }
    writeBin(saved, path)
    stopifnot(identical(scoring_batch_provenance(store, bundle_id)$verification, "verified"),
              identical(scoring_batch_usage(store, bundle_id)$member_state, "pending"))
    recorded <- jsonlite::read_json(path)
    receipt <- shard <- recorded
    receipt$batch$create_receipt$expires_at <- "2030-01-03T00:00:00Z"
    shard$batch$accepted_jobs[[1L]]$shard_id <- "changed-shard"
    for (changed in list(receipt, shard)) {
      jsonlite::write_json(changed, path, auto_unbox = TRUE, null = "null")
      reject_cut()
    }
    if (haiku) {
      proof <- historical <- recorded
      proof$batch$create_proof_sha256 <- strrep("0", 64L)
      jsonlite::write_json(proof, path, auto_unbox = TRUE, null = "null")
      for (reader in readers) fails_as(reader(store, bundle_id), "rubricllm_run_identity_error")
      historical$batch$create_proof_sha256 <- NULL
      historical$batch$accepted_bundle_id <- bundle_id
      jsonlite::write_json(historical, path, auto_unbox = TRUE, null = "null")
      reject_cut()
      writeBin(saved, path)
      manifest <- run$batch$manifest
      sealed <- readBin(manifest, "raw", n = file.size(manifest))
      on.exit(writeBin(sealed, manifest), add = TRUE)
      writeBin(c(sealed, charToRaw(" ")), manifest)
      reject_cut()
    }
  }
  check_audit_binding()
  stopifnot(identical(read_scoring_run(store), run))
  cat(model, "opened the bound audit and usage and rejected altered identity without credentials.\n")
  quit(save = "no")
}
if (phase %in% c("pending-wait", "interrupt-wait")) {
  before <- scoring_status(run)
  stopifnot(length(run$batch$accepted_jobs) == 1L, before$data$batch$accepted_jobs == 1L,
            before$data$batch$missing_members == 1L)
  interrupted <- phase == "interrupt-wait"
  progress <- character()
  outcome <- tryCatch(
    withCallingHandlers(
      collect_scoring_batch(run, wait_seconds = if (interrupted) 25 else 12,
                            poll_interval_seconds = 35, deadline_seconds = 15,
                            progress = TRUE, save_reference = TRUE,
                            api_key = "synthetic-anthropic-carrier-alpha-key"),
      message = function(event) {
        line <- conditionMessage(event)
        progress <<- c(progress, line)
        if (interrupted && grepl("^Batch: Collection pending", line)) {
          stopifnot(tools::pskill(Sys.getpid(), tools::SIGINT))
        }
        invokeRestart("muffleMessage")
      }
    ),
    rubricllm_scoring_interrupted = identity
  )
  stopifnot(sum(grepl("^Batch: Collection pending", progress)) == 1L)
  if (interrupted) {
    stopifnot(inherits(outcome, "rubricllm_scoring_interrupted"),
              identical(outcome$command, "batch collect"), identical(outcome$run, run))
  } else {
    stopifnot(identical(outcome$status, "partial"), identical(attr(outcome, "exit_status"), 3L),
              identical(attr(outcome, "run"), run), outcome$data$batch$missing_members == 1L,
              is.null(outcome$data$settled_cut),
              any(grepl("^Batch: Collection wait deadline reached", progress)))
  }
  after <- scoring_status(run)
  stopifnot(after$data$batch$accepted_jobs == 1L, after$data$batch$missing_members == 1L,
            identical(read_scoring_run(store), run), !file.exists(batch_fixture_reference(store)))
  fails_as(scoring_batch_provenance(run), "rubricllm_result_reference_error")
  cat(model, phase, "preserved the receipt and produced no settled reference.\n")
  quit(save = "no")
}
Sys.setenv(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key",
           OPENAI_API_KEY = "synthetic-sonnet-unrelated")
if (phase == "submit") {
  fails_as(submit_scoring_batch(store, backend = legacy), "rubricllm_scoring_batch_unsupported")
  stopifnot(identical(read_scoring_run(store), run))
  if (case == "grouped") {
    failure <- fails_as(submit_scoring_batch(store), "rubricllm_backend_protocol_error")
    stopifnot(failure$exit_status == 77L, identical(read_scoring_run(store)$outcome, "unknown"))
  } else {
    submitted <- submit_scoring_batch(store)
    stopifnot(identical(submitted$outcome, if (case == "unknown") "partial" else "submitted"))
    if (case != "unknown") stopifnot(length(submitted$batch$accepted_jobs) == 1L)
    if (haiku) stopifnot(grepl("^[0-9a-f]{64}$", submitted$batch$create_proof_sha256))
    if (case == "independent" || haiku) {
      Sys.unsetenv(c("ANTHROPIC_API_KEY", "OPENAI_API_KEY"))
      writeLines(publish(submitted), file.path(root, "accepted-bundle.txt"))
    }
  }
  quit(save = "no")
}

if (phase == "mismatch") {
  check_saved_mismatches <- function() {
    path <- file.path(store, "run-handle.json")
    bytes <- readBin(path, "raw", n = file.size(path))
    on.exit(writeBin(bytes, path))
    recorded <- jsonlite::read_json(path)
    changed_receipt <- changed_shard <- changed_job <- recorded
    changed_receipt$batch$create_receipt$expires_at <- "2030-01-03T00:00:00Z"
    changed_shard$batch$accepted_jobs[[1L]]$shard_id <- "different-shard"
    changed_job$batch$create_receipt$instance_id <- strrep("a", 64L)
    changed_job$batch$create_receipt$remote_id <- "msgbatch_replaced"
    changed_job$batch$accepted_jobs[[1L]]$submission_id <- strrep("a", 64L)
    changed_job$batch$accepted_jobs[[1L]]$remote_id <- "msgbatch_replaced"
    variants <- list(changed_receipt, changed_shard, changed_job)
    if (haiku) {
      changed_proof <- recorded
      changed_proof$batch$create_proof_sha256 <- strrep("0", 64L)
      variants <- c(variants, list(changed_proof))
    }
    for (tampered in variants) {
      jsonlite::write_json(tampered, path, auto_unbox = TRUE, null = "null")
      # A bad explicit key would fail credential setup if the proof check ran late.
      fails_as(collect_scoring_batch(store, api_key = 1L, progress = FALSE),
               "rubricllm_run_identity_error")
    }
    if (haiku) {
      recorded$batch$create_proof_sha256 <- NULL
      jsonlite::write_json(recorded, path, auto_unbox = TRUE, null = "null")
      fails_as(collect_scoring_batch(store, api_key = 1L, progress = FALSE),
               "rubricllm_run_storage_error")
    }
  }
  check_saved_mismatches()
  stopifnot(identical(read_scoring_run(store), run))
  tampered <- run
  tampered$batch$create_receipt$expires_at <- "2030-01-03T00:00:00Z"
  fails_as(collect_scoring_batch(tampered, progress = FALSE), "rubricllm_run_storage_error")
  quit(save = "no")
}

if (phase == "drift") {
  rejected <- fails_as(collect_scoring_batch(store, progress = FALSE),
                       "rubricllm_backend_command_error")
  stopifnot(identical(rejected$category, "validation"), identical(read_scoring_run(store), run))
  quit(save = "no")
}

fails_as(submit_scoring_batch(store), "rubricllm_batch_submission_state_error")
fails_as(collect_scoring_batch(store, backend = legacy, progress = FALSE),
         "rubricllm_scoring_batch_unsupported")
if (case == "unknown") {
  fails_as(collect_scoring_batch(store, progress = FALSE), "rubricllm_run_identity_error")
  snapshot <- scoring_status(store)$data$batch
  stopifnot(snapshot$accepted_jobs == 0L, snapshot$unresolved_operations == 1L,
            identical(read_scoring_run(store), run))
  quit(save = "no")
}

if (!grouped) {
  fails_as(collect_scoring_batch(store, progress = FALSE, api_key = "synthetic-replaced-key"),
           "rubricllm_backend_command_error")
}
pending <- collect_scoring_batch(store, max_result_rows = 1L, progress = FALSE,
                                 save_reference = settled)
stopifnot(identical(pending$status, "partial"), is.null(attr(pending, "bundle_id")),
          grepl("^[0-9a-f]{64}$", pending$data$create_proof_sha256),
          !is.null(attr(pending, "run")$batch$create_receipt))
if (settled) check_partial_batch_reference(root, store, pending)
finished <- collect_scoring_batch(store, max_result_rows = 1L, progress = FALSE,
                                  save_reference = settled)
check_collected_batch_reference(store, finished, settled)
saved <- read_scoring_run(store)
receipt <- saved$batch$create_receipt
stopifnot(identical(finished$status, "ok"), identical(finished$run_status, "completed"),
          identical(finished$data$create_proof_sha256, pending$data$create_proof_sha256),
          identical(saved, attr(finished, "run")), identical(saved$run_id, run$run_id),
          identical(saved$batch$manifest_sha256, readLines(manifest_hash)),
          identical(saved$batch$accepted_jobs[[1L]]$remote_id, receipt$remote_id),
          identical(saved$batch$accepted_jobs[[1L]]$submission_id, receipt$instance_id),
          is.null(saved$batch$accepted_bundle_id), is.null(attr(finished, "bundle_id")),
          Sys.getenv("ANTHROPIC_API_KEY") == "synthetic-anthropic-carrier-alpha-key",
          Sys.getenv("OPENAI_API_KEY") == "synthetic-sonnet-unrelated")
if (case != "grouped") stopifnot(identical(saved, run))
if (haiku) stopifnot(identical(saved$batch$create_proof_sha256, finished$data$create_proof_sha256))
Sys.unsetenv(c("ANTHROPIC_API_KEY", "OPENAI_API_KEY"))
bundle_id <- publish(saved)
if (settled) writeLines(bundle_id, file.path(root, "explicit-after.txt"))
fails_as(scoring_batch_provenance(store, bundle_id, legacy), "rubricllm_scoring_batch_unsupported")
fails_as(scoring_batch_provenance(store, readLines(prepared_bundle)), "rubricllm_backend_protocol_error")
audit <- scoring_batch_provenance(store, bundle_id)
usage <- scoring_batch_usage(store, bundle_id)
rows <- audit$results
stopifnot(identical(audit$verification, "verified"),
          identical(audit$manifest$cut$source_manifest_sha256, saved$batch$manifest_sha256),
          length(audit$operations) == 1L,
          identical(audit$operations[[1L]]$receipt[names(receipt)], receipt),
          identical(rows$trait_id, traits), all(rows$item_id == item),
          all(rows$model == model), all(rows$status == "complete"), all(rows$category_label == "2"),
          all(rows$primary_score == 2), all(rows$primary_score_kind == "category_code"),
          all(vapply(rows$probabilities, is.null, logical(1))), all(is.na(rows$expected_value)),
          identical(rows$explanation, if (grouped) explanations else NA_character_),
          nrow(usage) == 1L, usage$n_results == length(traits), usage$member_state == "response",
          identical(unique(rows$attempt_id), usage$attempt_id), usage$input_tokens == 7,
          usage$output_tokens == 3, is.na(usage$total_tokens), is.na(usage$reported_cost_amount))
cat(case, "verified", nrow(rows), "ordered results and one usage observation\n")
