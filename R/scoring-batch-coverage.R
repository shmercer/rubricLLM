#' Compare planned and admitted scores for a saved rubric Batch cut
#'
#' @param run The original accepted direct rubric Batch handle, or its
#'   directory as accepted by [read_scoring_run()].
#' @param bundle_id The exact ID of a published OpenAI v2, Anthropic v3 or
#'   Gemini v4 or v5 audit cut. Omit to reopen the reference from
#'   `collect_scoring_batch(save_reference = TRUE)`. For Gemini V16 and V18,
#'   supply the named cut ID for both partial and final results.
#'   With a compatible managed backend and no settled reference, omission
#'   reopens the sole verified saved cut. Supply an ID if several cuts exist.
#' @param backend A verified JudgmentLLM console. Use the
#'   `consolidated_native_batch_backend` for study runs. With `NULL`, use
#'   [rubricllm_backend()] to discover the console. The shared build and the
#'   earlier reviewed `batch_terminal_outcomes_backend` supply screened
#'   diagnostics for OpenAI v2, Anthropic v3 and Gemini Developer v5 cuts. Historical direct cuts
#'   support the `rubric_batch_schedule_backend` in `compatibility.json`. The earlier
#'   `openai_rubric_batch_schedule_backend` build still supports OpenAI.
#'   For OpenAI waves, select the `openai_wave_rubric_schedule_backend` build.
#'   The `openai_retry_wait_backend` build also reads these named cuts.
#'   Use `openai_expanded_original_wave_backend` for original expanded OpenAI cuts.
#'   For Anthropic waves, select the `anthropic_wave_rubric_schedule_backend` build.
#'   The `anthropic_retry_wait_backend` build also reads these named cuts.
#'   Use `anthropic_large_input_original_wave_backend` for original Anthropic
#'   cuts sealed above 4 MiB and `anthropic_large_input_retry_backend` for
#'   their cumulative cuts. Both roles use the reviewed JudgmentLLM #276 wheel.
#'   The JudgmentLLM #279 `anthropic_large_input_retry_wait_backend` wheel
#'   also reads those cuts for the supported one-job continuation.
#'   For Gemini, select the `gemini_rubric_batch_schedule_backend` build.
#' @param include_retries Read a cumulative original-and-retry wave cut.
#'   Omit `bundle_id` to reopen a saved cumulative cut on the consolidated
#'   build or on historical OpenAI Responses waves. Historical Anthropic
#'   waves use an explicit combined cut ID.
#' @param inspect_retries Logical. The default, `FALSE`, reopens verified
#'   results, ordinary outcome evidence and usage without detailed retry
#'   inspection. Use `TRUE` to query the original cut's current eligibility
#'   and dispatch readiness where supported. Inspection is credential-free
#'   and does not authorize dispatch. Unchecked eligibility and readiness
#'   are `NA`.
#' @param progress Logical or `NULL`. Show local verification, assembly and
#'   any requested retry inspection progress by default in interactive R.
#'   Use `FALSE` for quiet reading or `TRUE` to show progress in a script.
#' @return A `rubric_batch_coverage` list with:
#'   * `attempts` contains one row per physical attempt, with provider job
#'     state, verified scientific outcome and available screened codes.
#'     Gemini V5 job diagnostics are in `job_error_code`. Member RPC
#'     codes remain in `provider_code`. With the diagnostics backend,
#'     `terminal_outcome`, `provider_reason` and `judgmentllm_diagnostic`
#'     describe verified original member failures and cancellations at the cut.
#'     Gemini `provider_code` values are integers with this backend.
#'   * `request_counts` counts the latest planned attempt for each distinct
#'     physical request. Eligibility comes from original attempts.
#'   * `cut`: run, preparation, audit and schedule identities, result
#'     high-water mark, and selection (`"saved_settled"` or `"named"`).
#'     Historical Gemini V4 cuts include the verified original create receipt SHA-256.
#'     Study cuts and earlier OpenAI and Anthropic wave cuts include `cut_kind` and the verified
#'     `disposition` (partial, settled, or unknown).
#'   * `overall`, `by_essay`, `by_trait` and `by_model`: counts of
#'     planned, admitted and missing scores, requested, available and
#'     missing explanations, assessments without an explanation request,
#'     and assessments with or without result rows.
#'   * `assessments`: one row per original plan entry, including original and
#'     selected attempt IDs, request flags, result status, evidence availability
#'     and admitted `primary_score`.
#'     A missing status means no row at this cut. With retries, the status
#'     describes the admitted score's row or the last attempt with a result.
#'     `results` contains the exact normalized audit rows, including failures.
#'   * `planned_requests`: number of original physical requests.
#'     `usage` uses the physical-attempt row format of [scoring_batch_usage()].
#'     `usage_summary` uses [summary()][summary.rubric_batch_audit], with
#'     a `known_total` for each token counter alongside the reporting
#'     attempt count and the full total when available.
#' @details The consolidated managed build verifies the original plan and
#'   combined retry cuts for Responses, Messages and Gemini Developer. It
#'   reopens the saved cumulative cut when
#'   `include_retries = TRUE` and `bundle_id` is omitted.
#'   Score and failure evidence is pinned to the named cut. With
#'   `inspect_retries = TRUE`, eligibility is checked against the current
#'   retry ledger, so a later authorization can
#'   use an original request's retry slot. `retry_dispatch_ready` requires
#'   eligibility on the saved settled original reference and, for OpenAI
#'   waves, a clear current local status. Readiness is unavailable if the
#'   status cannot be verified. Historical scores remain tied to their cut.
#'
#'   The study exports omit a generally available screened member message.
#'   `provider_message` is `NA` for this contract. OpenAI supplies classified
#'   failures through the retry inspector, Anthropic supplies original expiry
#'   and verified server-error evidence, and the Gemini inspector supplies
#'   13 and 14 only for fully reconciled candidates. Unavailable codes and
#'   eligibility remain `NA`. On this build the Gemini inspector returns one
#'   candidate list. If that reply exceeds the bounded output allowance,
#'   member codes are unavailable and verified job and assessment evidence
#'   still appears. Use [retry_scoring_batch()] to inspect eligibility on
#'   a newly prepared managed run.
#'   With the diagnostics backend the physical attempt ledger gets its
#'   member codes from the named audit cut. Missing diagnostics remain `NA`.
#'   The provider reason and JudgmentLLM label have separate fields.
#'   Assessment outcomes and retry eligibility use their existing evidence.
#'
#'   Supports ordinary direct OpenAI Responses and Anthropic Messages
#'   rubric Batch (Haiku 5.5 and Sonnet 5.5). Anthropic coverage verifies
#'   the committed create bindings for accepted jobs.
#'   Historical Haiku runs using the earlier study binding support audit
#'   inspection through [scoring_batch_provenance()].
#'   OpenAI Responses and Anthropic Messages wave runs support named
#'   original cuts, saved settled original cuts, and named cumulative retry
#'   cuts. Every cut uses the same original plan. A withheld Anthropic
#'   result contributes no score. Cumulative usage includes each original
#'   and retry attempt once.
#'   The reviewed schedule backend can also prepare, submit and collect the
#'   supported ordinary OpenAI or Anthropic run and save its settled reference.
#'   Gemini coverage verifies accepted one-job configured Developer native
#'   JSON Schema rubric Batch sealed as V16, V18 or V19 for Gemini 3.5 Flash-Lite
#'   or Gemini 3.8 Flash. Streamed V19 also supports the saved final reference.
#'   The original plan includes every essay and trait even when a named cut has
#'   zero results. Only complete results with a primary score are admitted.
#'   Explanation availability counts nonblank explanations on admitted rows
#'   where explanations were requested. Missing explanations are counted
#'   against the requested explanations. Model comes from the original plan.
#'   Researcher-defined conditions are absent from this backend contract.
#'
#'   Omit `bundle_id` to verify the saved settled reference. An explicit ID
#'   reopens that named cut, whose counts may remain partial after the run
#'   settles. The reader requires the original store and receipt and runs
#'   offline. Grouped assessments share one physical usage row per attempt.
#'   A reported zero stays zero and unavailable evidence is `NA`. Charges
#'   retain their reported amounts, currency, source and coverage. The
#'   verified usage source supplies no cost estimate. Use one cut per run
#'   when reporting usage. Missing scores provide no retry eligibility evidence.
#' @examples
#' \dontrun{
#' coverage <- scoring_batch_coverage("my-batch-run")
#' coverage$by_essay
#' coverage$usage_summary$tokens
#' combined <- scoring_batch_coverage("my-openai-wave-run", include_retries = TRUE)
#' }
#' @seealso [scoring_batch_provenance()], [scoring_batch_usage()],
#'   `vignette("study-workflow")`
#' @export
scoring_batch_coverage <- function(run, bundle_id, backend = NULL, include_retries = FALSE,
                                   inspect_retries = FALSE, progress = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (!live_flag(include_retries)) stop("`include_retries` must be TRUE or FALSE.", call. = FALSE)
  if (!live_flag(inspect_retries)) stop("`inspect_retries` must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  report_progress <- batch_read_progress(progress)
  run <- scoring_saved_handle(run, backend)
  openai <- batch_direct_responses(run)
  anthropic <- identical(run$mode, "batch_native") && batch_ordinary_anthropic(run)
  anthropic_waves <- anthropic && batch_anthropic_waves(run)
  study <- batch_study_waves(run)
  waves <- (openai && batch_openai_waves(run)) || anthropic_waves || study
  if (include_retries && !waves) {
    batch_unsupported("Combined task-level coverage requires a Batch wave run with retry support.", run)
  }
  if (batch_original_waves(run) && !waves) {
    batch_unsupported(paste("Task-level coverage for this multi-job route is unavailable.",
                            "Use scoring_batch_provenance() and summary() for multi-job results and member coverage."), run)
  }
  gemini <- batch_gemini_route(run)
  accepted <- if (gemini) length(run$batch$accepted_jobs) == 1L else
    (openai || anthropic) && !is.null(run$batch$create_receipt)
  if (!waves && !accepted) {
    batch_unsupported(
      paste("Coverage requires an accepted direct OpenAI Responses,",
            "Anthropic Messages or configured Gemini Developer Batch run."),
      run
    )
  }
  if (anthropic && !anthropic_waves &&
      (!identical(check_anthropic_batch_scope(run, allow_audit_only = TRUE), FALSE) ||
       (batch_ordinary_haiku(run) && !result_sha256(run$batch$create_proof_sha256)))) {
    batch_unsupported(paste("Coverage requires a verifiable ordinary Anthropic Batch create binding.",
                            "Use scoring_batch_provenance() with a named cut to inspect a historical audit."),
                      run)
  }
  roles <- rubric_batch_schedule_backend_roles(run, include_retries)
  if (anthropic_waves && !study && include_retries && missing(bundle_id)) {
    batch_result_reference_error("Supply the published combined Anthropic Batch bundle_id.", run)
  }
  settled <- NULL
  if (gemini && !study && missing(bundle_id)) settled <- read_batch_result_reference(run)
  scratch <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  if (identical(scratch, run$store) || fs::path_has_parent(scratch, run$store)) {
    stop("Use an R temporary directory outside the original Batch store.", call. = FALSE)
  }
  backend <- scoring_run_backend(run, backend)
  schema <- batch_audit_schema(run)
  diagnostic_cut <- schema %in% c(2L, 3L, 5L)
  identity <- if (study) check_study_batch_backend(run, backend, inspect = diagnostic_cut) else
    check_named_batch_audit_backend(backend, schema, run,
                                   c(roles, if (diagnostic_cut) batch_terminal_outcomes_backend_role))
  managed_retry <- include_retries && study && study_managed_retry_supported(backend)
  if (include_retries && gemini && !managed_retry) {
    batch_unsupported("Combined Gemini coverage requires the managed Batch retry backend.", run)
  }
  if (missing(bundle_id)) {
    if (study && !include_retries && !file.exists(batch_result_reference_path(run)) &&
        managed_saved_cut_payload(run$managed_backend_payload_sha256)) {
      chosen <- scoring_single_named_batch_cut(run, backend)
      if (is.null(chosen)) {
        batch_result_reference_error("Collect the original Batch before selecting a result cut.", run)
      }
      bundle_id <- chosen
    } else if (managed_retry) {
      cumulative <- read_managed_retry_scope(run, backend, "cumulative")
      bundle_id <- cumulative$bundle_id
      jobs <- Filter(function(file) identical(file$name, "jobs.jsonl"), cumulative$files)
      if (length(jobs) != 1L || !result_count(jobs[[1L]]$rows) ||
          jobs[[1L]]$rows < batch_original_job_count(run)) {
        batch_protocol_error("batch result-cut", run)
      }
      include_retries <- jobs[[1L]]$rows > batch_original_job_count(run)
    } else if (!gemini || study) {
      settled <- if (include_retries) read_batch_retry_cut(run) else read_batch_result_reference(run)
    }
  }
  if (!is.null(settled)) bundle_id <- settled$bundle_id
  if (!result_sha256(bundle_id)) {
    stop("`bundle_id` must be the SHA-256 ID from the published audit manifest.", call. = FALSE)
  }
  if (!is.null(report_progress)) report_progress("Verifying the saved result cut and rubric schedule")
  schedule <- verified_rubric_batch_schedule(run, backend, bundle_id, settled, scratch, schema,
                                             include_retries, progress = report_progress)
  audit <- schedule$audit
  if (anthropic_waves && include_retries &&
      backend_identity_matches(identity, read_backend_pin(anthropic_large_input_retry_wait_role))) {
    check_anthropic_large_retry_jobs(run, length(audit$jobs))
  }
  if (!is.null(report_progress)) report_progress("Assembling rubric assessments and physical usage")
  usage <- batch_usage_rows(audit)
  assessments <- rubric_batch_assessments(schedule$rows, audit, usage, run, include_retries)
  attempts <- batch_attempt_outcomes(run, backend, schedule, usage, assessments,
                                    include_retries, inspect_retries, progress = report_progress)
  assessments <- batch_assessment_outcomes(
    assessments, attempts, identical(schedule$cut$disposition, "settled") || !is.null(settled)
  )
  if (diagnostic_cut &&
      (backend_identity_matches(identity, read_backend_pin(study_batch_backend_role)) ||
       !is.null(managed_backend_pin(identity)) ||
       backend_identity_matches(identity, read_backend_pin(batch_terminal_outcomes_backend_role)))) {
    if (!is.null(report_progress)) report_progress("Verifying terminal outcomes at the saved cut")
    attempts <- read_batch_terminal_outcomes(run, backend, schedule, attempts, scratch)
  }
  assessments$bundle_id <- rep(bundle_id, nrow(assessments))
  assessments$source_manifest_sha256 <- rep(run$batch$manifest_sha256, nrow(assessments))

  coverage <- structure(list(
    cut = schedule$cut,
    overall = rubric_batch_counts(assessments, rep(1L, nrow(assessments)), 1L),
    by_essay = rubric_batch_counts_by(assessments, "item_id"),
    by_trait = rubric_batch_counts_by(assessments, "trait_id"),
    by_model = rubric_batch_counts_by(assessments, "requested_model"),
    assessments = assessments,
    attempts = attempts,
    request_counts = batch_request_outcome_counts(attempts),
    results = audit$results,
    planned_requests = length(unique(assessments$request_uid)),
    usage = usage,
    usage_summary = batch_audit_summary(audit, usage, known_tokens = TRUE)
  ), class = "rubric_batch_coverage")
  if (!is.null(report_progress)) report_progress("Verified rubric Batch coverage is ready")
  coverage
}

rubric_batch_schedule_backend_roles <- function(run, include_retries = FALSE) {
  if (batch_study_waves(run)) return(study_batch_backend_role)
  if (batch_openai_waves(run)) {
    return(c("openai_wave_rubric_schedule_backend", openai_retry_wait_role,
             if (!include_retries) c(openai_expanded_wave_role, openai_original_replay_role(run))))
  }
  if (batch_anthropic_waves(run)) {
    manifest <- read_anthropic_batch_preparation(run)
    check_anthropic_wave_preparation(run, manifest)
    if (manifest$ordinary_partition$max_input_bytes > anthropic_historical_wave_input_bytes) {
      role <- if (include_retries) anthropic_large_input_retry_role else anthropic_large_input_wave_role
      return(c(role, anthropic_large_input_retry_wait_role))
    }
    return(c("anthropic_wave_rubric_schedule_backend", anthropic_retry_wait_role))
  }
  if (batch_gemini_route(run)) return("gemini_rubric_batch_schedule_backend")
  c("rubric_batch_schedule_backend",
    if (batch_direct_responses(run)) "openai_rubric_batch_schedule_backend",
    if (batch_ordinary_anthropic(run)) anthropic_retry_backend_role)
}

verified_rubric_batch_schedule <- function(run, backend, bundle_id, settled, scratch, schema,
                                            include_retries = FALSE, read_records = TRUE,
                                            progress = NULL) {
  command <- "batch rubric-schedule"
  invalid <- function() batch_protocol_error(command, run)
  path <- batch_audit_manifest_path(run, bundle_id)
  resolved <- tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE),
                       error = function(e) NULL)
  if (!identical(resolved, path)) {
    batch_result_reference_error("The named Batch audit manifest is unavailable in the original store.",
                                 run)
  }
  gemini <- batch_gemini_route(run) && !batch_study_waves(run)
  waves <- batch_original_waves(run)
  if (is.null(settled) || gemini || waves) {
    # Gemini and wave schedule readers also verify the named cut.
    bytes <- read_audit_manifest_bytes(path)
    audit_sha256 <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    manifest <- result_json(rubric_decode_text(bytes, "Audit"), "Audit manifest")
    if (!identical(manifest[["bundle_id"]], bundle_id) ||
        !identical(manifest[["run_id"]], run$run_id) ||
        !identical(manifest[["schema_version"]], schema)) invalid()
    if (!is.null(settled) && !identical(audit_sha256, settled$audit_manifest_sha256)) {
      batch_result_reference_error("The named Batch cut differs from the saved reference.", run)
    }
  } else {
    # The schedule descriptor does not echo the full saved store and create proof.
    verified <- verify_batch_audit(run, backend, bundle_id, settled)
    manifest <- verified$data$manifest
    audit_sha256 <- settled$audit_manifest_sha256
  }

  destination <- tempfile("rubricllm-schedule-", tmpdir = scratch)
  if (!dir.create(destination, mode = "0700")) invalid()
  on.exit(unlink(destination, recursive = TRUE))
  destination <- normalizePath(destination, winslash = "/", mustWork = TRUE)
  reply <- batch_call("rubric-schedule", run, backend, c(
    "--source-manifest-sha256", run$batch$manifest_sha256,
    "--bundle-id", bundle_id, "--audit-manifest-sha256", audit_sha256,
    "--destination", destination, if (!is.null(settled)) "--require-settled",
    if (include_retries) "--include-retries"
  ))
  if (reply$status == "error") batch_command_error(reply, run)
  data <- reply$data
  fields <- c("rubric_schedule_version", "row_schema",
              "requested_model", "row_count", "file", "audit",
              if (gemini) c("audit_manifest", "create_receipt_sha256"),
              if (waves) c("audit_manifest", "cut_kind", "disposition"))
  cut <- data[["audit"]]
  if (!identical(reply$run_id, run$run_id) || !result_has_fields(data, fields) ||
      !identical(data$rubric_schedule_version, if (waves) 2L else 1L) ||
      !identical(data$row_schema, "batch-rubric-task-v1") ||
      !identical(data$requested_model, run$model) || !result_count(data$row_count) ||
      !result_has_fields(cut, c("schema_version", "bundle_id", "manifest_sha256", "cut")) ||
      !identical(cut$schema_version, 1L) || !identical(cut$bundle_id, bundle_id) ||
      !identical(cut$manifest_sha256, audit_sha256) ||
      !result_has_fields(cut$cut, names(manifest$cut)) ||
      !identical(cut$cut[["source_manifest_sha256"]], run$batch$manifest_sha256) ||
      !identical(cut$cut[names(manifest$cut)], manifest$cut) ||
      !result_has_fields(reply$artifacts, c("rubric_schedule", "audit_manifest")) ||
      !identical(batch_path(reply$artifacts$audit_manifest), path)) invalid()
  if ((gemini || waves) && !same_audit_manifest(data[["audit_manifest"]], manifest)) invalid()
  if (gemini && !result_sha256(data[["create_receipt_sha256"]])) invalid()
  if (waves && (!identical(data$cut_kind, if (include_retries) "combined" else "original") ||
                !credential_choice(data$disposition, c("partial", "settled", "unknown")) ||
                (!is.null(settled) && !identical(data$disposition, "settled")))) invalid()

  file <- data$file
  relative <- file[["relative_path"]]
  if (!result_string(relative) ||
      !identical(batch_path(reply$artifacts$rubric_schedule), file.path(destination, relative))) {
    invalid()
  }
  if (!read_records) {
    return(invisible(list(manifest = manifest, planned_tasks = data$row_count, cut_kind = data$cut_kind)))
  }
  records <- read_audit_records(
    list(schema_version = 1L, name = "Rubric Batch schedule", rows = data$row_count, artifact = file),
    destination, max_bytes = .Machine$integer.max - 2, progress = progress
  )
  audit <- read_audit_bundle(manifest, path, progress = progress)
  if (include_retries && !is.null(settled) && !identical(settled, batch_retry_cut(audit, run))) {
    batch_result_reference_error("The named Batch cut differs from the saved combined reference.", run)
  }
  if (batch_study_waves(run) && !include_retries) check_batch_wave_audit(audit, run, invalid)
  if (!waves) {
    check_batch_audit_receipt(
      audit, run, backend, openai = batch_direct_responses(run),
      direct_haiku = batch_ordinary_haiku(run), sonnet = batch_ordinary_sonnet(run),
      invalid = invalid, verified_settled_cut = settled
    )
  }
  if (gemini) {
    submission <- run$batch$accepted_jobs[[1L]]$submission_id
    create <- Filter(function(row) {
      identical(row$kind, "operation") && identical(row$entity_id, submission) &&
        identical(row$record$record_type, "gemini_batch_create_v1") &&
        identical(row$record$outcome, "accepted")
    }, audit$controls)
    if (length(audit$jobs) != 1L || length(create) != 1L ||
        !identical(create[[1L]]$receipt_sha256, data$create_receipt_sha256)) invalid()
  }
  identity <- list(
    run_id = run$run_id, source_manifest_sha256 = run$batch$manifest_sha256,
    bundle_id = bundle_id, audit_manifest_sha256 = audit_sha256,
    schedule_sha256 = file$sha256, result_high_water_mark = cut$cut$result_high_water_mark,
    selection = if (is.null(settled)) "named" else "saved_settled"
  )
  if (gemini) identity$create_receipt_sha256 <- data$create_receipt_sha256
  if (waves) {
    identity$cut_kind <- data$cut_kind
    identity$disposition <- data$disposition
  }
  list(rows = records, audit = audit, cut = identity)
}

rubric_batch_assessments <- function(records, audit, usage, run, include_retries = FALSE) {
  invalid <- function() batch_protocol_error("batch rubric-schedule identities", run)
  ids <- c("task_id", "item_id", "trait_id", "request_uid", "shard_id", "member_key")
  flags <- c("score_requested", "explanation_requested")
  valid <- function(row) {
    result_has_fields(row, c(ids, flags)) &&
      all(vapply(row[ids], result_string, logical(1))) &&
      result_sha256(row$member_key) && identical(row$score_requested, TRUE) &&
      live_flag(row$explanation_requested)
  }
  if (!all(vapply(records, valid, logical(1)))) invalid()
  assessments <- as.data.frame(stats::setNames(lapply(ids, function(field) {
    assessment_text(vapply(records, `[[`, "", field), field, kind = "id")
  }), ids))
  for (flag in flags) assessments[[flag]] <- vapply(records, `[[`, logical(1), flag)
  assessments$requested_model <- rep(run$model, nrow(assessments))

  original_usage <- if (include_retries) {
    usage[is.na(usage$parent_receipt_sha256), , drop = FALSE]
  } else usage
  member <- match(assessments$member_key, original_usage$member_key)
  member_fields <- c("request_uid", "shard_id")
  if (anyNA(member) || !all(vapply(member_fields, function(field) {
        identical(assessments[[field]], original_usage[[field]][member])
      }, logical(1))) ||
      !setequal(assessments$member_key, original_usage$member_key) ||
      (!include_retries && any(!is.na(usage$parent_receipt_sha256))) ||
      anyDuplicated(original_usage$request_uid) ||
      anyDuplicated(assessments$task_id) || anyDuplicated(assessments[c("item_id", "trait_id")])) {
    invalid()
  }

  results <- audit$results
  task <- match(results$task_id, assessments$task_id)
  attempt <- match(results$attempt_id, usage$attempt_id)
  admitted <- results$status %in% "complete" & !is.na(results$primary_score)
  result_fields <- c("item_id", "trait_id", "request_uid")
  if (anyNA(task) || anyNA(attempt) || anyDuplicated(task[admitted]) ||
      (!include_retries && (anyDuplicated(task) ||
                            !identical(results$attempt_id, original_usage$attempt_id[member[task]]))) ||
      !all(results$manifest_sha256 %in% run$batch$manifest_sha256) ||
      !identical(results$request_uid, usage$request_uid[attempt]) ||
      !all(vapply(result_fields, function(field) {
        identical(results[[field]], assessments[[field]][task])
      }, logical(1)))) invalid()

  position <- if (include_retries) {
    # Audit members are in preparation order, with subsequent attempts appended.
    preference <- order(!admitted, -attempt)
    preference[match(assessments$task_id, results$task_id[preference])]
  } else match(assessments$task_id, results$task_id)
  assessments$run_id <- rep(run$run_id, nrow(assessments))
  assessments$original_attempt_id <- original_usage$attempt_id[member]
  latest <- which(!duplicated(usage$request_uid, fromLast = TRUE))
  current <- usage$attempt_id[latest][match(assessments$request_uid, usage$request_uid[latest])]
  assessments$latest_attempt_id <- current
  assessments$result_attempt_id <- results$attempt_id[position]
  assessments$attempt_id <- assessments$result_attempt_id
  assessments$attempt_id[is.na(position)] <- current[is.na(position)]
  assessments$result_status <- results$status[position]
  assessments$error_kind <- results$error_kind[position]
  score <- results$primary_score[position]
  assessments$score_admitted <- assessments$result_status %in% "complete" & !is.na(score)
  assessments$primary_score <- replace(score, !assessments$score_admitted, NA_real_)
  explanation <- trimws(results$explanation[position], whitespace = assessment_whitespace)
  assessments$explanation_available <- assessments$explanation_requested &
    assessments$score_admitted & !is.na(explanation) & nzchar(explanation)
  assessments
}

rubric_batch_counts_by <- function(rows, field) {
  values <- unique(rows[[field]])
  cbind(rows[match(values, rows[[field]]), field, drop = FALSE],
        rubric_batch_counts(rows, match(rows[[field]], values), length(values)),
        row.names = NULL)
}

rubric_batch_counts <- function(rows, groups, n) {
  count <- function(flag) tabulate(groups[flag], n)
  scores <- count(rows$score_requested)
  admitted <- count(rows$score_admitted)
  explanations <- count(rows$explanation_requested)
  available <- count(rows$explanation_available)
  data.frame(
    planned_scores = scores, admitted_scores = admitted, missing_scores = scores - admitted,
    requested_explanations = explanations, available_explanations = available,
    missing_explanations = explanations - available, explanations_not_requested = scores - explanations,
    results_present = count(!is.na(rows$result_status)),
    results_absent = count(is.na(rows$result_status))
  )
}

#' @export
print.rubric_batch_coverage <- function(x, ...) {
  cat("Rubric Batch coverage for run ", encodeString(x$cut$run_id, quote = '"'), "\n",
      "Bundle ID ", x$cut$bundle_id,
      if (identical(x$cut$selection, "saved_settled")) " (saved settled cut)" else " (named cut)",
      "\n\n", sep = "")
  with(x$overall, {
    cat(admitted_scores, " of ", planned_scores, " planned scores admitted\n",
        available_explanations, " of ", requested_explanations, " requested explanations available\n",
        sep = "")
  })
  usage <- x$usage_summary
  cat(x$planned_requests, " planned physical requests, ",
      usage$n_observed_attempts, " attempts with receipts\n", sep = "")
  counts <- x$request_counts
  if (!is.null(counts)) {
    cat(counts$successful, " successful, ", counts$failed, " failed, ",
        counts$unresolved, " unresolved physical requests (latest attempts)\n", sep = "")
    cat(counts$retry_eligible, " verified retry-eligible physical requests, ",
        counts$retry_dispatch_ready, " ready for explicit retry, ",
        counts$retry_eligibility_unavailable, " with eligibility unavailable, ",
        counts$retry_dispatch_readiness_unavailable, " with readiness unavailable\n", sep = "")
  }
  tokens <- usage$tokens
  print(tokens[tokens$counter == "total_tokens", ], row.names = FALSE, na.print = "unavailable")
  cat(usage$n_observed_attempts - usage$n_observed_attempts_without_reported_charge,
      " of ", usage$n_observed_attempts, " observed attempts with a reported charge\n", sep = "")
  invisible(x)
}
