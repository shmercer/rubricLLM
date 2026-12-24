#' Verify and read a saved provider Batch audit
#'
#' @param run The original OpenAI, Anthropic Messages or Gemini Developer native
#'   Batch handle, or the directory accepted by [read_scoring_run()]. The store
#'   and preparation receipt must be available.
#' @param bundle_id The exact `bundle_id` from a published OpenAI Batch v2,
#'   Anthropic Messages Batch v3 or Gemini Developer Batch v4 or v5 audit manifest.
#'   Omit it to reopen the settled cut saved by
#'   `collect_scoring_batch(save_reference = TRUE)`. For ordinary multi-job
#'   Responses, Messages and streamed or study Gemini, omission selects the saved final named cut.
#' @param include_retries Reopen the verified cumulative managed Batch audit. Omit
#'   `bundle_id` to use the latest saved combined cut, or supply the ID
#'   returned by collection to read a named partial or historical cut.
#' @param backend `NULL` to select the console via [rubricllm_backend()], or
#'   an explicit path or backend descriptor for the reviewed
#'   `named_batch_audit_backend` wheel in `compatibility.json` for historical
#'   Gemini V4 cuts. Use `gemini_batch_stream_backend` for V19. Configured Gemini V16 cuts use the
#'   `ordinary_gemini_batch_backend` wheel or the earlier configured-route
#'   `ordinary_gemini_batch_legacy_backend` wheel for its original scope. For direct
#'   Haiku 5.5 and Sonnet 5.5 receipts, use the same verified
#'   `ordinary_anthropic_batch_backend` console used for submission and
#'   collection. Use `ordinary_openai_batch_backend`
#'   for ordinary strict native Luna and Terra Responses Batch. Reopening a
#'   saved settled reference requires the reviewed `settled_direct_batch_backend`.
#'   For accepted ordinary Responses and direct Messages runs, the
#'   `rubric_batch_schedule_backend` also verifies named and saved settled audits.
#'   The earlier `openai_rubric_batch_schedule_backend` still verifies OpenAI audits.
#' @return The manifest, records and normalized results described in
#'   [read_rubric_audit()], with `verification = "verified"` and the backend
#'   control envelope in `provenance`, as a `rubric_batch_audit` list.
#'   Use [summary()][summary.rubric_batch_audit] for an in-memory overview.
#' @details The reviewed backend verifies the named cut in the original store
#'   offline. The cut must match the saved preparation and include any accepted
#'   job identities recorded in the supplied run receipt. The function reads
#'   the verified manifest and its JSONL companions, retaining unresolved
#'   members with null evidence and preserving the exact result rows at that
#'   cut, including unsuccessful results.
#'
#'   Verify the wheel SHA-256 at installation. At read time the selected
#'   console must report the reviewed package payload fingerprint and support
#'   the named verification protocol and audit schema. The fingerprint comes
#'   from installed wheel metadata. The selected console verifies the exact
#'   registered cut without publishing a new one. OpenAI v2 cuts require
#'   snapshot attestation. For Anthropic v3, JudgmentLLM checks the cut against
#'   the run seal, the published artifacts, and the retained HTTP diagnostics.
#'   R checks the saved model against the sealed preparation before selecting
#'   the compatible audit console, including for cuts without result rows.
#'   For historical Haiku, pass the bundle ID returned by
#'   [collect_scoring_batch()]. For ordinary Responses and direct Messages,
#'   the saved reference selects the registered settled cut and its exact
#'   audit digest. Reopening verifies these against the original store
#'   without credentials or publication. Explicit IDs select historical
#'   cuts independently of the saved reference. For original Responses and
#'   Messages waves, use a reviewed wave wheel and the bundle ID returned
#'   by collection to reopen a partial cut. For 32 MiB original Messages
#'   waves, use `anthropic_large_input_original_wave_backend`. For earlier
#'   expanded Messages seals use `anthropic_verified_original_wave_wait_backend` or the
#'   `anthropic_expanded_original_wave_backend`. Historical Messages waves can
#'   also use `anthropic_original_wave_wait_backend`. The named cut
#'   verifies the original jobs and their retained acceptance evidence.
#'   For combined OpenAI wave retry cuts, use the `openai_retry_wait_backend`,
#'   `openai_partitioned_retry_backend`
#'   or historical `openai_wave_retry_backend` wheel
#'   and `include_retries = TRUE`. For combined Messages cuts use
#'   `anthropic_large_input_retry_backend` for waves sealed above 4 MiB.
#'   The `anthropic_large_input_retry_wait_backend` wheel also reads the
#'   original and combined cuts for the supported one-job continuation.
#'   For earlier Messages waves use
#'   `anthropic_verified_original_wave_wait_backend`,
#'   `anthropic_partitioned_retry_backend`, or `anthropic_retry_wait_backend`
#'   for partitioned retries. Use the
#'   historical `anthropic_wave_retry_backend` and
#'   `anthropic_batch_retry_backend` wheels for their original retry scopes.
#'   The single-job reader matches the
#'   saved create receipt to the verified audit. An accepted direct Haiku
#'   cut also requires the original receipt, job identity and offline create
#'   proof saved in the R handle.
#'   Use [read_rubric_audit()] to inspect detached bundles or older OpenAI v2
#'   bundles as `"not_verified"`.
#'   A failed verification raises an error. To publish the current cut, use
#'   the same console with `results provenance --run ID --store STORE --json`
#'   and use `data$manifest$bundle_id` from the JSON response to reopen it.
#'   Gemini collection publishes and verifies its current named cut and
#'   returns the ID as the `bundle_id` attribute. Use an explicit ID to
#'   reopen that cut without credentials. For a V19 final cut saved by
#'   collection, omit the ID to reopen the exact referenced V4 audit.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
scoring_batch_provenance <- function(run, bundle_id, backend = NULL, include_retries = FALSE,
                                     progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Batch audit")
  if (!is.null(report_progress)) report_progress("Verifying the saved Batch reference")
  if (!live_flag(include_retries)) stop("`include_retries` must be TRUE or FALSE.", call. = FALSE)
  original <- run
  run <- scoring_saved_handle(run)
  if (run$mode != "batch_native" || run$provider == "mock" || !batch_route(run)) {
    batch_unsupported(
      "Saved audit verification requires an OpenAI, Anthropic Messages or Gemini Developer native Batch run.",
      run
    )
  }
  waves <- batch_original_waves(run)
  if (is.null(run$run_id) || (!waves &&
      (is.null(run$batch$accepted_jobs) || (inherits(original, "rubricllm_run") &&
       !identical(original$batch$accepted_jobs, run$batch$accepted_jobs))))) {
    stop(errorCondition("Saved audit verification requires the original Batch receipt and its job identities.",
                        class = "rubricllm_run_identity_error", run = run))
  }
  if (include_retries) {
    if (batch_study_waves(run)) {
      backend <- scoring_run_backend(run, backend)
      if (study_managed_retry_supported(backend)) {
        backend <- study_retry_backend(run, backend, inspect = TRUE)
        if (missing(bundle_id)) {
          latest <- read_managed_retry_scope(run, backend, "cumulative")
          bundle_id <- latest$bundle_id
          jobs <- Filter(function(file) identical(file$name, "jobs.jsonl"), latest$files)
          if (length(jobs) == 1L && jobs[[1L]]$rows == batch_original_job_count(run)) {
            return(read_batch_wave_audit(run, backend, bundle_id, progress = report_progress))
          }
        }
        return(read_batch_retry_audit(run, backend, bundle_id))
      }
    }
    backend <- if (run$provider == "anthropic") anthropic_retry_backend(run, backend, reading = TRUE) else
      openai_retry_backend(run, backend)
    reference <- if (missing(bundle_id)) read_batch_retry_cut(run)
    return(read_batch_retry_audit(run, backend, reference$bundle_id %||% bundle_id, reference))
  }
  settled_cut <- if (missing(bundle_id)) read_batch_result_reference(run)
  if (!is.null(settled_cut)) bundle_id <- settled_cut$bundle_id
  if (!result_sha256(bundle_id)) {
    stop("`bundle_id` must be the SHA-256 ID from the published audit manifest.", call. = FALSE)
  }
  if (batch_study_waves(run)) {
    backend <- scoring_run_backend(run, backend)
    check_study_batch_backend(run, backend)
    return(read_batch_wave_audit(run, backend, bundle_id, settled_cut, report_progress))
  }
  if (batch_anthropic_waves(run)) {
    backend <- scoring_run_backend(run, backend)
    check_anthropic_wave_backend(run, backend, reading = TRUE)
    return(read_batch_wave_audit(run, backend, bundle_id, settled_cut, report_progress))
  }
  preparation <- if (run$provider == "anthropic") read_anthropic_batch_preparation(run)
  model <- preparation[["generation"]][["model"]]
  sonnet <- identical(model, "claude-sonnet-5-5")
  haiku <- identical(model, "claude-haiku-5-5")
  direct_haiku <- haiku &&
    identical(check_anthropic_batch_scope(run, allow_audit_only = TRUE, manifest = preparation), FALSE)
  openai <- batch_ordinary_openai(run)
  gemini_stream <- batch_gemini_stream_run(run)
  if (!waves && !gemini_stream && !is.null(settled_cut) &&
      (!(openai || sonnet || direct_haiku) || length(run$batch$accepted_jobs) != 1L ||
       is.null(run$batch$create_receipt))) {
    batch_result_reference_error("A saved settled Batch reference requires the original direct Batch receipt.",
                                 run)
  }
  roles <- if (waves) {
    c(openai_original_wave_backend_role, openai_original_replay_role(run))
  } else if (gemini_stream) gemini_batch_stream_role else if (
    !is.null(settled_cut)) {
    c(batch_settled_backend_role, if (sonnet || direct_haiku) anthropic_wave_backend_role)
  } else if (openai) {
    "ordinary_openai_batch_backend"
  } else if (sonnet) {
    c(anthropic_direct_batch_roles(model), if (!length(run$batch$accepted_jobs)) "named_batch_audit_backend")
  } else if (haiku) {
    c(anthropic_direct_batch_roles(model), if (!direct_haiku) "named_batch_audit_backend")
  } else if (batch_direct_responses(run)) {
    c("named_batch_audit_backend", "ordinary_openai_batch_backend")
  } else if (batch_gemini_route(run)) {
    if (batch_gemini_configured(run)) ordinary_gemini_batch_roles else
      c("named_batch_audit_backend", ordinary_gemini_batch_roles)
  } else "named_batch_audit_backend"
  if ((openai || sonnet || direct_haiku) && !is.null(run$batch$create_receipt)) {
    roles <- c(roles, rubric_batch_schedule_backend_roles(run))
  }
  backend <- scoring_run_backend(run, backend)
  check_named_batch_audit_backend(backend, batch_audit_schema(run), run, roles)
  if (waves) return(read_batch_wave_audit(run, backend, bundle_id, settled_cut))
  response <- verify_batch_audit(run, backend, bundle_id, if (!gemini_stream) settled_cut)
  invalid <- function() batch_protocol_error("results provenance", run, attr(response, "exit_status"))
  # The local reader checks the consumed bytes against the named response.
  audit <- read_audit_bundle(response$data$manifest, batch_path(response$data$manifest_path))
  # A configured carrier requires a configured-route verifier even if an
  # R-owned route marker was removed from the original store.
  if (batch_gemini_route(run) && any(vapply(audit$controls, function(row) {
    identical(row$record$carrier, "configured_credential")
  }, logical(1)))) {
    check_named_batch_audit_backend(backend, 4L, run, ordinary_gemini_batch_roles)
  }
  check_batch_audit_receipt(audit, run, backend, openai, direct_haiku, sonnet, model, invalid,
                            verified_settled_cut = settled_cut)
  if (gemini_stream && !is.null(settled_cut) &&
      (!gemini_batch_final_cut(run, audit) ||
       !identical(settled_cut, named_batch_reference(run, audit, schema_version = 3L)))) {
    batch_result_reference_error("The final Gemini cut differs from the saved reference.", run)
  }
  audit$verification <- "verified"
  audit$provenance <- response
  structure(audit, class = "rubric_batch_audit")
}

check_batch_audit_receipt <- function(audit, run, backend, openai, direct_haiku = FALSE,
                                     sonnet = FALSE, model = run$model, invalid,
                                     verified_settled_cut = NULL) {
  jobs <- batch_audit_job_ids(audit$jobs, run, invalid)
  original_jobs <- run$batch$accepted_jobs %||% list()
  positions <- match(vapply(original_jobs, `[[`, "", "submission_id"),
                     vapply(jobs, `[[`, "", "submission_id"))
  if (anyNA(positions) || !identical(original_jobs, jobs[positions]) ||
      !all(audit$results$provider %in% run$provider) ||
      !all(audit$results$endpoint %in% run$endpoint) ||
      !all(audit$results$mode %in% run$mode)) invalid()
  if (!is.null(run$batch$create_receipt)) {
    if (openai) check_openai_audit_receipt(run, jobs, audit$operations, invalid) else
      check_anthropic_audit_receipt(run, jobs, audit$operations, invalid)
  }
  if ((sonnet || openai || direct_haiku || batch_gemini_route(run)) &&
      (((sonnet || openai || direct_haiku) && length(jobs) && is.null(run$batch$create_receipt)) ||
       !all(audit$results$model %in% (model %||% run$model)))) invalid()
  if (direct_haiku) {
    accepted <- length(jobs) || any(vapply(audit$operations, function(operation) {
      identical(operation$intent$kind, "create") && identical(operation$receipt$outcome, "accepted")
    }, logical(1)))
    if (accepted) {
      if (length(jobs) != 1L || !identical(original_jobs, jobs) ||
          !result_sha256(run$batch$create_proof_sha256)) invalid()
      # A verified settled reference already proves the saved create digest.
      if (is.null(verified_settled_cut)) batch_create_proof(run, backend, anthropic_create_receipt)
    }
  }
}

# The public reader and Anthropic recovery check their selected backend before
# sharing the same named-cut verification and manifest binding.
verify_batch_audit <- function(run, backend, bundle_id, settled_cut = NULL, progress = NULL) {
  args <- c("--bundle-id", bundle_id,
            if (!is.null(settled_cut)) c("--settled-audit-sha256", settled_cut$audit_manifest_sha256))
  response <- batch_call("provenance", run, backend, args, reporter = progress)
  if (response$status == "error") batch_command_error(response, run)
  batch_audit_manifest(response, run, bundle_id)
  if (!is.null(settled_cut)) {
    invalid <- function() batch_protocol_error("results provenance", run, attr(response, "exit_status"))
    verified <- batch_settled_cut(response$data[["settled_cut"]], run, invalid)
    if (!identical(verified, settled_cut)) invalid()
  }
  response
}

batch_audit_schema <- function(run) {
  switch(run$provider, mock = 1L, openai = 2L, anthropic = 3L,
         gemini = if (batch_study_waves(run)) 5L else 4L)
}

batch_audit_manifest_path <- function(run, bundle_id) {
  file.path(dirname(run$batch$manifest), "batch", "audits", paste0(bundle_id, ".json"))
}

batch_audit_manifest <- function(response, run, bundle_id = NULL) {
  invalid <- function() batch_protocol_error("results provenance", run, attr(response, "exit_status"))
  report <- response$data
  manifest <- report[["manifest"]]
  version <- batch_audit_schema(run)
  if (!live_object(manifest)) invalid()
  bundle_id <- bundle_id %||% manifest[["bundle_id"]]
  if (!result_sha256(bundle_id)) invalid()
  path <- batch_audit_manifest_path(run, bundle_id)
  if (!identical(response$run_id, run$run_id) ||
      !identical(manifest[["kind"]], "native_batch_audit") ||
      !identical(manifest[["schema_version"]], version) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["bundle_id"]], bundle_id) || !live_object(manifest[["cut"]]) ||
      !identical(manifest$cut[["source_manifest_sha256"]], run$batch$manifest_sha256) ||
      !identical(batch_path(report[["manifest_path"]]), path) ||
      !identical(batch_path(response$artifacts[["export"]]), path)) invalid()

  manifest
}

check_named_batch_audit_backend <- function(backend, audit_schema, run, roles, deadline = NULL) {
  ordinary_roles <- c("ordinary_openai_batch_backend", "ordinary_anthropic_batch_backend")
  if (any(roles %in% ordinary_roles) && !is.null(read_backend_pin(batch_settled_backend_role))) {
    roles <- c(roles, batch_settled_backend_role)
  }
  # The exact schedule build also contains the reviewed direct lifecycle and
  # settled-reference contracts. This permits one console for the whole run.
  if (any(roles %in% c(ordinary_roles, batch_settled_backend_role))) {
    roles <- c(roles, "rubric_batch_schedule_backend")
  }
  if (any(roles %in% c("ordinary_openai_batch_backend", "openai_rubric_batch_schedule_backend")) ||
      (!is.null(run) && batch_direct_responses(run) && batch_settled_backend_role %in% roles)) {
    roles <- c(roles, openai_wave_backend_role)
  }
  if (study_batch_backend_role %in% roles) roles <- c(roles, managed_study_backend_roles)
  pins <- lapply(unique(roles), read_backend_pin)
  unsupported <- function(detail) {
    batch_unsupported(paste0(detail, " Select the JudgmentLLM console from the reviewed ",
                             paste0("`", roles, "` ", collapse = "or "),
                             "wheel in `compatibility.json`."), run)
  }
  if (all(vapply(pins, is.null, logical(1)))) {
    unsupported("No reviewed JudgmentLLM pin is recorded for this operation.")
  }
  probe <- probe_backend_identity(backend, deadline)
  if (!identical(probe$status, 0L)) {
    unsupported("The selected JudgmentLLM console did not provide installed build identity.")
  }
  response <- tryCatch(jsonlite::parse_json(probe$stdout), error = function(e) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status", "artifacts", "data", "error")
  if (!result_has_fields(response, fields) || !identical(response$schema_version, 1L) ||
      !identical(response$command, "installed-identity") || !identical(response$status, "ok") ||
      !is.null(response$run_id) || !is.null(response$run_status) || !is.null(response$error) ||
      !live_object(response$artifacts) || length(response$artifacts)) {
    unsupported("The selected JudgmentLLM console returned an invalid installed identity envelope.")
  }
  identity <- response$data
  fields <- c("installed_identity_version", "package_version", "package_payload_sha256",
              "named_batch_audit_verification")
  if (!result_has_fields(identity, fields) || !identical(identity$installed_identity_version, 1L) ||
      !identical(identity$package_version, backend$version) ||
      !result_sha256(identity$package_payload_sha256)) {
    unsupported("The selected JudgmentLLM console returned incompatible installed identity metadata.")
  }
  if (!any(vapply(pins, function(pin) backend_identity_matches(identity, pin), logical(1)))) {
    unsupported("The selected JudgmentLLM build does not match the reviewed package payload fingerprint.")
  }
  if (!is.null(managed_backend_pin(identity))) {
    verify_managed_backend(backend, deadline = deadline)
  }
  verification <- identity$named_batch_audit_verification
  schema_error <- function() {
    unsupported(paste("The selected JudgmentLLM build does not support the named",
                      "audit protocol and schema required for this run."))
  }
  if (!result_has_fields(verification, c("schema_version", "audit_schema_versions")) ||
      !identical(verification$schema_version, 1L)) schema_error()
  schemas <- verification$audit_schema_versions
  if (!is.list(schemas) || !is.null(names(schemas)) ||
      !all(vapply(schemas, function(x) is.integer(x) && result_count(x) && x > 0L, logical(1))) ||
      anyDuplicated(schemas) || !any(vapply(schemas, identical, logical(1), audit_schema))) {
    schema_error()
  }
  invisible(identity)
}
