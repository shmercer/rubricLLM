#' Prepare and explicitly submit a native Batch run
#'
#' Prepare a saved run locally for OpenAI Responses, Anthropic Messages or
#' Gemini Developer. Use [scoring_status()] for local status. Submit when you
#' intend to send text to the provider and incur charges. Use
#' [collect_scoring_batch()] to read results from the original run.
#'
#' @param spec A typed [scoring_spec()] with
#'   `execution_spec(mode = "batch_native")`. Use schema 2 for
#'   `mock/synthetic` or schema 3 for a supported generative route.
#' @param run_dir Path to a new local directory whose parent exists.
#' @param run A prepared handle or the path to its original directory.
#' @param backend `NULL` for [rubricllm_backend()] discovery, an executable
#'   path, or a backend descriptor.
#' @param gemini_stream_result_file Logical. Current managed Gemini Developer
#'   preparation uses streamed result files by default. Select this option
#'   explicitly only when required by an earlier compatible preparation.
#' @param max_job_requests,max_job_input_bytes Optional positive whole-number
#'   targets for physical requests or encoded bytes per original job on the
#'   consolidated backend. Omit them for the backend defaults. The backend
#'   reports the effective limits and any earlier split in [scoring_status()].
#' @param queue_input_tokens,queue_utilization_percent Optional positive
#'   whole-number OpenAI Responses input-token queue allowance and utilization
#'   percentage (1 to 100).
#' @param automatic_retry Opt in to verified automatic retries on the saved
#'   ordinary managed native Batch run. Defaults to `FALSE`.
#' @param batch_capacity Optional list with `basis` (`"total"` or
#'   `"available"`) and positive whole-number `amount`. Messages uses
#'   physical requests. Responses and Gemini use estimated input tokens.
#'   Use the total limit or the available allowance for this saved run.
#'   Omit the list to rely on provider acceptance. Requires managed native
#'   Batch with cache off. Use one queue allowance.
#' @param mock_fixture Optional path to a synthetic CLI fixture. Supply it
#'   consistently across preparation and submission for `mock/synthetic`.
#' @param api_key Optional explicit key for submission. It is passed only in
#'   the selected route's child environment.
#' @param timeout Optional positive elapsed limit in seconds. For preparation
#'   and submission it includes discovery and local verification. Submission
#'   has no default overall elapsed limit. Its provider operation bounds still
#'   apply. When supplying a submission timeout, allow at least five seconds
#'   beyond `deadline_seconds` for startup and reporting.
#' @param deadline_seconds Positive finite JudgmentLLM submission deadline
#'   in seconds.
#' @param max_io_steps Positive whole number of JudgmentLLM submission I/O
#'   steps.
#' @param progress Logical scalar or `NULL`. The default reports progress in
#'   interactive R and RStudio. Set `TRUE` in scripts or `FALSE` to stay quiet.
#' @return A [rubricllm_run][read_scoring_run] handle. `outcome` is
#'   `"prepared"` after a local seal, `"submitted"` after acceptance of all
#'   jobs, or `"partial"` when the CLI reports unresolved or unsuccessful
#'   work. `batch$summary` carries the CLI counts, and `batch$accepted_jobs`
#'   lists the original accepted shard, submission and remote job IDs.
#'   R verifies those IDs through the offline create proof for ordinary
#'   direct Haiku and Sonnet and ordinary single-job Luna and Terra Responses
#'   Batch. Original Responses and Messages waves read acceptances from the
#'   backend's wave response. Other routes use the public provenance export.
#'   Ordinary single-job Messages and Responses Batch keep
#'   `batch$create_receipt` with the original acknowledgment. Direct Haiku and
#'   ordinary single-job Responses also save `batch$create_proof_sha256`.
#'   Historical Haiku receipts record
#'   `batch$accepted_bundle_id`. Reopen the handle in a fresh R
#'   session with [read_scoring_run()] and inspect current local counts with
#'   [scoring_status()].
#'
#'   Managed preparation can attach an advisory storage estimate as the
#'   `storage_estimate` attribute. A forecast shortage emits an informational
#'   message. If a write fails, free space at the reported location and
#'   continue collection with the original saved run.
#' @details The consolidated JudgmentLLM build supports ordinary Responses,
#'   Messages and Gemini Developer Batch. Preparation uses the same
#'   public steps for one job and several jobs. JudgmentLLM partitions the
#'   sealed input and reports the effective limits in local status.
#'   Submit uses the normally configured provider key. The saved preparation
#'   seal identifies the original work. Choose a writable local project directory
#'   for managed preparation. An unsupported location raises
#'   `rubricllm_managed_storage_unsupported` with the backend's storage advice.
#'
#'   Preparation stages the typed configuration and freezes the work
#'   locally. R records a unique run ID before starting JudgmentLLM. If the
#'   preparation response is lost, [scoring_status()] checks that exact ID
#'   locally and can save the verified preparation receipt. Reopen the store
#'   with [read_scoring_run()] to see the recovered handle. The backend
#'   can report its local seal as `run_status = "submitted"` even when
#'   `batch$summary$accepted_jobs` is zero. Keep the store and original
#'   inputs. Submit is the step that can send data and incur charges.
#'   With [rubric_responses()] input, preparation writes `responses.jsonl`
#'   inside the new run directory and references it from `scoring.json`.
#'   Keep this file with the store for recovery. It contains the response IDs
#'   and text in their original order. Additional columns stay in R.
#'
#'   The individual pins below describe historical Batch preparations.
#'   Those reviewed backends support preparation and submit for the synthetic
#'   mock, OpenAI generative Batch and ordinary Haiku and Sonnet Messages routes.
#'   Use the `ordinary_anthropic_batch_backend` or
#'   `anthropic_batch_retry_backend` wheel in `compatibility.json`
#'   or `rubric_batch_schedule_backend` for Claude Haiku 5.5 and Sonnet 5.5
#'   with native schema and cache off.
#'   Grouped and independent scoring support one shard of up to 128 members
#'   and 100,000 request bytes, with an explicit cap of at most 8,192 tokens
#'   per member. Haiku accepts optional `low`, `medium`, `high`, `xhigh` or
#'   `max` effort and `adaptive` mode. All three explanation orders are supported.
#'   JudgmentLLM verifies the original sealed requests. Configure a
#'   workspace-scoped Anthropic key. The original single-member independent
#'   score-only Haiku case with omitted reasoning and a cap of at most 2,048
#'   tokens also supports the reviewed `ordinary_haiku_batch_backend` wheel.
#'   For ordinary `gpt-6-luna` and `gpt-6.1-terra` Responses Batch, use
#'   the `ordinary_openai_batch_backend` or `rubric_batch_schedule_backend`
#'   wheel from `compatibility.json`.
#'   Use strict native JSON Schema, cache off, an explicit output cap and
#'   omitted sampling controls. JudgmentLLM validates the original shard.
#'   Submission allows at most 30 seconds and 1,024 I/O steps. If either
#'   bound is exceeded, correct it and submit from the same prepared store.
#'   Configure `OPENAI_API_KEY` in the R session and call submit once.
#'   For Gemini Developer `gemini-3.5-flash-lite` and `gemini-3.8-flash`,
#'   use the `gemini_batch_preparation_proof_backend` wheel and native JSON Schema
#'   with cache off and omitted sampling controls. Leave `effort` unset for
#'   provider-default thinking, or set `generation_spec(effort = ...)` to
#'   `"low"`, `"medium"` or `"high"`. Flash-Lite also accepts `"minimal"`.
#'   Explicit defaults (`"minimal"` for Flash-Lite and `"medium"` for Flash)
#'   are distinct from omission. With explanations enabled, use
#'   `"together"`, `"scores_first"` or `"explanations_first"`. This controls
#'   the rendered instructions and schema order.
#'   Native preparation with the reviewed wheel seals V16 execution intent
#'   offline. Before claiming submission, JudgmentLLM verifies the original
#'   configuration, inputs and seal without credentials. If these have
#'   changed, use a fresh preparation for the updated inputs. The earlier
#'   Gemini wheels remain available for collecting their accepted jobs.
#'   Earlier offline-only Gemini seals remain local. For the eligible V16
#'   preparation described above, submit uses the configured
#'   `GOOGLE_API_KEY` or `GEMINI_API_KEY` source (or an explicit `api_key`)
#'   and can create one job of at most 16 members. Use the same source and
#'   value for collection. A missing or malformed key is reported before
#'   claiming the prepared run; configure it and submit the same store. An
#'   existing claim is never removed merely because no wire call was observed.
#'   Once a submission is claimed, an uncertain operation is never resent. The
#'   original store and sources must remain available.
#'   V16 allows a 64 KiB aggregate result File. Use
#'   `gemini_stream_result_file = TRUE` for a new V19 preparation and
#'   [collect_scoring_batch()] for original-job collection and download continuation.
#'   Provider order adherence, performance on larger datasets and actual costs
#'   remain unverified.
#'   Other Anthropic Messages scope supports local preparation and status. Unsupported
#'   routes or operations raise `rubricllm_scoring_batch_unsupported`.
#'   JudgmentLLM validates the exact model and requested features.
#'
#'   Submission validates its bounds and the preparation seal before claiming
#'   the store and launching the CLI. Each
#'   store admits one submit invocation through R. A timeout, interrupt, or
#'   missing acknowledgment can leave its outcome unknown. A subsequent
#'   submit raises `rubricllm_batch_submission_state_error`. Use status to
#'   inspect the original store. Preserve any unresolved operations as
#'   reported by the backend. A partial handle can include accepted jobs.
#'   For managed Responses, use [collect_scoring_batch()] with a bounded
#'   `wait_seconds` and `advance_waves = TRUE` to continue an eligible first
#'   original on the same store after a pre-dispatch failure or retained upload.
#'   For ordinary Responses, Haiku and Sonnet, [collect_scoring_batch()] can
#'   recover a verified acknowledgment that JudgmentLLM committed before R stopped.
#'   The command never waits for scoring results.
#'
#'   Backend errors after staging include the run handle.
#'
#'   For historical multi-job Responses, use the pinned
#'   `openai_expanded_original_wave_backend` wheel (JudgmentLLM #274) for
#'   expanded original jobs. The backend seals up to 512 physical requests
#'   or 32 MiB of encoded input per job, subject to its token budget. Earlier
#'   pins include `ordinary_openai_multi_job_backend`. Preparation seals the jobs in
#'   order. Submit starts one wave. The returned handle includes
#'   `batch$original_jobs` and the verified receipts available at that point.
#'   The original R store retains the preparation and submit claim. After
#'   reopening, get current job states and receipts from [scoring_status()].
#'   [resume_scoring_batch()] explicitly advances eligible work.
#'   With the `anthropic_original_wave_wait_backend` wheel, full-capture
#'   native Haiku 5.5 and Sonnet 5.5 Messages rubric runs use the same
#'   workflow. JudgmentLLM automatically seals up to 32 original jobs.
#'   Use cache off and an explicit output cap of at most 8,192 tokens.
#'   Select `anthropic_verified_original_wave_wait_backend` for the verified
#'   Messages wave release workflow or `anthropic_retry_wait_backend` to
#'   wait and advance an already registered multi-job Messages retry.
#'   Select `anthropic_large_input_original_wave_backend` (JudgmentLLM #276)
#'   for original waves with up to 512 physical requests and 32 MiB of encoded
#'   create input per job. This role supports original collection, advancement
#'   and coverage. Use the earlier retry roles with their supported seals.
#'   The earlier verified release and retry wait wheels and the
#'   `anthropic_expanded_original_wave_backend` wheel support up to 512
#'   physical requests and 4 MiB of encoded input per job, including runs with
#'   one expanded job. Results stream with a 64 KiB record limit and a
#'   32 MiB source limit per job. Historical wave seals support up to 128
#'   physical requests, 100,000 input bytes and 8 MiB of results per job.
#'   For ordinary single-job Responses and Messages, R saves the create
#'   acknowledgment before verifying the accepted job identity. Batch status
#'   is a credential-free local snapshot.
#' @seealso [scoring_status()], [scoring_spec()]
#' @export
prepare_scoring_batch <- function(spec, run_dir = NULL, backend = NULL, mock_fixture = NULL,
                                  gemini_stream_result_file = FALSE, max_job_requests = NULL,
                                  max_job_input_bytes = NULL, queue_input_tokens = NULL,
                                  queue_utilization_percent = NULL, timeout = NULL,
                                  batch_capacity = NULL, progress = NULL, automatic_retry = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (!live_flag(automatic_retry)) stop("`automatic_retry` must be TRUE or FALSE.", call. = FALSE)
  deadline <- if (!is.null(timeout)) scoring_deadline(timeout)
  report_progress <- scoring_work_progress(progress, "Batch preparation")
  if (!live_flag(gemini_stream_result_file)) {
    stop("`gemini_stream_result_file` must be TRUE or FALSE.", call. = FALSE)
  }
  wire <- scoring_wire(spec, rebase = TRUE)
  if (!identical(wire$execution$mode, "batch_native") ||
      !batch_route(wire) ||
      !identical(wire$schema_version, if (wire$provider == "mock") 2L else 3L)) {
    batch_unsupported("Native Batch requires a supported rubric route and an explicit batch_native mode. Mock Batch requires schema version 2.")
  }
  fixture <- live_fixture_args(wire, mock_fixture)
  options <- batch_study_options(max_job_requests, max_job_input_bytes,
                                 queue_input_tokens, queue_utilization_percent)
  if (wire$provider != "openai" &&
      (!is.null(queue_input_tokens) || !is.null(queue_utilization_percent))) {
    batch_unsupported("Input-token queue overrides apply to OpenAI Responses Batch.")
  }
  if (!is.null(batch_capacity) &&
      (!is.list(batch_capacity) || length(batch_capacity) != 2L ||
       !setequal(names(batch_capacity), c("basis", "amount")) ||
       !result_string(batch_capacity$basis) ||
       !batch_capacity$basis %in% c("total", "available") ||
       !result_count(batch_capacity$amount) || batch_capacity$amount < 1 ||
       batch_capacity$amount > 2^53 - 1)) {
    stop("`batch_capacity` needs basis 'total' or 'available' and a positive whole-number amount.",
         call. = FALSE)
  }
  if (!is.null(batch_capacity) &&
      (!is.null(queue_input_tokens) || !is.null(queue_utilization_percent))) {
    batch_unsupported("Use batch_capacity with managed native Batch and omit the separate queue options.")
  }
  run_dir <- scoring_study_location(run_dir)
  original_backend <- backend
  project <- if (original_scoring_route(wire) && identical(wire$prompt$structured_output, "native")) {
    scoring_project_location(run_dir, backend, TRUE, deadline, batch = TRUE, allow_ordinary = function(selected) {
      !automatic_retry && is.null(batch_capacity) &&
        !identical(wire$execution$cache_policy, "explicit") &&
        scoring_ordinary_backend_identity(selected, deadline)
    })
  }
  fresh_project <- !is.null(project$selection)
  authored_wire <- wire
  if (!is.null(project) && !fresh_project) {
    run_dir <- project$location$workspace
    backend <- project$backend$executable
    lock <- scoring_preparation_lock(run_dir, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  if (fresh_project) backend <- project$backend$executable
  if (!is.null(project) && !fresh_project) wire <- scoring_snapshot_project_sources(wire, run_dir,
    retain = !file.exists(file.path(run_dir, "scoring-study.json")))
  study_options <- list(automatic_retry, gemini_stream_result_file, max_job_requests,
                        max_job_input_bytes, queue_input_tokens, queue_utilization_percent,
                        batch_capacity)
  fingerprint <- scoring_study_fingerprint(wire, study_options)
  reused_storage <- !is.null(project) && !fresh_project && scoring_recover_unstarted_stage(
    run_dir, project$backend, fingerprint, deadline)
  pending <- NULL
  if (!fresh_project && dir.exists(run_dir) && !reused_storage) {
    original <- scoring_matching_study(run_dir, wire, study_options, original_backend)
    if (is.null(original$batch)) {
      pending <- tryCatch({
        scoring_batch_status(original, original_backend, deadline = deadline)
        NULL
      }, rubricllm_backend_command_error = function(e) {
        if (is.null(project) || isTRUE(project$existing_only) || !identical(e$category, "not_found") ||
            !identical(original$outcome, "unknown") || file.exists(batch_submit_claim(original))) stop(e)
        scoring_verify_staged_configuration(original)
        original
      })
      if (is.null(pending)) original <- read_scoring_run(run_dir, original_backend)
    }
    if (is.null(pending)) return(scoring_publish_project(project, original, deadline))
  }
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  native <- original_scoring_route(wire) && identical(wire$prompt$structured_output, "native")
  backend <- if (native) {
    ordinary_scoring_backend(backend, deadline)
  } else if (is.null(deadline)) rubricllm_backend(backend) else discover_scoring_backend(backend, deadline = deadline)
  features <- if (native) {
    backend_ordinary_capabilities(backend, deadline)
  }
  ordinary <- "ordinary-native-batch" %in% features
  eligible <- batch_study_route(wire, ordinary = ordinary) &&
    identical(wire$prompt$structured_output, "native")
  managed <- if (eligible) backend$managed %||% managed_backend_for_run(backend, deadline = deadline)
  study <- eligible && (!is.null(managed) || common_study_backend(backend, deadline))
  if (automatic_retry) {
    if (!study || is.null(managed) || !scoring_progress_capability(
      backend, "managed-native-batch-retry-v1", deadline
    )) batch_unsupported("Automatic retry requires a retry-capable ordinary managed native Batch backend.")
    wire$execution$automatic_retry <- TRUE
  }

  explicit <- identical(wire$execution$cache_policy, "explicit")
  ordinary_cache <- ordinary && !is.null(managed) &&
    backend_ordinary_cache_feature(wire$provider, "batch") %in% features
  if (!is.null(batch_capacity)) {
    if (is.null(managed) || (explicit && !ordinary_cache)) {
      batch_unsupported("Use batch_capacity with managed native Batch and omit the separate queue options.")
    }
    wire$execution$batch_capacity <- batch_capacity
  }
  if (explicit && !ordinary_cache && (!wire$provider %in% c("openai", "anthropic") ||
      is.null(managed) ||
      !backend_identity_matches(managed, read_backend_pin(managed_study_backend_role)))) {
    batch_unsupported("Explicit caching requires the verified managed Responses or Messages backend for offline preparation.")
  }
  timeout <- timeout %||% if (study) Inf else 30
  if (length(options)) {
    if (!batch_study_route(wire, ordinary = ordinary) ||
        (wire$provider == "gemini" && !batch_gemini_native_spec(wire, ordinary = ordinary))) {
      batch_unsupported("Job sizing requires ordinary Responses, Messages or native Gemini Developer Batch.")
    }
    check_named_batch_audit_backend(backend, 4L, NULL, study_batch_backend_role)
  }
  stream <- gemini_stream_result_file && !study
  if (gemini_stream_result_file && study && !batch_gemini_native_spec(wire, ordinary = ordinary)) {
    batch_unsupported("Streamed result Files require native JSON Schema scoring on Gemini Developer Batch.")
  }
  # The public sizing flag opts small Responses preparations into the same
  # durable wave lifecycle as larger runs. Other routes do this by default.
  if (study && identical(wire$provider, "openai") && !length(options) &&
      identical(wire$prompt$structured_output, "native") && identical(wire$capture, "full") &&
      (wire$execution$cache_policy %||% "off") %in% c("off", "explicit") &&
      !is.null(wire$generation$max_output_tokens) && is.null(wire$generation$temperature) &&
      is.null(wire$generation$top_p)) {
    options <- c("--max-job-requests", "5000")
  }
  if (stream && !batch_gemini_native_spec(wire, ordinary = ordinary)) {
    batch_unsupported("Streamed result Files require native JSON Schema scoring on Gemini Developer Batch.")
  }
  gemini <- !study && (stream || batch_gemini_prepare_remote(wire, backend))
  roles <- if (stream) gemini_batch_stream_role else ordinary_gemini_batch_roles
  if (gemini) check_named_batch_audit_backend(backend, 4L, NULL, roles)
  if (!is.null(report_progress)) report_progress("Staging scoring inputs")
  run_id <- project$location$admitted_run_id %||% new_scoring_run_id()
  batch_options <- c(options, if (gemini) "--enable-remote",
                     if (stream) "--gemini-stream-result-file")
  if (fresh_project) {
    project <- scoring_reserve_validated_batch(project, wire, run_id, batch_options, deadline)
    run_dir <- project$location$workspace
    lock <- scoring_preparation_lock(run_dir, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
    if (file.exists(run_dir)) stop("The original is already being prepared. Reopen the same project.", call. = FALSE)
    execution <- wire$execution
    wire <- scoring_snapshot_project_sources(authored_wire, run_dir)
    fingerprint <- scoring_study_fingerprint(wire, study_options)
    wire$execution <- execution
  }
  run <- pending %||% stage_scoring_run(wire, run_dir, backend, run_id = run_id,
                                      managed = managed, progress = report_progress,
                                      deadline = deadline, study_fingerprint = fingerprint,
                                      reused_storage = reused_storage, project = project)
  if (gemini && !dir.create(batch_gemini_marker(run, stream), mode = "0700", showWarnings = FALSE)) {
    stop(errorCondition("Could not record the Gemini preparation route.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  remaining <- min(timeout, scoring_remaining_time(deadline, run))
  response <- batch_call("prepare", run, backend,
                         c("--config", file.path(run$store, "scoring.json"), fixture, batch_options),
                         timeout = remaining, deadline = deadline,
                         progress = progress, reporter = report_progress)
  if (response$status == "error") {
    if (is.null(response$run_id)) run <- save_batch_handle(run, response, "prepared")
    batch_command_error(response, run)
  }
  if (response$status != "ok") batch_protocol_error("batch prepare", run)
  if (!batch_without_submissions(response$data$batch)) batch_protocol_error("batch prepare", run)
  prepared <- save_batch_preparation(run, response, backend, explicit = explicit,
                                     ordinary_cache = ordinary_cache)
  if (stream && !batch_gemini_stream_run(prepared)) batch_protocol_error("batch prepare", run)
  estimate <- response$data$storage_estimate
  scoring_storage_advisory(estimate)
  if (!is.null(estimate)) attr(prepared, "storage_estimate") <- estimate
  if (!is.null(report_progress)) report_progress("Preparation sealed")
  scoring_publish_project(project, prepared, deadline)
}

#' @rdname prepare_scoring_batch
#' @export
submit_scoring_batch <- function(run, backend = NULL, api_key = NULL, timeout = NULL,
                                 mock_fixture = NULL, deadline_seconds = 30, max_io_steps = 1024L,
                                 progress = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  deadline <- scoring_deadline(timeout)
  report_progress <- scoring_work_progress(progress, "Batch submission")
  if (!is.null(report_progress)) report_progress("Checking the saved run and original jobs")
  run <- scoring_saved_handle(run, backend)
  batch_require_qualified_cache(run)
  if (!batch_execution_route(run)) {
    batch_unsupported("This run's route has no supported native Batch submission on the pinned backend.", run)
  }
  if (run$outcome != "prepared") batch_submission_state_error(run)
  bounds <- batch_submit_bounds(timeout, deadline_seconds, max_io_steps)
  fixture <- live_fixture_args(run, mock_fixture)
  backend <- scoring_run_backend(run, backend, deadline)
  anthropic <- batch_ordinary_anthropic(run)
  waves <- batch_original_waves(run)
  study <- batch_study_waves(run)
  gemini <- batch_gemini_route(run) && !study
  if (gemini) check_gemini_batch_run(run, backend, submitting = TRUE, deadline = deadline)
  if (batch_ordinary_sonnet(run) && !waves) {
    check_named_batch_audit_backend(backend, 3L, run, anthropic_direct_batch_roles(run$model), deadline)
  }
  legacy_haiku <- FALSE
  if (anthropic) {
    if (!identical(batch_manifest_digest(run$batch$manifest, run), run$batch$manifest_sha256)) {
      batch_protocol_error("Batch manifest", run)
    }
    if (!waves) legacy_haiku <- check_anthropic_batch_scope(run)
    if (batch_ordinary_haiku(run) && !waves && !legacy_haiku) {
      check_named_batch_audit_backend(backend, 3L, run, anthropic_direct_batch_roles(run$model), deadline)
    }
    if (!study && (deadline_seconds > 30 || max_io_steps > 1024L)) {
      batch_unsupported("Ordinary Anthropic Batch allows at most 30 seconds and 1,024 I/O steps for submission.", run)
    }
  }
  if (!is.null(report_progress)) report_progress("Checking the original preparation")
  status <- scoring_batch_status(run, backend, checked = TRUE, deadline = deadline)
  batch <- status$data$batch
  if (batch$jobs == 0L || batch$local_stop || batch$cancel_all ||
      !batch_without_submissions(batch) || batch$conflicts > 0L) batch_submission_state_error(run)

  config <- file.path(run$store, "scoring.json")
  if (!waves && !isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file")) {
    stop(errorCondition("Submission requires the original scoring.json in the run directory.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  openai <- !waves && batch_openai_native_config(run, config)
  if (openai || (batch_openai_waves(run) && !study)) {
    if (deadline_seconds > 30 || max_io_steps > 1024L) {
      batch_unsupported("Ordinary Responses Batch allows at most 30 seconds and 1,024 I/O steps for submission.", run)
    }
    if (openai) check_named_batch_audit_backend(backend, 2L, run, "ordinary_openai_batch_backend", deadline)
  }
  if (gemini) check_gemini_batch_preparation(run, backend, config, deadline)
  provider <- if (run$provider != "mock") run$provider
  env <- if (!is.null(provider) || !is.null(api_key)) backend_credential_env(provider, api_key)
  if (gemini) check_gemini_configured_credential(run, backend, env, deadline)
  keys <- backend_key_variables[[provider %||% "mock"]]
  if (waves && !any(nzchar(unlist(as.list(env)[keys])))) {
    provider_name <- switch(provider, anthropic = "Anthropic", gemini = "Gemini Developer", "OpenAI")
    stop(errorCondition(paste0("Configure the ", provider_name, " key before submitting this prepared run."),
                        class = "rubricllm_backend_command_error", command = "batch submit",
                        category = "validation", run = run))
  }
  scoring_remaining_time(deadline, run)
  # The directory is an atomic, permanent claim on this R receipt. It
  # survives process loss and excludes concurrent R submitters.
  if (!dir.create(batch_submit_claim(run), mode = "0700", showWarnings = FALSE)) {
    batch_submission_state_error(run)
  }
  # Persist the proof-required route before the child can send anything.
  if (openai && !dir.create(batch_openai_claim(run), mode = "0700", showWarnings = FALSE)) {
    stop(errorCondition("Could not save the original Responses Batch submission claim.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  run$outcome <- "unknown"
  run$exit_status <- NULL
  run$batch[c("summary", "accepted_jobs")] <- list(NULL, NULL)
  if (study && missing(max_io_steps)) bounds <- utils::head(bounds, -2L)
  if (study && missing(deadline_seconds)) bounds <- bounds[!seq_along(bounds) %in% 1:2]
  response <- batch_call("submit", run, backend, c(if (!waves) c("--config", config), bounds, fixture,
                           if (study) study_batch_remote_args(run),
                           if (gemini) c("--gemini-developer-seal", run$batch$manifest_sha256)),
                         api_key = api_key, env = env, timeout = timeout %||% Inf, deadline = deadline,
                         progress = progress, reporter = report_progress)
  batch <- response$data[["batch"]]
  if (!study && response$status == "ok" &&
      (batch$jobs == 0L || batch$accepted_jobs != batch$jobs || batch$unresolved_operations > 0L)) {
    batch_protocol_error("batch submit", run)
  }
  if (waves) {
    if (response$status == "error") batch_command_error(response, run)
    run <- batch_wave_run_view(run, response, "submitted")
    if (!is.null(report_progress)) report_progress("Original job state saved")
    return(run)
  }
  # Save the acknowledgment before asking the local exporter for identities.
  run$batch["summary"] <- list(batch)
  if (!is.null(batch) && batch$accepted_jobs == 0L) run$batch$accepted_jobs <- list()
  if ((anthropic || openai) && !is.null(batch) && batch$accepted_jobs > 0L) {
    receipt <- response$data[["create_receipt"]]
    valid_receipt <- if (openai) openai_create_receipt else anthropic_create_receipt
    if (batch$accepted_jobs != 1L || !valid_receipt(receipt) ||
        !identical(response$data[["source_manifest_sha256"]], run$batch$manifest_sha256)) {
      batch_protocol_error("batch submit", run, attr(response, "exit_status"))
    }
    run$batch$create_receipt <- receipt
  }
  run <- save_batch_handle(run, response, "submitted")
  if (!is.null(batch) && batch$accepted_jobs > 0L) {
    if (legacy_haiku) {
      run <- bind_haiku_batch_jobs(run, backend)
    } else {
      if (openai || anthropic) {
        proof <- batch_create_proof(run, backend, valid_receipt, deadline)
        run$batch$accepted_jobs <- proof$jobs
        if (openai || batch_ordinary_haiku(run)) run$batch$create_proof_sha256 <- proof$sha256
      } else {
        run$batch$accepted_jobs <- batch_accepted_jobs(run, backend, deadline)
      }
      write_live_handle(run, file.path(run$store, "run-handle.json"))
    }
  }
  if (response$status == "error") batch_command_error(response, run)
  if (!is.null(report_progress)) report_progress("Submission status saved")
  run
}

batch_submit_bounds <- function(timeout, deadline_seconds, max_io_steps) {
  if (!is.null(timeout)) live_timeout(timeout)
  if (!result_number(deadline_seconds) || is.complex(deadline_seconds) || deadline_seconds <= 0) {
    stop("`deadline_seconds` must be a positive finite number of seconds.", call. = FALSE)
  }
  if (!is.null(timeout) && timeout - deadline_seconds < 5) {
    stop("`timeout` must allow at least five seconds beyond `deadline_seconds`.", call. = FALSE)
  }
  if (is.complex(max_io_steps) || !result_count(max_io_steps) || max_io_steps == 0) {
    stop("`max_io_steps` must be a positive whole number.", call. = FALSE)
  }
  c("--deadline-seconds", trimws(formatC(deadline_seconds, format = "g", digits = 17, decimal.mark = ".")),
    "--max-io-steps", formatC(max_io_steps, format = "f", digits = 0, decimal.mark = "."))
}

batch_require_qualified_cache <- function(run) {
  if (isTRUE(run$batch[["offline_explicit_cache"]])) {
    batch_unsupported("This explicit-cache Batch is prepared locally. Provider operations require separate qualification.", run)
  }
}

batch_without_submissions <- function(batch) {
  batch$accepted_jobs == 0L && batch$unresolved_operations == 0L
}

batch_route <- function(run) {
  endpoint <- switch(run$provider, mock = "synthetic", openai = c("responses", "chat.completions"),
                     anthropic = "messages", gemini = "models.generate_content")
  run$endpoint %in% endpoint
}

batch_execution_route <- function(run) {
  identical(run$mode, "batch_native") && batch_route(run) &&
    ((batch_study_waves(run) && batch_study_route(run)) || run$provider %in% c("mock", "openai") ||
       batch_ordinary_anthropic(run) || batch_gemini_route(run))
}

batch_unsupported <- function(message, run = NULL) {
  stop(errorCondition(message, class = "rubricllm_scoring_batch_unsupported",
                      category = "unsupported_capability", run = run))
}

batch_submit_claim <- function(run) file.path(run$store, ".batch-submit-attempted")

batch_preparation_path <- function(run) file.path(run$store, ".batch-preparation.json")

batch_submission_state_error <- function(run) {
  stop(errorCondition("This Batch store cannot start a submission. Inspect the original store with scoring_status().",
                      class = "rubricllm_batch_submission_state_error", run = run))
}

scoring_batch_status <- function(run, backend, checked = FALSE, replay = FALSE,
                                 collect_only = FALSE, original_job_offset = 0L, deadline = NULL) {
  replay_backend <- FALSE
  if (is.null(run$run_id)) {
    stop(errorCondition("Batch status requires the original run ID in the saved receipt.",
                        class = "rubricllm_run_identity_error", run = run))
  }
  if (!checked) {
    backend <- scoring_run_backend(run, backend)
    if (batch_gemini_stream_run(run)) {
      check_named_batch_audit_backend(backend, 4L, run, gemini_batch_stream_role)
    }
  }
  if (batch_study_waves(run)) {
    check_study_batch_backend(run, backend, deadline = deadline)
    return(batch_study_status(run, backend, original_job_offset, deadline))
  }
  if (original_job_offset != 0L) batch_unsupported("Job paging requires a study Batch run.", run)
  if (batch_openai_waves(run)) {
    replay_role <- if (replay) openai_original_replay_role(run)
    roles <- if (dir.exists(openai_retry_directory(run))) openai_wave_retry_backend_role else
      c(openai_original_wave_backend_role, replay_role)
    identity <- check_named_batch_audit_backend(backend, 2L, run, roles, deadline)
    replay_backend <- length(replay_role) && backend_identity_matches(identity, read_backend_pin(replay_role))
  }
  retry_wait_backend <- FALSE
  if (batch_anthropic_waves(run)) {
    identity <- check_anthropic_wave_backend(run, backend, reading = collect_only, deadline = deadline)
    retry_wait_backend <- collect_only &&
      backend_identity_matches(identity, read_backend_pin(anthropic_large_input_retry_wait_role))
  }
  response <- batch_call("status", run, backend, deadline = deadline)
  if (response$status == "error") batch_command_error(response, run)
  if (retry_wait_backend) check_anthropic_large_retry_jobs(run, response$data$batch$jobs)
  if (replay_backend && (response$data$batch$accepted_jobs < 1L ||
                         response$data$batch$jobs != length(run$batch$original_shards))) {
    batch_unsupported("Slow output replay requires an accepted original multi-job Batch without follow-up jobs.", run)
  }
  if (is.null(run$batch) && !file.exists(batch_submit_claim(run)) &&
      batch_without_submissions(response$data$batch)) {
    save_batch_preparation(run, response, backend)
  }
  response
}

batch_call <- function(action, run, backend, extra = character(), api_key = NULL, env = NULL,
                        timeout = if (batch_study_waves(run) &&
                          action %in% c("provenance", "rubric-schedule", "terminal-outcomes", "retry")) 3600 else 30,
                        progress = NULL, max_output_bytes = 1048576L, reporter = NULL, deadline = NULL) {
  refresh <- action == "haiku_refresh"
  command <- switch(action, provenance = c("results", "provenance"),
                    haiku_refresh = c("batch", "status"), c("batch", action))
  if (refresh) extra <- c("--refresh", "--max-polls", "1", extra)
  name <- paste(command, collapse = " ")
  retry_dispatch <- action == "retry" && !any(c("--inspect", "--action=outcome") %in% extra)
  phase <- switch(action, prepare = "Preparing the original requests",
                  submit = "Sending eligible original jobs and saving receipts",
                  resume = "Reconciling or advancing eligible original jobs",
                  provenance = "Checking or publishing the verified Batch audit",
                  retry = if (retry_dispatch) "Processing the saved retry" else "Checking retry evidence")
  if (!is.null(reporter)) reporter(phase)
  process <- tryCatch({
    if (action == "collect") backend <- batch_wait_backend(run, backend, extra, progress)
    stream <- (action == "collect" && isTRUE(backend$progress)) ||
      (retry_dispatch && isTRUE(progress)) ||
      (action == "prepare" && !is.null(reporter) && batch_study_route(run) &&
       !is.null(run$managed_backend_payload_sha256))
    args <- c(command, "--run", run$run_id, "--store", run$store, extra, "--json",
              if (stream) "--progress-jsonl")
    stderr_callback <- if (stream) {
      batch_progress_reader(if (retry_dispatch &&
                                (isTRUE(backend$openai_partitioned_retry) ||
                                 isTRUE(backend$anthropic_partitioned_retry))) {
        function(bytes) render_batch_retry_progress(bytes, partitioned = TRUE)
      } else if (retry_dispatch) render_batch_retry_progress else render_batch_progress)
    }
    if ((refresh || retry_dispatch || action %in% c("submit", "collect", "resume", "cancel")) &&
        run$provider != "mock") {
      run_backend_credential_process(backend$executable, args, run$provider, api_key,
                                     timeout = timeout,
                                     env = env %||% backend_credential_env(run$provider, api_key),
                                     stderr_callback = stderr_callback, on_poll = reporter, deadline = deadline,
                                     check_configured = retry_dispatch || batch_original_waves(run))
    } else {
      run_backend_process(backend$executable, args, timeout = timeout,
                          max_output_bytes = max_output_bytes, stderr_callback = stderr_callback,
                          on_poll = reporter, deadline = deadline)
    }
  },
    rubricllm_backend_process_error = function(e) {
      e$command <- name
      e$run <- run
      stop(e)
    },
    interrupt = function(e) {
      message <- if (retry_dispatch) {
        "The Batch retry was interrupted. Repeat the same retry call from the saved run."
      } else "The Batch operation was interrupted. Inspect the original store."
      stop(errorCondition(message,
                          class = c("rubricllm_scoring_interrupted", "interrupt"),
                          command = name, run = run))
    }
  )
  response <- batch_response(process, name, run, refresh = refresh,
                             retry_inspect = action == "retry" && "--inspect" %in% extra,
                             managed_retry = action == "retry" && any(startsWith(extra, "--action=")))
  attr(response, "backend_version") <- backend$version
  attr(response, "exit_status") <- process$status
  response
}

# The proof is issued offline by the same pinned console that owns collection.
batch_create_proof <- function(run, backend, valid_receipt, deadline = NULL) {
  saved_sha256 <- run$batch$create_proof_sha256
  response <- batch_call("create-proof", run, backend,
                         c("--manifest-sha256", run$batch$manifest_sha256,
                           if (!is.null(saved_sha256)) c("--expected-create-proof-sha256", saved_sha256)),
                         deadline = deadline)
  if (response$status == "error") batch_command_error(response, run)
  invalid <- function() batch_protocol_error("batch create-proof", run, attr(response, "exit_status"))
  mismatch <- function() {
    stop(errorCondition(paste("Batch verification requires the verified original create receipt",
                              "and job identities. Inspect the original store with scoring_status()."),
                        class = "rubricllm_run_identity_error", run = run))
  }
  proof <- response$data
  fields <- c("proof_version", "source_manifest_sha256", "state", "acceptance", "create_proof_sha256")
  if (!identical(response$run_id, run$run_id) || !result_has_fields(proof, fields) ||
      !identical(proof$proof_version, 1L) ||
      !result_sha256(proof$source_manifest_sha256) ||
      !credential_choice(proof$state, c("accepted", "unresolved", "mismatch"))) invalid()
  if (proof$state != "accepted") {
    if (!is.null(proof$acceptance) || !is.null(proof$create_proof_sha256)) invalid()
    mismatch()
  }

  accepted <- proof$acceptance
  fields <- c("schema_version", "run_id", "source_manifest_sha256", "shard_id",
              "submission_id", "create_receipt")
  if (!result_has_fields(accepted, fields) || !identical(accepted$schema_version, 1L) ||
      !identical(proof$source_manifest_sha256, run$batch$manifest_sha256) ||
      !identical(accepted$source_manifest_sha256, run$batch$manifest_sha256) ||
      !identical(accepted$run_id, run$run_id) ||
      !result_sha256(proof$create_proof_sha256) ||
      !valid_receipt(accepted$create_receipt) ||
      !identical(accepted$submission_id, accepted$create_receipt$instance_id)) invalid()

  receipt <- accepted$create_receipt
  jobs <- list(list(shard_id = accepted$shard_id, submission_id = accepted$submission_id,
                    remote_id = receipt$remote_id))
  if (!batch_job_identities(jobs)) invalid()
  saved <- run$batch$create_receipt
  if ((!is.null(saved_sha256) && !identical(proof$create_proof_sha256, saved_sha256)) ||
      (!is.null(saved) && !identical(receipt[names(saved)], saved)) ||
      (length(run$batch$accepted_jobs) && !identical(jobs, run$batch$accepted_jobs))) mismatch()
  list(receipt = saved %||% receipt, jobs = jobs, sha256 = proof$create_proof_sha256)
}

batch_response <- function(process, command, run, refresh = FALSE, retry_inspect = FALSE,
                           managed_retry = FALSE) {
  invalid <- function() batch_protocol_error(command, run, process$status)
  response <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status", "artifacts", "data", "error")
  outcome <- live_exit_outcome(process$status)
  retry <- command == "batch retry"
  # #287 dispatches terminal-outcomes but labels its envelope "batch".
  reported_command <- if (command == "batch terminal-outcomes") "batch" else command
  partial_commands <- c("batch submit", "batch collect", "batch resume", "batch retry", "batch cancel", "batch stop",
                        if (batch_study_waves(run)) "batch status")
  if (is.null(outcome) || outcome == "unknown" ||
      !result_has_fields(response, fields) || !identical(response$schema_version, 1L) ||
      !identical(response$command, reported_command) ||
      !identical(response$status, switch(outcome, completed = "ok", partial = "partial", "error")) ||
      (outcome == "partial" && !refresh && !command %in% partial_commands) ||
      !live_run_identity(response$run_id, response$run_status) ||
      (!is.null(run$run_id) && !is.null(response$run_id) &&
       !identical(response$run_id, run$run_id)) ||
      !live_object(response$artifacts) || !live_object(response$data)) invalid()

  error <- response$error
  if (outcome == "completed") {
    if (!is.null(error)) invalid()
  } else {
    categories <- c(live_error_categories, if (retry) "retry_account_unverified")
    early_retry <- retry && identical(outcome, "failed") && is.null(response$run_status)
    if (!result_has_fields(error, c("category", "message", "retryable")) ||
        !credential_choice(error$category, categories) ||
        !result_string(error$message) || !live_flag(error$retryable) ||
        (!early_retry && (outcome == "partial") != (error$category == "partial_completion")) ||
        (outcome == "interrupted") != (error$category == "interrupted")) invalid()
    safe_wave_retry <- retry && batch_openai_waves(run) && error$message %in% openai_wave_retry_guidance
    safe_anthropic_retry <- retry && identical(run$provider, "anthropic") &&
      identical(error$category, "validation") && error$message %in% names(anthropic_retry_refusals)
    safe_managed_retry <- managed_retry && identical(error$category, "validation") &&
      managed_retry_selection_message(error$message)
    if (!safe_wave_retry && !safe_anthropic_retry && !safe_managed_retry) {
      response$error$message <- "See the original store for Batch evidence."
    }
  }

  if (!is.null(scoring_storage_identity_response(response, process$status, invalid))) {
    response$command <- command
    return(response)
  }
  if (retry_inspect || command %in% c("batch create-proof", "batch verify-gemini-preparation")) {
    if (!is.null(response$run_status) || length(response$artifacts) ||
        (retry_inspect && outcome == "partial") ||
        (outcome != "completed" && length(response$data))) invalid()
  } else if (command %in% c("batch rubric-schedule", "batch terminal-outcomes")) {
    if (!is.null(response$run_status) ||
        (outcome != "completed" && (length(response$artifacts) || length(response$data)))) {
      invalid()
    }
  } else if (is.null(response$run_status)) {
    if (outcome %in% c("completed", "partial") || length(response$artifacts) ||
        length(setdiff(names(response$data), "storage_failure"))) invalid()
  } else {
    if (!identical(batch_path(response$artifacts$store), run$store)) invalid()
    if (!valid_gemini_cache_usage(response$data$gemini_cache_usage, run$provider)) invalid()
    if (!command %in% c("results provenance", "batch result-cut")) {
      summary <- response$data[["batch"]]
      if (!batch_summary(summary) ||
          (!is.null(gemini_cache_recovery_guidance(response$data)) && !summary$recovery_required)) invalid()
      path <- batch_manifest_path(response$artifacts, run)
      if (!is.null(run$batch) &&
          (!identical(path, run$batch$manifest) ||
           !identical(batch_manifest_digest(path, run), run$batch$manifest_sha256))) invalid()
      # Backend failures can carry generic run status in place of wave receipts.
      if (batch_original_waves(run) && !batch_study_waves(run) &&
          (response$status != "error" || !is.null(response$data[["original_jobs"]]))) {
        attr(response, "exit_status") <- process$status
        batch_wave_jobs(response, run)
      }
    }
  }
  response$command <- command
  response
}

batch_path <- function(path) {
  if (.Platform$OS.type == "windows" && result_string(path)) chartr("\\", "/", path) else path
}

batch_manifest_path <- function(artifacts, run) {
  directory <- batch_path(artifacts[["run_directory"]])
  manifest <- batch_path(artifacts[["manifest"]])
  if (!result_string(directory) || !identical(dirname(directory), file.path(run$store, "runs")) ||
      !result_sha256(basename(directory)) || !identical(manifest, file.path(directory, "manifest.json"))) {
    batch_protocol_error("Batch manifest", run)
  }
  manifest
}

read_batch_sealed_json <- function(path, sha256, run) {
  invalid <- function() batch_protocol_error("Batch preparation", run)
  bytes <- tryCatch({
    if (!identical(windows_retained_real_path(path), path)) invalid()
    size <- audit_regular_file_size(path, "Batch preparation")
    if (size >= .Machine$integer.max) invalid()
    read_audit_bytes(path, size)
  }, error = function(e) invalid())
  if (length(bytes) != size ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), sha256)) invalid()
  value <- tryCatch(jsonlite::parse_json(rubric_decode_text(bytes, "Batch preparation")),
                    error = function(e) invalid())
  if (!live_object(value)) invalid()
  value
}

batch_manifest_digest <- function(path, run) {
  invalid <- function() {
    stop(errorCondition("The original Batch preparation manifest is unavailable.",
                        class = "rubricllm_run_storage_error", run = run))
  }
  if (!identical(tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE),
                          error = function(e) NULL), path) ||
      !isTRUE(fs::file_info(path, follow = FALSE, fail = FALSE)$type == "file")) invalid()
  tryCatch(digest::digest(path, algo = "sha256", file = TRUE), error = function(e) invalid())
}

batch_summary <- function(summary) {
  counts <- c("jobs", "accepted_jobs", "unresolved_operations", "missing_members", "conflicts")
  flags <- c("local_stop", "cancel_all", "recovery_required",
             intersect("accepted_collection_pending", names(summary)))
  cancellation <- summary[["managed_cancellation"]]
  cancel_counts <- c("requested", "acknowledged", "unresolved", "observed_terminal_jobs")
  (is.null(cancellation) ||
    (result_has_fields(cancellation, c("schema_version", cancel_counts)) &&
     identical(cancellation$schema_version, 1L) &&
     all(vapply(cancellation[cancel_counts], result_count, logical(1))) &&
     cancellation$requested == cancellation$acknowledged + cancellation$unresolved)) &&
    result_has_fields(summary, c("schema_version", counts, flags,
      intersect(c("managed_cancellation", "stopped_before_forward"), names(summary)))) &&
    (is.null(summary$stopped_before_forward) || result_count(summary$stopped_before_forward)) &&
    identical(summary[["schema_version"]], 1L) &&
    all(vapply(summary[counts], result_count, logical(1))) &&
    all(vapply(summary[flags], live_flag, logical(1))) &&
    summary[["accepted_jobs"]] <= summary[["jobs"]]
}

batch_protocol_error <- function(command, run, exit_status = NULL) {
  stop(errorCondition("JudgmentLLM returned no compatible Batch evidence. Inspect the original store.",
                      class = "rubricllm_backend_protocol_error", command = command,
                      exit_status = exit_status, run = run))
}

# These local validation messages come from the checked selector before dispatch.
managed_retry_selection_message <- function(message) {
  result_string(message) &&
    (startsWith(message, "Select the complete physical request group: ") ||
     startsWith(message, "Research ID is absent from the saved run: ") ||
     message %in% c("Use the new action to start a later disjoint retry selection.",
                    "Resume the active Batch retry selection.",
                    "Resume the active Gemini Batch retry selection",
                    "Resume the active Anthropic Batch retry selection first.",
                    "Resume the active OpenAI Batch retry selection."))
}

batch_collection_failure <- function(diagnostic) {
  if (!is.list(diagnostic) || !identical(diagnostic$schema_version, 1L) ||
      !result_string(diagnostic$code)) return(NULL)
  switch(diagnostic$code,
    batch_source_binding = "The original Batch result-file binding could not be verified.",
    batch_source_framing = "The original Batch result stream failed framing or transport checks.",
    batch_row_rejected = "A result row failed evidence screening. Earlier verified results are retained.",
    batch_source_prefix = "The original Batch result prefix disagrees with the saved cursor.",
    batch_source_eof = "The original Batch result file could not be verified through its end.",
    batch_collection_storage = "The original Batch result could not be verified or committed locally.",
    NULL)
}

batch_command_error <- function(response, run) {
  error <- response$error
  exit_status <- attr(response, "exit_status")
  kind <- switch(error$category, interrupted = "rubricllm_scoring_interrupted",
                 unsupported_capability = "rubricllm_scoring_batch_unsupported")
  guidance <- if (response$command != "batch retry") "Inspect the original store." else if (
    error$category == "retry_account_unverified"
  ) "Configure the original OpenAI key and repeat the same retry call." else if (
    identical(error$category, "validation") && managed_retry_selection_message(error$message)
  ) error$message else if (
    batch_openai_waves(run) && identical(error$message, openai_wave_retry_guidance[["wait_unregistered"]])
  ) paste("Retry wait requires a registered multi-job selection.",
          "Register it first with the same retry_scoring_batch() call without wait_seconds.") else if (
    identical(run$provider, "anthropic") && error$message %in% names(anthropic_retry_refusals)
  ) unname(anthropic_retry_refusals[[error$message]]) else if (
    batch_openai_waves(run) && identical(error$message, openai_wave_retry_guidance[["job_limit"]])
  ) "Select fewer essays with `item_ids` so the retry fits in one sealed Batch job." else if (
    batch_openai_waves(run) && error$message != "See the original store for Batch evidence."
  ) paste0(error$message, ".") else {
    "Inspect retry eligibility and use the same saved run and selection to recover an interrupted retry."
  }
  diagnostic <- response$data[["batch_collection_diagnostic"]]
  collection_hint <- batch_collection_failure(diagnostic)
  if (!is.null(collection_hint)) guidance <- paste(collection_hint, guidance)
  guidance <- gemini_cache_recovery_guidance(response$data) %||% guidance
  guidance <- scoring_storage_guidance(response$data$storage_failure) %||% guidance
  identity <- response$data[["storage_identity"]]
  identity_hint <- scoring_storage_identity_guidance(identity)
  if (!is.null(identity_hint)) {
    guidance <- identity_hint
    kind <- "rubricllm_storage_identity_error"
  }
  stop(errorCondition(
    sprintf("JudgmentLLM %s returned %s (exit %d). %s",
            response$command, error$category, exit_status, guidance),
    class = c(kind, "rubricllm_backend_command_error"), command = response$command, run = run,
    exit_status = exit_status, category = error$category, retryable = error$retryable, response = response,
    collection_code = if (!is.null(collection_hint)) diagnostic$code,
    storage_identity_code = if (!is.null(identity_hint)) identity$code
  ))
}

save_batch_handle <- function(run, response, success, path = file.path(run$store, "run-handle.json")) {
  exit <- attr(response, "exit_status")
  state <- live_exit_outcome(exit)
  if (state == "completed") state <- success
  run[c("run_id", "run_status", "outcome", "exit_status", "category", "retryable")] <-
    list(response$run_id %||% run$run_id, response$run_status %||% run$run_status,
         state, exit, response$error$category, response$error$retryable)
  run <- scoring_run(run)
  write_live_handle(run, path)
  run
}

save_batch_preparation <- function(run, response, backend, explicit = NULL, ordinary_cache = NULL) {
  manifest <- batch_manifest_path(response$artifacts, run)
  run$batch <- list(manifest = manifest, manifest_sha256 = batch_manifest_digest(manifest, run),
                    summary = response$data$batch, accepted_jobs = list())
  if (isTRUE(explicit) || (is.null(explicit) && !is.null(run$managed_backend_payload_sha256))) {
    sealed <- read_batch_sealed_json(manifest, run$batch$manifest_sha256, run)
    prepared_explicit <- identical(sealed$execution[["cache_policy"]], "explicit")
    if (prepared_explicit && is.null(ordinary_cache)) {
      features <- backend_ordinary_capabilities(backend)
      ordinary_cache <- "ordinary-native-batch" %in% features &&
        backend_ordinary_cache_feature(run$provider, "batch") %in% features
    }
    if ((isTRUE(explicit) && !prepared_explicit) ||
        (prepared_explicit && !isTRUE(ordinary_cache) &&
         !identical(sealed[["cache_policy_version"]], 3L))) {
      batch_protocol_error("Batch explicit-cache seal", run)
    }
    if (prepared_explicit && !isTRUE(ordinary_cache)) run$batch$offline_explicit_cache <- TRUE
  }
  capacity <- batch_study_capacity(run, response$data)
  if (!is.null(capacity)) {
    check_study_batch_backend(run, backend)
    study_batch_jobs(response, run)
    run$batch$study_jobs <- capacity$original_job_count
  } else if (!is.null(response$data[["original_jobs"]])) {
    if (batch_ordinary_anthropic(run)) {
      check_anthropic_wave_backend(run, backend)
    } else {
      check_named_batch_audit_backend(backend, 2L, run, openai_original_wave_backend_role)
    }
    jobs <- batch_wave_jobs(response, run)
    if (length(jobs$accepted)) batch_protocol_error(response$command, run)
    run$batch$original_shards <- jobs$shards
  }
  # Preparation and status may finish concurrently. Their receipt has its own
  # path so a late write cannot overwrite a submission acknowledgment.
  save_batch_handle(run, response, "prepared", batch_preparation_path(run))
}

read_scoring_batch_handle <- function(run, invalid) {
  if (!"batch" %in% names(run) || !batch_route(run) || !is.null(run$counts)) invalid()
  if (is.null(run$batch)) {
    if (!is.null(run$run_status) ||
        !run$outcome %in% c("unknown", "failed", "interrupted") ||
        !identical(run$outcome, live_exit_outcome(run$exit_status)) ||
        !batch_handle_category(run)) invalid()
    path <- batch_preparation_path(run)
    if (is.null(run$run_id) || !file.exists(path)) return(scoring_run(run))
    prepared <- read_scoring_run_file(path, run$store, invalid)
    if (!identical(prepared[scoring_identity_fields], run[scoring_identity_fields]) ||
        prepared$outcome != "prepared" ||
        !is.null(prepared$counts)) invalid()
    run <- prepared
  }

  batch <- run$batch
  if (!live_object(batch)) invalid()
  openai <- batch_ordinary_openai(run)
  haiku <- batch_ordinary_haiku(run)
  proved_haiku <- haiku && "create_proof_sha256" %in% names(batch)
  fields <- c("manifest", "manifest_sha256", "summary", "accepted_jobs")
  if ("offline_explicit_cache" %in% names(batch)) {
    if (!identical(batch$offline_explicit_cache, TRUE) ||
        !run$provider %in% c("openai", "anthropic") ||
        !identical(run$outcome, "prepared")) invalid()
    fields <- c(fields, "offline_explicit_cache")
  }
  if (batch_study_waves(run)) {
    if (!batch_study_route(run) || !result_count(batch$study_jobs) ||
        !identical(batch$study_jobs, batch$summary$jobs) ||
        !identical(run$outcome, "prepared") || !identical(batch$accepted_jobs, list())) invalid()
    fields <- c(fields, "study_jobs")
  } else if (batch_original_waves(run)) {
    if (!(batch_direct_responses(run) || batch_ordinary_anthropic(run)) ||
        !batch_wave_shards(batch$original_shards) ||
        !identical(length(batch$original_shards), batch$summary$jobs) ||
        !identical(run$outcome, "prepared") || !identical(batch$accepted_jobs, list()) ||
        any(c("create_receipt", "create_proof_sha256", "accepted_bundle_id") %in% names(batch))) invalid()
    fields <- c(fields, "original_shards")
  }
  if ((batch_ordinary_anthropic(run) || openai) && "create_receipt" %in% names(batch)) {
    fields <- c(fields, "create_receipt")
  }
  if ((openai || proved_haiku) && "create_proof_sha256" %in% names(batch)) {
    fields <- c(fields, "create_proof_sha256")
  }
  if (haiku && !proved_haiku && "accepted_bundle_id" %in% names(batch)) {
    fields <- c(fields, "accepted_bundle_id")
  }
  if (!result_string(run$run_id) || is.null(run$run_status) ||
      !result_has_fields(batch, fields) ||
      !result_string(batch$manifest) || !result_sha256(batch$manifest_sha256) ||
      (!is.null(batch$summary) && !batch_summary(batch$summary)) ||
      (!is.null(batch$accepted_jobs) &&
       (!batch_job_identities(batch$accepted_jobs) || is.null(batch$summary) ||
        length(batch$accepted_jobs) != batch$summary$accepted_jobs))) invalid()
  if (!is.null(batch$create_receipt)) {
    valid_receipt <- if (openai) openai_create_receipt else anthropic_create_receipt
    if (!valid_receipt(batch$create_receipt) || !identical(batch$summary$accepted_jobs, 1L)) invalid()
  }
  if ((proved_haiku || (openai && !is.null(batch$create_proof_sha256))) &&
      (!result_sha256(batch$create_proof_sha256) || length(batch$accepted_jobs) != 1L)) invalid()
  if (haiku && length(batch$accepted_jobs) && !proved_haiku && is.null(batch$accepted_bundle_id)) {
    invalid()
  }
  if ((openai || proved_haiku || batch_ordinary_sonnet(run)) && length(batch$accepted_jobs)) {
    job <- batch$accepted_jobs[[1L]]
    receipt <- batch$create_receipt
    if (is.null(receipt) || (openai && is.null(batch$create_proof_sha256)) ||
        !identical(job$submission_id, receipt$instance_id) ||
        !identical(job$remote_id, receipt$remote_id)) invalid()
  }
  if (!is.null(batch$accepted_bundle_id) &&
      (is.null(batch$create_receipt) || !result_sha256(batch$accepted_bundle_id) ||
       !identical(length(batch$accepted_jobs), 1L))) invalid()

  state <- live_exit_outcome(run$exit_status)
  if (identical(state, "completed")) {
    if (!run$outcome %in% c("prepared", "submitted") ||
        !is.null(run$category) || !is.null(run$retryable) || is.null(batch$summary) ||
        (run$outcome == "prepared" &&
         (batch$summary$accepted_jobs != 0L || batch$summary$unresolved_operations != 0L)) ||
        (run$outcome == "submitted" &&
         (batch$summary$jobs == 0L || batch$summary$accepted_jobs != batch$summary$jobs ||
          batch$summary$unresolved_operations != 0L))) invalid()
  } else if (!run$outcome %in% c("failed", "partial", "interrupted") ||
             (run$outcome == "partial" && is.null(batch$summary)) ||
             !identical(state, run$outcome) || !batch_handle_category(run)) {
    invalid()
  }

  if (run$outcome == "prepared" && file.exists(batch_submit_claim(run))) {
    run$outcome <- "unknown"
    run$exit_status <- NULL
    run$batch[c("summary", "accepted_jobs")] <- list(NULL, NULL)
  }
  scoring_run(run)
}

batch_handle_category <- function(run) {
  if (run$outcome == "unknown") return(is.null(run$category) && is.null(run$retryable))
  credential_choice(run$category, live_error_categories) && live_flag(run$retryable) &&
    (run$outcome == "partial") == (run$category == "partial_completion") &&
    (run$outcome == "interrupted") == (run$category == "interrupted")
}

batch_job_identities <- function(jobs) {
  fields <- c("shard_id", "submission_id", "remote_id")
  is.list(jobs) && is.null(names(jobs)) &&
    all(vapply(jobs, function(job) {
      result_has_fields(job, fields) &&
        all(vapply(job[fields], function(id) result_string(id) && nzchar(id), logical(1)))
    }, logical(1))) &&
    all(vapply(fields, function(field) !anyDuplicated(vapply(jobs, `[[`, "", field)), logical(1)))
}

batch_accepted_jobs <- function(run, backend, deadline = NULL) {
  response <- batch_call("provenance", run, backend, deadline = deadline)
  if (response$status == "error") batch_command_error(response, run)
  invalid <- function() batch_protocol_error("results provenance", run, attr(response, "exit_status"))
  manifest <- batch_audit_manifest(response, run)
  if (batch_gemini_route(run)) {
    verified <- verify_batch_audit(run, backend, manifest$bundle_id)
    manifest <- batch_audit_manifest(verified, run, manifest$bundle_id)
  }
  rows <- batch_audit_records(manifest, "jobs.jsonl", run, invalid)
  jobs <- batch_audit_job_ids(rows, run, invalid)
  if (length(rows) != run$batch$summary$jobs ||
      length(jobs) != run$batch$summary$accepted_jobs) invalid()
  scoring_remaining_time(deadline, run)
  jobs
}

batch_audit_records <- function(manifest, name, run, invalid) {
  files <- manifest[["files"]]
  if (!is.list(files) || !is.null(names(files))) invalid()
  entry <- Filter(function(file) live_object(file) && identical(file[["name"]], name), files)
  if (length(entry) != 1L) invalid()
  tryCatch(read_audit_records(entry[[1L]], dirname(run$batch$manifest)),
           error = function(e) invalid())
}

batch_audit_job_ids <- function(rows, run, invalid) {
  if (!all(vapply(rows, function(row) {
    result_has_fields(row, c("schema_version", "preparation", "submission_id", "remote_id")) &&
      identical(row$schema_version, 1L) && live_object(row$preparation) &&
      identical(row$preparation$run_id, run$run_id) &&
      (is.null(row$remote_id) == is.null(row$submission_id))
  }, logical(1)))) invalid()
  accepted <- Filter(function(row) !is.null(row$remote_id), rows)
  jobs <- lapply(accepted, function(row) {
    list(shard_id = row$preparation$shard_id, submission_id = row$submission_id,
         remote_id = row$remote_id)
  })
  if (!batch_job_identities(jobs)) invalid()
  jobs
}
