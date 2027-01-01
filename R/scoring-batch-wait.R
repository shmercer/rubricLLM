#' Wait for and collect accepted native Batch jobs
#'
#' @param run The original [rubricllm_run][read_scoring_run] Batch handle or the
#'   path to its original store.
#' @param backend Path to the reviewed console, or a descriptor from
#'   [rubricllm_backend()] for that console. For new managed study runs use the
#'   shared managed installation. For historical seals use the original pin.
#'   The historical roles include `ordinary_openai_batch_backend`
#'   for ordinary native Luna and Terra Responses, and `openai_direct_batch_backend`
#'   wheel in `compatibility.json` for the sealed GPT-6 Luna study workflow
#'   and `batch_wait_backend` for the general waiter. For POSIX progress, use
#'   `batch_progress_backend` for the general progress-enabled workflow.
#'   Use `ordinary_anthropic_batch_backend` for single-job Haiku and Sonnet
#'   Messages, `anthropic_large_input_original_wave_backend` for 32 MiB
#'   original waves, `anthropic_expanded_original_wave_backend` for earlier
#'   expanded waves, or `anthropic_original_wave_wait_backend` for historical waves.
#'   Use `anthropic_partitioned_retry_backend` for original waves and bounded
#'   follow-up jobs. The historical `anthropic_wave_retry_backend` supports one
#'   follow-up job.
#'   `rubric_batch_schedule_backend` also supports these ordinary direct routes.
#'   Use `gemini_batch_stream_backend` for configured Gemini Developer V19
#'   and the compatible ordinary Gemini wheel for V16.
#'   Reopen historical score-only Haiku stores with their original reviewed
#'   console. Ordinary native Luna, Terra, Haiku and Sonnet use
#'   [rubricllm_backend()] discovery when `backend` is `NULL`. Proof-bound
#'   routes verify the installed payload fingerprint. Verify the wheel
#'   SHA-256 at installation. Use `openai_original_output_replay_backend`
#'   (JudgmentLLM #278) to collect accepted original jobs from a saved ordinary
#'   Responses V2 multi-job run. Use the original OpenAI account, supply
#'   `wait_seconds` above 60 and leave `deadline_seconds` unset. With a saved
#'   output prefix, the backend can use up to 90 seconds of the total wait
#'   to reread and verify that output. This collect-only call starts no jobs.
#' @param wait_seconds Optional positive finite total wait in seconds, up
#'   to 86,400. `NULL` uses the backend's short wait (30 seconds), or 24 hours
#'   with `advance_waves = TRUE`. Historical Haiku
#'   acknowledgment recovery can add one separately bounded status refresh
#'   before this collection wait.
#'   Local verification and publication can finish after this window.
#'   A collection wait leaves accepted provider work running.
#' @param poll_interval_seconds Optional positive finite interval between
#'   polls in seconds. `NULL` uses the backend's cadence. For an extended
#'   wait, the backend uses at least 30 seconds between passes.
#' @param api_key Optional OpenAI, Anthropic or Gemini Developer key for the original job, sent only in
#'   the child environment.
#' @param mock_fixture Optional original synthetic fixture for
#'   `mock/synthetic`.
#' @param openai_study_seal Optional exact SHA-256 of the original manifest
#'   for a historical sealed Responses run already approved through JudgmentLLM. Use the
#'   original owner-only store on Linux, with its original input sources and
#'   approved credential. R passes the original store's `scoring.json` to JudgmentLLM to verify and reconstruct
#'   the sealed requests.
#' @param deadline_seconds Optional positive finite deadline in seconds for
#'   one collection pass. Historical sealed collection caps each pass at 30
#'   seconds. New managed Batch runs can use a longer bounded pass within
#'   the overall wait. Omit this argument to use the backend's route default.
#' @param max_polls Optional positive whole-number ceiling for polling rounds,
#'   up to 30. An extended wait uses at most one round per pass.
#' @param max_io_steps,max_result_rows Optional positive whole-number limits
#'   on I/O steps and result rows per pass. `NULL` leaves each bound to
#'   JudgmentLLM. For expanded original Responses jobs with the reviewed
#'   `openai_expanded_original_wave_backend` wheel, omitted bounds follow the seal.
#'   Historical collection defaults are 1,024 steps and 128 rows.
#'   For sealed collection these are also per-pass ceilings, with or without
#'   an extended wait. For expanded Anthropic waves, JudgmentLLM derives
#'   defaults and ceilings from the original seal. New managed Gemini
#'   Developer runs default to 128 rows or the sealed requests per job,
#'   whichever is larger.
#' @param progress A logical scalar or `NULL` (default). `NULL` shows progress
#'   in interactive R or RStudio with a progress-capable console.
#'   Use `FALSE` for quiet collection or `TRUE` to request progress in either
#'   interactive or noninteractive R. Managed study collection supports Windows,
#'   macOS and Linux. Earlier collection consoles may require POSIX.
#' @param original_only Logical. For managed OpenAI, Anthropic and Gemini Batch,
#'   collect accepted original jobs without starting more jobs or collecting
#'   retries. Leave `advance_waves` and `save_reference` set to `FALSE`.
#'   Anthropic returns a verified original result cut when available and
#'   requires that no retry has been registered. OpenAI and Gemini return
#'   status without publishing a result cut.
#' @param gemini_retry_download Logical. After V19 reports
#'   `collection_retry_download_required`, authorize one bounded download
#'   from the original accepted job's File. Omit wait, polling interval and
#'   wave options. Use the original run and configured credential. If the
#'   transfer is interrupted again, automatic collection remains paused.
#' @param save_reference Logical. Set to `TRUE` to save the verified settled
#'   cut for an ordinary proof-bound Responses or Messages rubric Batch.
#'   Requires the reviewed `settled_direct_batch_backend` or
#'   `rubric_batch_schedule_backend` in `compatibility.json`. For direct
#'   Messages, the `anthropic_batch_retry_backend` also saves the original cut.
#'   For original waves, this saves a named Responses v2 or Messages v3 cut
#'   when every original member has retained evidence. On streamed Gemini V19,
#'   this saves the final named V4 cut after verified File exhaustion and
#'   evidence for every original member.
#' @param advance_waves Logical. Set to `TRUE` after attempting original
#'   submission to allow starts of eligible original jobs during the wait.
#'   Supply a positive `wait_seconds` and use the original configured
#'   credential. With historical wave seals, use the corresponding reviewed
#'   wheel in `compatibility.json`. For historical verified Messages wave release, use
#'   `anthropic_verified_original_wave_wait_backend` (JudgmentLLM #266).
#'   Earlier reviewed Messages wheels retain their original scope. For Responses
#'   use `openai_expanded_original_wave_backend` for expanded originals. Earlier
#'   pins include `openai_original_wave_wait_backend`, `openai_wave_retry_backend`,
#'   and `openai_partitioned_retry_backend`.
#' @return A version-1 JudgmentLLM collection envelope with `backend_version`,
#'   `exit_status`, and `run` attributes. Exit 3 gives `status = "partial"`
#'   when collection can continue on the same store. The `run` attribute
#'   carries the original receipt after verification. A proof-bound
#'   partial outcome can lack this attribute if collection
#'   stopped before verifying the proof under backend ownership.
#'   Inspect `data$batch` and use the same store for a later collection. For historical Haiku,
#'   `attr(result, "bundle_id")` identifies the verified v3 audit cut for
#'   [scoring_batch_provenance()] and [scoring_batch_usage()]. For Gemini,
#'   `attr(result, "bundle_id")` identifies the verified named v4 audit
#'   published at this collection cut, including a partial cut. Pass that ID
#'   to those readers for explicit historical selection.
#'   With `save_reference = TRUE`, a final Gemini V19 cut returns a
#'   `result_reference` attribute and saves the named reference in the store.
#'   For ordinary single-job Responses and Messages, successful settled
#'   collection returns `data$settled_cut`. The saved reference is
#'   `rubricllm-batch-result-reference.json`. A partial outcome has no new reference.
#'   For original waves, collection returns a verified named Responses v2
#'   or Messages v3 bundle ID in `attr(result, "bundle_id")`, including on partial cuts.
#'   The final saved named reference is in `attr(result, "result_reference")`.
#'   OpenAI retry collection on the partitioned backend also gives
#'   `next_action` guidance.
#' @details On the consolidated build, plain collection reads accepted work
#'   only. `advance_waves = TRUE` can send the next original job for Responses,
#'   Messages and Gemini Developer. For managed Responses, this includes
#'   an eligible first job after a pre-dispatch failure or when its upload
#'   was accepted before the job was created. Inspect [scoring_status()] first.
#'   Continue the same store after resolving the reported local failure.
#'   An uncertain upload or create stays held for reconciliation. Collect
#'   independently accepted jobs with `advance_waves = FALSE` while acceptance
#'   is uncertain. To advance an authorized retry, repeat
#'   [retry_scoring_batch()] with the same selection and `wait_seconds`.
#'   An available named cut is identified by `attr(result, "bundle_id")`.
#'   Its verified scope is `attr(result, "cut_kind")`, either `"original"`
#'   or `"combined"`. To reopen that exact cut with [scoring_batch_coverage()],
#'   pass the ID and set `include_retries` to `TRUE` for a combined cut.
#'   `save_reference = TRUE` records the settled original or cumulative
#'   cut for default reopening.
#'
#'   The collector waits on original accepted jobs in `mock/synthetic`
#'   and the supported OpenAI Responses, Chat Completions and ordinary Haiku
#'   and Sonnet Messages routes, and configured Gemini Developer V16 and V19.
#'   Plain collection and wait read accepted original wave jobs with verified receipts.
#'   With `advance_waves = TRUE`, JudgmentLLM verifies and saves results and
#'   usage before freeing capacity for the next original job. Missing or
#'   conflicting evidence and uncertain submissions hold their slots.
#'   For Messages on the #266 wheel, inspect `data$collection$codes` after a
#'   partial result. `original_wave_release_unverified` means the backend
#'   could not verify the evidence needed to advance. Inspect local
#'   [scoring_status()] and the available original job proofs.
#'   `collection_budget_unfit` means the supplied collection limits could
#'   not admit the sealed result source. For expanded seals, leave the
#'   I/O and row limits unset to use the backend's defaults.
#'   Use [retry_scoring_batch()] separately for eligible expirations.
#'   After registering one follow-up job on a Messages wave seal above 4 MiB,
#'   the `anthropic_large_input_retry_wait_backend` wheel can collect accepted
#'   work with `advance_waves = FALSE`.
#'   After a partial result or interruption, reopen the same store and
#'   continue with the same account. [resume_scoring_batch()] also supports
#'   advancing one eligible original job on compatible historical wave seals.
#'   Gemini
#'   requires the same credential source and value used for submission. Its
#'   backend checks the original named create receipt before any remote read;
#'   an uncertain create is not resent. Reopen with [read_scoring_run()] and
#'   collect from the original store. V19 download continuation uses the
#'   original receipt, Job, File, account and seal and respects local stop
#'   and the collection deadline. A verified EOF or new member checkpoint
#'   restores the backend's automatic download allowance.
#'   Use the same Anthropic key that submitted the
#'   original job. Historical Haiku can recover an already committed acknowledgment from
#'   verified v3 provenance and uses a bounded status refresh when needed.
#'   For ordinary single-job Responses and direct Haiku and Sonnet, R verifies
#'   the original create receipt and exact job IDs with the offline create proof before a
#'   credentialed read. Use the original OpenAI key for Responses. This also works
#'   when the receipt was committed before the interruption and has yet to
#'   appear in local status. JudgmentLLM checks the same proof in the owned
#'   collection session, and R checks the echoed proof before attaching the
#'   receipt to the outcome.
#'   An unresolved create without a verified acknowledgment raises
#'   `rubricllm_run_identity_error`. Each Anthropic pass is bounded by
#'   30 seconds. Historical waves and ordinary single-job collection also cap
#'   each pass at 1,024 I/O steps and 128 result rows. To read direct Messages results and
#'   usage, use the saved settled reference or publish a v3 audit explicitly
#'   and supply its bundle ID to
#'   [scoring_batch_provenance()] or [scoring_batch_usage()].
#'   Single-job Responses uses the same workflow with a v2 audit. Keep the
#'   original store in place. Repeat opt-in collection can reuse the same
#'   registered cut. An existing reference must agree with that cut.
#'   JudgmentLLM verifies the original scope and retains durable evidence.
#'   A short wait on a sealed study job requires the accepted job to be visible
#'   in the original store.
#'   R allows 30 additional seconds beyond the overall wait or, for a short
#'   wait, the pass deadline for startup, cleanup and reporting.
#'   An earlier backend approval expiry still ends collection.
#'   Managed collection reports the provider jobs observed locally,
#'   source bytes where available, and physical results saved durably.
#'   On resume it distinguishes earlier results from this invocation.
#'   Updates appear about every three seconds and at phase changes.
#'   The estimated time remaining uses the recent local collection rate.
#'   Polling intervals and wait limits operate independently of reporting.
#'
#'   Backend command errors carry the original run and validated response.
#'   After [retry_scoring_batch()] accepts a Responses or Messages retry,
#'   continue collecting from the original run. Collection reads accepted
#'   receipts. A Messages retry with unresolved acceptance leaves collection
#'   partial. Repeat the same explicit retry call to recover its registration
#'   or retained acknowledgment. For partitioned retry, collection
#'   can remain partial while follow-up jobs await dispatch. Repeat the same
#'   explicit retry call after collecting accepted jobs, or use its
#'   `wait_seconds` option with the reviewed OpenAI or Anthropic retry wait
#'   console once the multi-job selection is registered.
#'   On the reviewed wave backend, a terminal expiration can end a plain
#'   wait before it polls later accepted jobs. Use [resume_scoring_batch()]
#'   for a bounded pass, then collect again to save the reference.
#'   When `save_reference = TRUE` and collection
#'   settles, the `result_reference` attribute identifies the combined cut.
#'   Use `scoring_batch_provenance(include_retries = TRUE)` to reopen it.
#'
#'   During backend selection or collection, local interruption raises
#'   `rubricllm_scoring_interrupted` and a subprocess timeout raises
#'   `rubricllm_backend_timeout`. Both carry the original run and the
#'   `"batch collect"` command once the saved run is verified. If local
#'   verification is still in progress, the condition identifies that stage.
#'   Inspect
#'   [scoring_status()] after either condition and collect again from the
#'   original store as needed.
#' @seealso [submit_scoring_batch()], [scoring_status()]
#' @export
collect_scoring_batch <- function(run, backend = NULL, wait_seconds = NULL,
                                  poll_interval_seconds = NULL, api_key = NULL,
                                  mock_fixture = NULL, openai_study_seal = NULL,
                                  deadline_seconds = NULL, max_polls = NULL,
                                  max_io_steps = NULL, max_result_rows = NULL,
                                  progress = NULL, save_reference = FALSE,
                                  advance_waves = FALSE, gemini_retry_download = FALSE,
                                  original_only = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (!live_flag(gemini_retry_download)) {
    stop("`gemini_retry_download` must be TRUE or FALSE.", call. = FALSE)
  }
  if (gemini_retry_download &&
      (!is.null(wait_seconds) || !is.null(poll_interval_seconds) || isTRUE(advance_waves))) {
    stop("Gemini download continuation requires one collection pass without wait or wave options.",
         call. = FALSE)
  }
  if (!is.null(progress) && !live_flag(progress)) {
    stop("`progress` must be TRUE, FALSE, or NULL.", call. = FALSE)
  }
  if (!live_flag(save_reference)) stop("`save_reference` must be TRUE or FALSE.", call. = FALSE)
  if (!live_flag(advance_waves)) stop("`advance_waves` must be TRUE or FALSE.", call. = FALSE)
  if (!live_flag(original_only) || (original_only && (advance_waves || save_reference))) {
    stop("`original_only` must be a logical flag and cannot be combined with `advance_waves` or `save_reference`.",
         call. = FALSE)
  }
  duration <- batch_wait_seconds(wait_seconds, "wait_seconds", maximum = 86400)
  interval <- batch_wait_seconds(poll_interval_seconds, "poll_interval_seconds")
  deadline <- batch_wait_seconds(deadline_seconds, "deadline_seconds")
  polls <- batch_wait_count(max_polls, "max_polls", maximum = 30)
  io <- batch_wait_count(max_io_steps, "max_io_steps")
  bounds <- c(deadline, polls, io,
              batch_wait_count(max_result_rows, "max_result_rows"))
  long_pass <- !is.null(wait_seconds) && (deadline_seconds %||% 30) > 30
  run <- tryCatch(
    scoring_saved_handle(run, backend),
    rubricllm_run_storage_error = function(e) {
      if (long_pass) batch_wait_seconds(deadline_seconds, "deadline_seconds", maximum = 30)
      stop(e)
    },
    rubricllm_backend_timeout = function(e) {
      e$command <- "batch collect"
      e$stage <- "run_resolution"
      e$run <- NULL
      stop(e)
    },
    interrupt = function(e) {
      stop(errorCondition("Collection was interrupted while verifying the saved run.",
        class = c("rubricllm_scoring_interrupted", "interrupt"),
        command = "batch collect", stage = "run_resolution"))
    }
  )
  batch_require_qualified_cache(run)
  if (!batch_execution_route(run)) {
    batch_unsupported("This run's route has no supported native Batch collector in rubricLLM.", run)
  }
  study <- batch_study_waves(run)
  if (original_only && (!study || !run$provider %in% c("openai", "anthropic", "gemini") ||
      (run$provider == "anthropic" &&
       is.null(run$managed_backend_payload_sha256)))) {
    batch_unsupported("Use original_only with a managed native Batch run.", run)
  }
  if (long_pass && (!study || run$provider == "openai")) {
    batch_wait_seconds(deadline_seconds, "deadline_seconds", maximum = 30)
  }
  if (advance_waves && !batch_original_waves(run)) {
    batch_unsupported("Wave advancement requires a submitted ordinary OpenAI Responses or Anthropic Messages wave run.", run)
  }
  if (isTRUE(progress) && .Platform$OS.type != "unix" && !study) {
    batch_unsupported("This earlier Batch console requires POSIX for progress. Use `progress = FALSE`.", run)
  }
  if (is.null(run$run_id) || is.null(run$batch)) {
    stop(errorCondition("Collection requires the original verified Batch preparation receipt.",
                        class = "rubricllm_run_identity_error", run = run))
  }
  manifest_sha256 <- batch_manifest_digest(run$batch$manifest, run)
  if (!identical(manifest_sha256, run$batch$manifest_sha256)) {
    batch_protocol_error("Batch manifest", run)
  }
  if (study) {
    if (!is.null(openai_study_seal) || gemini_retry_download) {
      batch_unsupported("Use the saved study Batch run for collection and download recovery.", run)
    }
    wait <- wait_seconds %||% (if (advance_waves) 86400 else deadline_seconds %||% 30)
    return(with_batch_collection_context(run, collect_study_batch(
      run, backend, api_key, c("--wait", if (advance_waves) "--advance-waves",
                              duration, interval, bounds),
      wait + 60, progress, save_reference, advance_waves, original_only
    )))
  }
  stream <- batch_gemini_stream_run(run)
  if (gemini_retry_download && !stream) {
    batch_unsupported("Gemini download continuation requires the original streamed V19 Batch run.", run)
  }
  if (batch_original_waves(run)) {
    anthropic <- batch_anthropic_waves(run)
    route <- if (anthropic) "Anthropic Messages" else "Ordinary multi-job Responses"
    if (!is.null(openai_study_seal)) {
      batch_unsupported(paste(route, "uses the original configured key."), run)
    }
    expanded <- anthropic && check_anthropic_wave_preparation(run)
    if (expanded && (deadline_seconds %||% 30) > 30) {
      batch_unsupported("Anthropic Messages allows at most 30 seconds per collection pass.", run)
    }
    # JudgmentLLM sizes omitted expanded budgets and validates explicit values.
    if (!expanded && ((deadline_seconds %||% 30) > 30 || (max_io_steps %||% 1024L) > 1024L ||
                      (max_result_rows %||% 128L) > 128L)) {
      batch_unsupported(paste(route, "allows at most 30 seconds, 1,024 I/O steps and 128 result rows per pass."), run)
    }
    wait <- wait_seconds %||% (if (advance_waves) 86400 else deadline_seconds %||% 30)
    return(with_batch_collection_context(run, collect_batch_waves(
      run, backend, api_key, c("--wait", if (advance_waves) "--advance-waves",
                              duration, interval, bounds),
      wait + 30, progress, save_reference,
      replay = !advance_waves && !is.null(wait_seconds) && wait_seconds > 60 &&
        is.null(deadline_seconds)
    )))
  }
  openai <- batch_ordinary_openai(run)
  openai_retry <- openai && dir.exists(openai_retry_directory(run))
  if (openai && !is.null(openai_study_seal)) {
    stop("Use the original ordinary Responses Batch submission without `openai_study_seal`.",
         call. = FALSE)
  }
  if (!is.null(openai_study_seal) &&
      !(identical(run$provider, "openai") && identical(run$endpoint, "responses") &&
        identical(openai_study_seal, manifest_sha256))) {
    stop("`openai_study_seal` must be the original Responses preparation SHA-256.", call. = FALSE)
  }
  study_args <- character()
  if (!is.null(openai_study_seal)) {
    # The reviewed CLI needs the original RunSpec to reconstruct this sealed request.
    config <- file.path(run$store, "scoring.json")
    if (!isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file")) {
      stop(errorCondition("Sealed collection requires the original scoring.json in the run directory.",
                          class = "rubricllm_run_storage_error", run = run))
    }
    study_args <- c("--config", config, "--openai-study-seal", openai_study_seal)
  }
  fixture <- live_fixture_args(run, mock_fixture)
  anthropic <- batch_ordinary_anthropic(run)
  unsupported_reference <- function() {
    batch_unsupported("Saving a reference requires ordinary proof-bound Responses or Messages Batch or streamed Gemini V19 Batch.",
                      run)
  }
  if (save_reference && !openai && !anthropic && !stream) unsupported_reference()
  legacy_haiku <- FALSE
  if (anthropic) {
    legacy_haiku <- check_anthropic_batch_scope(run)
    if (save_reference && legacy_haiku) unsupported_reference()
    if ((deadline_seconds %||% 30) > 30 || (max_io_steps %||% 1024L) > 1024L ||
        (max_result_rows %||% 128L) > 128L) {
      batch_unsupported("Ordinary Anthropic Batch allows at most 30 seconds, 1,024 I/O steps and 128 result rows per pass.", run)
    }
    backend <- with_batch_collection_context(run, scoring_run_backend(run, backend))
    if (legacy_haiku) {
      if (!is.null(run$batch$create_proof_sha256)) batch_protocol_error("Batch receipt", run)
      if (is.null(run$batch$create_receipt)) {
        run <- recover_haiku_batch_acknowledgment(run, backend, api_key, c(deadline, io))
      } else if (is.null(run$batch$accepted_jobs)) {
        run <- bind_haiku_batch_jobs(run, backend)
      } else {
        haiku_batch_audit(run, backend, run$batch$accepted_bundle_id)
      }
    }
  }
  gemini <- batch_gemini_route(run)
  if (gemini) {
    backend <- with_batch_collection_context(run, scoring_run_backend(run, backend))
    check_gemini_batch_run(run, backend)
    if (!dir.exists(batch_submit_claim(run))) {
      stop(errorCondition("Collection requires the original submission claim.",
                          class = "rubricllm_run_identity_error", run = run))
    }
    # Check a saved job against the backend's verified original audit before
    # any credentialed read. An interrupted create may have no R job yet;
    # the backend then recovers only its retained named receipt.
    if (length(run$batch$accepted_jobs)) {
      jobs <- batch_accepted_jobs(run, backend)
      if (!identical(jobs, run$batch$accepted_jobs)) {
        stop(errorCondition("The saved Gemini job does not match its original verified receipt.",
                            class = "rubricllm_run_identity_error", run = run))
      }
    }
    config <- file.path(run$store, "scoring.json")
    if (!isTRUE(fs::file_info(config, follow = FALSE, fail = FALSE)$type == "file")) {
      stop(errorCondition("Collection requires the original scoring.json.",
                          class = "rubricllm_run_storage_error", run = run))
    }
    study_args <- c("--config", config, "--gemini-developer-seal", manifest_sha256)
  }
  anthropic_retry <- anthropic && !legacy_haiku && dir.exists(batch_retry_directory(run))
  retry <- openai_retry || anthropic_retry
  proof_required <- openai || (anthropic && !legacy_haiku)
  proof_args <- character()
  if (proof_required) {
    if (openai) backend <- with_batch_collection_context(run, scoring_run_backend(run, backend))
    # A local selection can exist before admission. Use the retry-capable pin
    # for that store, then let the verified reply identify any follow-up jobs.
    roles <- if (anthropic_retry) anthropic_retry_backend_role else if (openai_retry) {
      openai_wave_backend_role
    } else if (save_reference) {
      c(batch_settled_backend_role, if (anthropic) c(anthropic_retry_backend_role, anthropic_wave_backend_role))
    } else if (openai) {
      "ordinary_openai_batch_backend"
    } else anthropic_direct_batch_roles(run$model)
    check_named_batch_audit_backend(backend, batch_audit_schema(run), run, roles)
    if (!dir.exists(batch_submit_claim(run))) {
      stop(errorCondition("Batch collection requires a submission in the original R store.",
                          class = "rubricllm_run_identity_error", run = run))
    }
    valid_receipt <- if (openai) openai_create_receipt else anthropic_create_receipt
    proof <- batch_create_proof(run, backend, valid_receipt)
    proof_args <- c("--expected-create-proof-sha256", proof$sha256)
  }
  provider <- if (run$provider != "mock") run$provider
  env <- if (!is.null(provider) || !is.null(api_key)) backend_credential_env(provider, api_key)
  args <- c(if (gemini_retry_download) "--gemini-retry-download" else "--wait",
            duration, interval, bounds, fixture, study_args, proof_args,
            if (save_reference && !stream) "--publish-settled-cut")
  response <- batch_call("collect", run, backend, args, api_key = api_key, env = env,
                         timeout = (wait_seconds %||% deadline_seconds %||% 30) + 30,
                         progress = progress)
  if (response$status == "error") batch_command_error(response, run)
  invalid <- function() batch_protocol_error("batch collect", run, attr(response, "exit_status"))
  cut <- response$data[["settled_cut"]]
  if (save_reference && response$status == "partial" && !is.null(cut)) invalid()
  if (proof_required) {
    echo <- response$data$create_proof_sha256
    if (!identical(response$run_id, run$run_id) ||
        !identical(response$data$source_manifest_sha256, manifest_sha256)) invalid()
    # A local interruption can stop collection before the owned job check.
    if (response$status == "partial" && is.null(echo)) return(response)
    if (!identical(echo, proof$sha256) ||
        (if (anthropic_retry) !response$data$batch$accepted_jobs %in% 1:2 else if (retry) {
          response$data$batch$accepted_jobs < 1L
        } else !identical(response$data$batch$accepted_jobs, 1L))) invalid()
    if (!length(run$batch$accepted_jobs)) {
      run$batch$summary <- response$data$batch
      run$batch$create_receipt <- proof$receipt
      run$batch$accepted_jobs <- proof$jobs
      if (openai || batch_ordinary_haiku(run)) run$batch$create_proof_sha256 <- proof$sha256
      run <- save_batch_handle(run, response, "submitted")
    }
  }
  if (gemini && identical(response$data$batch$accepted_jobs, 1L)) {
    prior <- run$batch$accepted_jobs
    run$batch$summary <- response$data$batch
    jobs <- batch_accepted_jobs(run, backend)
    if (!is.null(prior) && length(prior) && !identical(prior, jobs)) invalid()
    run$batch$accepted_jobs <- jobs
    run <- save_batch_handle(run, response, "submitted")
    published <- batch_call("provenance", run, backend)
    if (published$status == "error") batch_command_error(published, run)
    bundle_id <- batch_audit_manifest(published, run)$bundle_id
    audit <- scoring_batch_provenance(run, bundle_id, backend)
    attr(response, "bundle_id") <- bundle_id
    attr(response, "cut_kind") <- "original"
    batch <- response$data$batch
    if (stream && save_reference && response$status == "ok" && !batch$local_stop &&
        batch$missing_members == 0L && batch$unresolved_operations == 0L && batch$conflicts == 0L &&
        gemini_batch_final_cut(run, audit)) {
      candidate <- named_batch_reference(run, audit, schema_version = 3L)
      reference <- save_batch_result_reference(run, candidate, keep_existing = TRUE)
      if (!identical(candidate, reference)) scoring_batch_provenance(run, backend = backend)
      attr(response, "result_reference") <- reference
    }
  }
  if (legacy_haiku) {
    if (!identical(response$data$batch$accepted_jobs, 1L)) invalid()
    attr(response, "bundle_id") <- haiku_batch_audit(run, backend)$bundle_id
    attr(response, "cut_kind") <- "original"
  }
  if (retry && response$data$batch$jobs > 1L) {
    if (!is.null(cut)) invalid()
    if (anthropic_retry && response$data$batch$accepted_jobs == 1L) {
      if (response$status != "partial") invalid()
      response$error$message <- anthropic_retry_pending
    } else {
      response <- collect_batch_retry_audit(run, backend, response, save_reference)
    }
  } else if (save_reference && !stream && response$status == "ok") {
    cut <- batch_settled_cut(cut, run, invalid, proof$sha256)
    verify_batch_audit(run, backend, cut$bundle_id, settled_cut = cut)
    save_batch_result_reference(run, cut)
  }
  if (stream && response$status == "partial" &&
      "collection_retry_download_required" %in% unlist(response$data$collection$codes)) {
    response$error$message <- paste("Automatic Gemini result downloads are paused.",
                                    "Call collect_scoring_batch() on the original run with",
                                    "gemini_retry_download = TRUE for one download.")
  }
  attr(response, "run") <- run
  response
}

with_batch_collection_context <- function(run, operation) {
  tryCatch(
    operation,
    rubricllm_backend_timeout = function(e) {
      e$command <- "batch collect"
      e$run <- e$run %||% run
      stop(e)
    },
    interrupt = function(e) {
      if (inherits(e, "rubricllm_scoring_interrupted") && !is.null(e$run)) stop(e)
      stop(errorCondition("The Batch collection was interrupted. Inspect the original store.",
        class = c("rubricllm_scoring_interrupted", "interrupt"),
        command = "batch collect", run = run))
    }
  )
}

batch_wait_seconds <- function(value, field, maximum = Inf) {
  if (is.null(value)) return(character())
  if (is.object(value) || !is.null(dim(value)) || is.complex(value) ||
      !result_number(value) || value <= 0 || value > maximum) {
    limit <- if (is.finite(maximum)) paste(" up to", format(maximum, scientific = FALSE, trim = TRUE)) else ""
    stop(sprintf("`%s` must be a positive finite number of seconds%s.", field, limit),
         call. = FALSE)
  }
  c(paste0("--", chartr("_", "-", field)),
    trimws(formatC(value, format = "g", digits = 17, decimal.mark = ".")))
}

batch_wait_count <- function(value, field, maximum = Inf) {
  if (is.null(value)) return(character())
  if (!scoring_number(value) || value < 1 || value != trunc(value) || value > maximum) {
    limit <- if (is.finite(maximum)) paste(" up to", format(maximum, scientific = FALSE, trim = TRUE)) else ""
    stop(sprintf("`%s` must be a positive whole number%s.", field, limit), call. = FALSE)
  }
  c(paste0("--", chartr("_", "-", field)), sprintf("%.0f", value))
}

batch_wait_backend <- function(run, backend, args, progress) {
  sealed <- "--openai-study-seal" %in% args
  continuation <- "--gemini-retry-download" %in% args
  flags <- c(if (continuation) "--gemini-retry-download" else {
               c("--wait", "--wait-seconds", "--poll-interval-seconds")
             },
             intersect(c("--deadline-seconds", "--max-polls", "--max-io-steps", "--max-result-rows",
                         "--expected-create-proof-sha256", "--publish-settled-cut",
                         "--advance-waves", "--original-only"), args),
             if (sealed) c("--config", "--openai-study-seal"),
             if ("--gemini-developer-seal" %in% args) c("--config", "--gemini-developer-seal"))
  required <- function() {
    pin <- if (batch_anthropic_waves(run)) {
      paste(c(anthropic_large_input_wave_role, anthropic_wave_backend_role), collapse = "` or `")
    } else if ("--advance-waves" %in% flags) {
      paste(c(openai_wave_wait_backend_role, openai_expanded_wave_role), collapse = "` or `")
    } else if ("--gemini-retry-download" %in% flags) gemini_batch_stream_role else if (
      "--gemini-developer-seal" %in% flags) "ordinary_gemini_batch_backend" else if (
      "--publish-settled-cut" %in% flags) batch_settled_backend_role else if (
      batch_ordinary_openai(run)) "ordinary_openai_batch_backend" else if (
      batch_ordinary_sonnet(run) || "--expected-create-proof-sha256" %in% flags
    ) "ordinary_anthropic_batch_backend" else if (
      batch_ordinary_haiku(run)) "ordinary_haiku_batch_backend" else if (isTRUE(progress)) {
      "batch_progress_backend"
    } else if (sealed) {
      "openai_direct_batch_backend"
    } else "batch_wait_backend"
    batch_unsupported(paste0(
      "Set `backend` to the JudgmentLLM console from the `", pin, "` wheel ",
      "in `compatibility.json`. Its `batch collect --help` must list ",
      paste0("`", flags, "`", collapse = ", "), "."
    ), run)
  }
  if (isTRUE(progress)) flags <- c(flags, "--progress-jsonl")
  if (is.null(backend)) required()
  backend <- scoring_run_backend(run, backend)
  help <- run_backend_process(
    backend$executable, c("batch", "collect", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "160"), timeout = 5
  )
  has_flag <- function(flag) {
    grepl(paste0("(^|[[:space:]])", flag, "([[:space:]]|$)"), help$stdout, perl = TRUE)
  }
  if (!identical(help$status, 0L) || !all(vapply(flags, has_flag, logical(1)))) required()
  backend$progress <- isTRUE(progress) ||
    (is.null(progress) && (.Platform$OS.type == "unix" || batch_study_waves(run)) && rubric_interactive() &&
       has_flag("--progress-jsonl"))
  backend
}
