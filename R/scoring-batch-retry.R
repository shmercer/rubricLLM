#' Inspect or retry eligible requests from a saved Batch run
#'
#' @inheritParams submit_scoring_batch
#' @param page_size Between 1 and 256 verified physical requests per managed
#'   inspection page.
#' @param cursor A continuation returned by the previous managed inspection
#'   page. Start again if the saved evidence changes.
#' @param action On a retry-capable managed run, use `retry` for the first
#'   selection, `new` for a different disjoint selection, `resume` to continue
#'   saved work, or `outcome` to read its current disposition offline.
#' @param item_ids Optional character vector of original essay IDs. Each
#'   selected essay contributes all its eligible requests. A grouped request
#'   includes every trait in that request. Omit to retry all eligible requests.
#' @param inspect Return a credential-free eligibility table instead of
#'   authorizing a retry. Use the returned cursor to read further pages.
#' @param bundle_id Optional original OpenAI named cut returned by collection,
#'   for wave inspection. Omit to inspect the saved settled original cut.
#' @param timeout Maximum time in seconds to wait for the retry subprocess.
#'   With `wait_seconds`, the default allows at least 30 seconds beyond the
#'   backend wait for startup and reporting.
#' @param progress Logical scalar or `NULL` for interactive defaults.
#'   Show progress during inspection, verification and retry dispatch.
#' @param wait_seconds Optional positive wait of up to 86,400 seconds. With
#'   the reviewed `openai_retry_wait_backend` or `anthropic_retry_wait_backend`
#'   console, collect and advance an already registered multi-job retry.
#'   Use the same saved original cut and essay IDs, or omit the IDs again
#'   if the original call omitted them. For one registered Anthropic
#'   follow-up job on an original wave seal above 4 MiB per job, select
#'   `anthropic_large_input_retry_wait_backend` and supply the same explicit
#'   `item_ids` used to register the retry.
#' @return For a retry-capable managed run, inspection returns a list with
#'   separate scientific and physical counts, verified dispositions, group
#'   membership and the next cursor when available. Explicit work returns the
#'   run control response. Offline outcome reads include the saved operation
#'   disposition and observed usage counters. For a historical run, Gemini Developer inspection on the consolidated build, a list
#'   of candidate records with the backend's dispatch qualification status.
#'   For Responses and Messages inspection, a data frame with one row per original physical
#'   request, its essay and traits, eligibility and the backend reason.
#'   For Messages and wave runs, `task_ids` identifies the planned tasks. Essay and trait
#'   labels come from results at that cut and may be missing on partial cuts.
#'   The partitioned retry backends also report the stable `request_uid`.
#'   `dispatch_ready` requires an eligible row in the saved settled original
#'   cut. OpenAI wave inspection also checks current local status. A previous
#'   retry awaiting settlement blocks a new selection. `NA` means current
#'   readiness is unavailable. JudgmentLLM checks evidence and account at dispatch.
#'   For dispatch or recovery, the backend response with counts for eligible,
#'   selected, retried, successful and remaining physical requests. On the
#'   partitioned retry backends, `next_action` gives guidance for the saved run.
#'   When the selection spans jobs, `data$retry_shard_ids` lists their IDs in
#'   dispatch order and `data$create_receipt` is the latest verified acceptance
#'   available to this call. The named audit has each job's receipt.
#'   With `wait_seconds`, `status = "ok"` means all jobs in this selection
#'   have verified terminal collection. Some requests may still have ended
#'   in failure. A partial response can already have accepted receipts for
#'   every job while results are pending.
#' @details For newly prepared managed Batch runs, verified OpenAI Responses
#'   and Anthropic Messages member expirations and Gemini Developer code 14
#'   can be retried explicitly or by a run that opted into automatic retry.
#'   Verified Anthropic server errors and Gemini Developer code 13 require
#'   an explicit selection. All routes share one additional physical attempt
#'   per original. Use `resume` for the active selection and `new` for a
#'   later disjoint selection. Older Gemini Developer seals retain original
#'   execution, recovery and candidate inspection.
#'
#'   Use the reviewed `batch_retry_uid_file_backend` wheel for historical large
#'   selections on supported Responses and Messages Batch runs. The
#'   `anthropic_verified_original_wave_wait_backend` wheel also supports
#'   large Messages selections. Pass essay IDs as usual. rubricLLM handles
#'   the temporary selector automatically.
#'   Supports ordinary Luna and Terra Responses Batch, including bounded follow-up
#'   jobs on wave runs with `openai_partitioned_retry_backend`. The historical `openai_wave_retry_backend` and
#'   `ordinary_openai_multi_job_backend` wheels retain their one-job retry
#'   support. See `compatibility.json`.
#'   Finish all original waves and save the original cut with
#'   `collect_scoring_batch(save_reference = TRUE)` before dispatch.
#'   A Responses wave expiration can already be eligible in a named partial cut.
#'   For direct Haiku 5.5 and Sonnet 5.5 Messages original waves, use
#'   `anthropic_verified_original_wave_wait_backend` or
#'   `anthropic_partitioned_retry_backend` for bounded follow-up jobs, or
#'   `anthropic_retry_wait_backend` (JudgmentLLM #273) for timed recovery.
#'   For a Messages wave run sealed above 4 MiB, use
#'   `anthropic_large_input_retry_backend` (JudgmentLLM #276). Repeat the
#'   same explicit retry without `wait_seconds` to reconcile acceptance
#'   or advance the saved selection after collection. For timed continuation
#'   of a registered selection that fits one follow-up job, use
#'   `anthropic_large_input_retry_wait_backend` (JudgmentLLM #279) after
#'   registering the explicit selection with #276. Keep the original store,
#'   settled reference, essay IDs and key. Repeat the call with
#'   `wait_seconds` after interruption or timeout. Use the same #279 console
#'   for collect-only and to reopen the original and cumulative cuts.
#'   The historical `anthropic_wave_retry_backend` and
#'   `anthropic_batch_retry_backend` wheels retain their one-job retry support.
#'   Use the original Anthropic key and save the settled original cut.
#'   Submit the complete intended essay selection on the first call. A Messages
#'   run has one retry authorization for that selection, including its follow-up jobs.
#'   Review `reason` for ineligible requests or a used retry slot.
#'   For Responses, use the original OpenAI key and keep the original store and inputs.
#'
#'   Repeat the same call with the same essay selection after interruption,
#'   timeout or unresolved acceptance. The saved selection and retry identity
#'   are reused. JudgmentLLM verifies the original account, receipts and
#'   eligibility and checks any previous create intent. For Anthropic, a retained
#'   acknowledgment can be recovered. Uncertain acceptance without a retained
#'   acknowledgment stays unresolved. Keep the original run and selection.
#'   If JudgmentLLM refuses the original credential before a first dispatch,
#'   a later call can check eligibility again. A credential refusal during
#'   recovery leaves the saved selection available for the original key.
#'   A verified expiration is the evidence for replay. Pending, disputed
#'   and successful requests have no retry authority.
#'   The partitioned retry backends split a larger selection using the original
#'   run's saved limits. Each explicit retry call advances at most one job.
#'   Collect accepted jobs from the same saved run, then repeat the exact
#'   retry call to advance when the prior job has settled or to reconcile
#'   uncertain acceptance. On Responses, reconcile and collect an existing
#'   retry before starting a different selection. If a competing retry was refused and
#'   verified as unregistered, a later call checks current eligibility again.
#'   To wait and advance an already registered multi-job Responses or Messages
#'   selection, repeat the exact call with `wait_seconds` and the original key.
#'   JudgmentLLM collects accepted jobs and verifies the preceding jobs before
#'   it can dispatch a follow-up. An unresolved acknowledgment can end the
#'   wait early. Repeat the same timed call to continue. If the original call
#'   was interrupted before registration, repeat it without `wait_seconds`
#'   to complete registration.
#'
#'   Collection only recovers and collects accepted follow-up jobs. Reopen a
#'   partial combined cut with `include_retries = TRUE` and its returned bundle ID.
#'   `collect_scoring_batch(save_reference = TRUE)` saves a combined cut
#'   after collection settles. Reopen it with
#'   `scoring_batch_provenance(include_retries = TRUE)`.
#' @seealso [collect_scoring_batch()], [scoring_batch_usage()]
#' @export
retry_scoring_batch <- function(run, item_ids = NULL, backend = NULL, api_key = NULL,
                                inspect = FALSE, timeout = 60, progress = NULL, bundle_id = NULL,
                                wait_seconds = NULL, action = "retry", page_size = 128L, cursor = NULL) {
  if (!credential_choice(action, c("retry", "new", "resume", "outcome"))) {
    stop("Choose a supported Batch retry action.", call. = FALSE)
  }
  deadline <- if (!missing(timeout)) scoring_deadline(timeout)
  if (!live_flag(inspect)) stop("`inspect` must be TRUE or FALSE.", call. = FALSE)
  wait_args <- batch_wait_seconds(wait_seconds, "wait_seconds", maximum = 86400)
  waiting <- length(wait_args) > 0L
  if (!(is.numeric(page_size) && length(page_size) == 1L && is.finite(page_size)) || page_size != floor(page_size) ||
      page_size < 1L || page_size > 256L) {
    stop("Choose a retry page size from 1 to 256.", call. = FALSE)
  }
  if (!is.null(cursor) && (!is.character(cursor) || length(cursor) != 1L ||
      is.na(cursor) || !grepl("^[0-9a-f]{64}:([0-9a-f]{48}:)?[1-9][0-9]{0,10}$", cursor))) {
    stop("Use a cursor returned by retry inspection.", call. = FALSE)
  }
  if (!inspect && (page_size != 128L || !is.null(cursor))) {
    stop("Use page controls with retry inspection.", call. = FALSE)
  }
  if (inspect && waiting) stop("Omit `wait_seconds` for offline retry inspection.", call. = FALSE)
  if (inspect && (!is.null(item_ids) || !is.null(api_key))) {
    stop("Omit `item_ids` and `api_key` for offline retry inspection.", call. = FALSE)
  }
  if (!is.null(item_ids)) {
    item_ids <- assessment_text(item_ids, "item_ids", kind = "id")
    if (!length(item_ids)) stop("`item_ids` must contain at least one essay ID.", call. = FALSE)
    assessment_unique(item_ids, "item_ids")
  }
  item_ids <- as.list(sort(unname(item_ids %||% character()), method = "radix"))
  inspection_progress <- scoring_work_progress(progress, "Batch retry")
  progress <- !is.null(inspection_progress)
  run <- scoring_saved_handle(run)
  batch_require_qualified_cache(run)
  study <- batch_study_waves(run)
  if (study && missing(timeout)) timeout <- 3600
  if (waiting && missing(timeout)) timeout <- max(timeout, wait_seconds + 30)
  live_timeout(timeout)
  if (study) {
    selected_backend <- scoring_run_backend(run, backend, deadline)
    check_study_batch_backend(run, selected_backend, inspect = inspect || action == "outcome")
    if (is.null(bundle_id) && scoring_progress_capability(
      selected_backend, "managed-native-batch-retry-v1", deadline
    )) {
      if (action %in% c("resume", "outcome") && length(item_ids)) {
        stop("Use the saved run without essay IDs for this retry action.", call. = FALSE)
      }
      if (action == "outcome" && (!is.null(api_key) || waiting)) {
        stop("An offline retry outcome does not take credentials or a wait window.", call. = FALSE)
      }
      selector <- if (length(item_ids) > 32L) {
        path <- tempfile("native-batch-selection-")
        on.exit(unlink(path), add = TRUE)
        if (!file.create(path) || !Sys.chmod(path, "0600")) {
          stop("Could not protect the temporary retry selector.", call. = FALSE)
        }
        writeLines(enc2utf8(unlist(item_ids, use.names = FALSE)), path, useBytes = TRUE)
        paste0("--item-id-file=", path)
      } else if (length(item_ids)) paste0("--item-id=", unlist(item_ids, use.names = FALSE))
      page <- c(if (page_size != 128L) paste0("--page-size=", page_size),
                if (!is.null(cursor)) paste0("--cursor=", cursor))
      args <- c(if (inspect) "--inspect" else paste0("--action=", action),
                selector, page,
                wait_args)
      reply <- batch_call("retry", run, selected_backend, args, api_key = api_key,
                          timeout = Inf, progress = progress, reporter = inspection_progress, deadline = deadline)
      if (reply$status == "error") batch_command_error(reply, run)
      if (inspect) return(reply$data)
      return(reply)
    }
    if (run$provider == "gemini") {
      if (!inspect || action != "retry") {
        batch_unsupported("This saved Gemini Batch seal uses its original recovery and inspection interface.", run)
      }
      return(inspect_study_gemini_retry(run, backend, bundle_id))
    }
  }
  if (page_size != 128L || !is.null(cursor)) {
    stop("This saved Batch uses the historical inspection interface.", call. = FALSE)
  }
  if (action != "retry") batch_unsupported("This saved run uses the historical retry interface.", run)
  waves <- batch_original_waves(run)
  openai_waves <- batch_openai_waves(run)
  if (waiting && !(openai_waves || batch_anthropic_waves(run))) {
    batch_unsupported("Retry wait requires an ordinary OpenAI Responses or Anthropic Messages Batch wave run.", run)
  }
  if (!is.null(bundle_id) && !((openai_waves || study) && inspect && result_sha256(bundle_id))) {
    stop("`bundle_id` is available for inspection of original OpenAI wave cuts. For Anthropic, save the settled original cut first.", call. = FALSE)
  }
  anthropic <- identical(run$provider, "anthropic")
  backend <- if (anthropic) anthropic_retry_backend(run, backend, waiting = waiting, reading = inspect) else
    openai_retry_backend(run, backend, waiting = waiting)
  single_wait <- waiting && isTRUE(backend$anthropic_large_input_retry_wait)
  if (single_wait && !length(item_ids)) {
    stop(errorCondition("Supply the same explicit essay IDs used to register the Anthropic retry.",
                        class = "rubricllm_batch_retry_selection_error", run = run))
  }
  if (!is.null(bundle_id)) {
    if (!is.null(inspection_progress)) inspection_progress("Verifying the original cut for retry inspection")
    audit <- read_batch_wave_audit(run, backend, bundle_id, progress = inspection_progress)
    cut <- batch_wave_reference(run, audit)
    saved <- if (file.exists(batch_result_reference_path(run))) read_retry_original(run)
    ready <- identical(cut, saved)
    if (ready) check_batch_wave_complete(run, audit)
    return(batch_retry_inspect(run, backend, cut, audit, ready, progress = inspection_progress)$requests)
  }
  cut <- read_retry_original(run)
  if (!is.null(inspection_progress)) inspection_progress("Verifying the original cut")
  audit <- if (waves) read_batch_wave_audit(run, backend, cut$bundle_id, cut,
                                         progress = inspection_progress)
  if (anthropic && !waves) {
    proof <- batch_create_proof(run, backend, anthropic_create_receipt)
    if (!identical(proof$sha256, cut$create_proof_sha256)) {
      batch_result_reference_error("The settled cut differs from the original Anthropic create proof.", run)
    }
  } else if (!waves) {
    batch_create_proof(run, backend, openai_create_receipt)
  }
  if (inspect) {
    return(batch_retry_inspect(run, backend, cut, audit, ready = TRUE,
                               progress = inspection_progress)$requests)
  }
  # Wave references predate retry. Read the ordered receipt commitment through
  # the offline inspector and pin it in the saved selection.
  selection <- if (anthropic && waves) batch_retry_inspect(run, backend, cut, audit, ready = FALSE)

  manifest <- jsonlite::read_json(run$batch$manifest)
  config <- if (identical(manifest$capture, "minimal")) {
    path <- file.path(run$store, "scoring.json")
    if (!isTRUE(fs::file_info(path, follow = FALSE, fail = FALSE)$type == "file")) {
      batch_result_reference_error("Retry with minimal capture requires the original scoring.json.", run)
    }
    c("--config", path)
  }
  provider_capability <- if (anthropic) "anthropic-messages-expiration-retry-v1" else
    "openai-responses-wave-retry-v1"
  backend$retry_uid_file <- scoring_progress_capability(backend, "batch-retry-request-uid-file-v1") &&
    scoring_progress_capability(backend, provider_capability)
  env <- backend_credential_env(run$provider, api_key)
  pending <- batch_retry_selection(run, backend, cut, audit, item_ids, selection, config, progress,
                                   saved_only = waiting && !study)
  plan <- pending$plan
  if (single_wait) {
    status <- batch_call("status", run, backend)
    if (status$status == "error") batch_command_error(status, run)
    # The public status includes registered follow-up jobs even before create.
    # The wait console separately verifies the exact command against its plan.
    check_anthropic_large_retry_jobs(run, status$data$batch$jobs)
  }
  response <- with_batch_retry_arguments(run, pending$arguments, function(args) {
    batch_call("retry", run, backend, c(args, wait_args), api_key = api_key, env = env,
               timeout = timeout, progress = progress, reporter = inspection_progress)
  })
  if (response$status == "error") {
    # A replay can already have registered the same retry ID.
    if (pending$first && identical(response$run_id, run$run_id) &&
        identical(attr(response, "exit_status"), 2L) && is.null(response$run_status) &&
        identical(response$error$retryable, FALSE)) {
      error <- response$error
      refusal <- if (identical(error$category, "retry_account_unverified")) {
        "account_refused"
      } else if (anthropic &&
                 identical(error$category, "validation") &&
                 error$message %in% anthropic_retry_limit_refusals) {
        "selection_too_large"
      } else if (openai_waves && identical(error$category, "unsupported_capability") &&
                 identical(error$message, openai_wave_retry_guidance[["job_limit"]])) {
        "selection_too_large"
      } else if (openai_waves && identical(error$category, "validation") &&
                 identical(error$message, openai_wave_retry_guidance[["retry_pending"]])) {
        # The capacity guard also runs after registration. The pinned
        # inspector marks each registered request superseded, so require
        # fresh evidence that every request in this plan is still eligible.
        current <- batch_retry_inspect(run, backend, cut, audit, ready = FALSE)
        if (all(unlist(plan$request_uids) %in% current$request_uids[current$requests$eligible])) {
          "retry_pending"
        }
      }
      if (!is.null(refusal)) {
        write_batch_retry_document(retry_decision(plan, refusal), pending$decision_path, run)
      }
    }
    batch_command_error(response, run)
  }
  anthropic_partitioned <- isTRUE(backend$anthropic_partitioned_retry)
  partitioned <- isTRUE(backend$openai_partitioned_retry) || anthropic_partitioned
  if (study) {
    check_study_retry_dispatch(response, run, plan, audit)
  } else {
    check_batch_retry_dispatch(response, run, plan, partitioned = partitioned, waiting = waiting,
                               single_wait = single_wait)
  }
  if (waiting) {
    response$next_action <- if (response$status == "ok") {
      "Collection for this selection settled. Use collect_scoring_batch(save_reference = TRUE)."
    } else if (anthropic_partitioned && response$data$batch$unresolved_operations > 0L) {
      anthropic_retry_pending
    } else {
      paste("Repeat the same retry_scoring_batch() call with wait_seconds to continue the saved selection.",
            "Use collect_scoring_batch() to read accepted jobs without advancing the retry.")
    }
    if (response$status == "partial") response$error$message <- response$next_action
  } else if (partitioned) {
    if (response$status == "partial") {
      response$next_action <- if (anthropic_partitioned && response$data$batch$unresolved_operations > 0L) {
        anthropic_retry_pending
      } else if (response$data$retried_requests == 0L) {
        "Repeat the same retry_scoring_batch() call to reconcile or advance the saved selection."
      } else batch_retry_collect_next
      response$error$message <- response$next_action
    } else {
      response$next_action <- paste("All jobs in this selection were accepted.",
                                    "Use collect_scoring_batch(save_reference = TRUE).")
    }
  }
  if (anthropic && !partitioned && response$status == "partial") response$error$message <- anthropic_retry_pending
  if (!is.null(inspection_progress)) inspection_progress("Saved retry outcome verified")
  response
}

batch_retry_selection <- function(run, backend, cut, audit, item_ids, selection = NULL,
                                  config = character(), progress = FALSE, saved_only = FALSE) {
  directory <- batch_retry_directory(run)
  key <- retry_digest(list(cut, item_ids))
  members <- if (isTRUE(backend$anthropic_partitioned_retry)) backend$anthropic_retry_members else
    if (batch_openai_waves(run)) length(audit$members)
  limit <- if (length(members)) {
    # Allow the sealed number of 72-byte request UIDs, JSON framing, and
    # the exact UTF-8 essay selection supplied on this call (including CRLF).
    item_bytes <- nchar(rubric_encode_json(item_ids, indent = 2L), type = "bytes")
    sealed_limit <- 4096 + 81 * members + item_bytes + length(item_ids)
    if (batch_openai_waves(run)) sealed_limit <- max(1048576L, sealed_limit)
    min(.Machine$integer.max - 1L, sealed_limit)
  } else 1048576L
  original <- cut
  if (batch_anthropic_waves(run)) original$create_proof_sha256 <- selection$create_proof_sha256
  slot <- 1L
  repeat {
    suffix <- if (slot == 1L) "" else paste0("-", slot)
    path <- file.path(directory, paste0("selection-", key, suffix, ".json"))
    decision_path <- paste0(path, ".decision")
    plan <- read_batch_retry_document(path, run, limit)
    first <- FALSE
    arguments <- NULL
    if (is.null(plan)) {
      if (saved_only) {
        stop(errorCondition(
          paste("No saved Batch retry matches these essay IDs.",
                "Use the same selection as the call that registered the retry."),
          class = "rubricllm_batch_retry_selection_error", run = run))
      }
      selection <- selection %||% batch_retry_inspect(run, backend, cut, audit, ready = FALSE)
      keep <- selection$requests$eligible
      selected_items <- unlist(item_ids)
      if (length(item_ids)) keep <- keep & selection$requests$item_id %in% selected_items
      if (any(keep) && all(selected_items %in% selection$requests$item_id[keep])) {
        requests <- as.list(sort(selection$request_uids[keep], method = "radix"))
        candidate <- list(schema_version = 1L, original = original, item_ids = item_ids,
                          request_uids = requests, retry_id = retry_digest(list(key, requests)))
        candidate_arguments <- batch_retry_arguments(run, backend, candidate, config, progress)
        dir.create(directory, showWarnings = FALSE, mode = "0700")
        saved <- write_batch_retry_document(candidate, path, run, claim = TRUE, limit = limit)
        plan <- saved$document
        first <- saved$created
        if (identical(plan, candidate)) arguments <- candidate_arguments
      } else {
        # A racing caller may already have saved this selection and claimed it.
        plan <- read_batch_retry_document(path, run, limit)
        if (is.null(plan)) {
          reason <- if (length(item_ids)) "Every selected essay must have a verified eligible request." else
            "No original requests have a verified eligible failure."
          if (identical(run$provider, "anthropic") && any(selection$requests$reason == "retry_slot_used")) {
            reason <- paste("The single Anthropic retry slot is already used.",
                            "Collect the accepted retry or repeat the original selection to recover it.")
          }
          stop(errorCondition(paste(reason,
                                    "Inspect the original run with retry_scoring_batch(inspect = TRUE)."),
                              class = "rubricllm_batch_retry_selection_error", run = run))
        }
      }
    }
    requests <- plan[["request_uids"]]
    if (!identical(plan[["schema_version"]], 1L) || !identical(plan[["original"]], original) ||
        !identical(plan[["item_ids"]], item_ids) || !retry_identity_list(requests) ||
        !identical(plan[["retry_id"]], retry_digest(list(key, requests)))) {
      batch_result_reference_error("Invalid or mismatched saved Batch retry selection.", run)
    }

    # Reopening must commit to this selection before launching the backend.
    # If it races the first caller's refusal, both observe the same winner.
    preserve <- retry_decision(plan, "preserve")
    decision <- if (first) preserve else read_batch_retry_document(decision_path, run)
    if (is.null(decision) && saved_only) decision <- preserve
    if (is.null(decision)) {
      arguments <- arguments %||% batch_retry_arguments(run, backend, plan, config, progress)
      decision <- write_batch_retry_document(preserve, decision_path, run)
    }
    if (identical(decision, preserve)) {
      return(list(plan = plan, first = first, decision_path = decision_path,
                  arguments = arguments %||% batch_retry_arguments(run, backend, plan, config, progress)))
    }
    refused <- c("account_refused",
                 if (run$provider == "anthropic" || batch_openai_waves(run)) "selection_too_large",
                 if (batch_openai_waves(run)) "retry_pending")
    if (!any(vapply(refused, function(reason) identical(decision, retry_decision(plan, reason)),
                    logical(1)))) {
      batch_result_reference_error("Invalid saved Batch retry selection decision.", run)
    }
    slot <- slot + 1L
  }
}

batch_partitioned_retry_identity <- function(identity, roles) {
  any(vapply(c(roles, batch_retry_file_role), function(role) {
    backend_identity_matches(identity, read_backend_pin(role))
  }, logical(1)))
}

batch_retry_arguments <- function(run, backend, plan, config, progress) {
  fail <- function(message) {
    stop(errorCondition(message, class = "rubricllm_batch_retry_selection_error", run = run))
  }
  requests <- unlist(plan$request_uids, use.names = FALSE)
  if (!is.character(requests) || !length(requests) || anyNA(requests) ||
      anyDuplicated(requests) ||
      !all(grepl("\\Arequest-[0-9a-f]{64}\\z", requests, perl = TRUE, useBytes = TRUE))) {
    fail("Batch retry requires distinct original request UIDs from the verified audit.")
  }
  limit <- if (batch_study_waves(run)) backend$study_retry_members else 16384L
  if (!result_count(limit) || limit < 1L) fail("The sealed Batch retry selector limit is unavailable.")
  if (length(requests) > limit) fail("The selection exceeds the sealed original request count limit.")

  args <- c(retry_original_args(run, plan$original), "--retry-id", plan$retry_id, config)
  if (isTRUE(backend$retry_uid_file)) {
    return(list(args = args, bytes = batch_retry_uid_bytes(requests)))
  }

  args <- c(args, paste0("--request-uid=", requests))
  command <- c(backend$executable, "batch", "retry", "--run", run$run_id, "--store", run$store,
               args, "--json", if (progress) "--progress-jsonl")
  if (!batch_retry_legacy_fits(command)) {
    fail(paste("This selection is too large for the installed JudgmentLLM command line.",
               "Use the reviewed `batch_retry_uid_file_backend` wheel on the same saved run,",
               "or select fewer essays before dispatch."))
  }
  list(args = args)
}

batch_retry_uid_bytes <- function(requests) {
  charToRaw(paste0(paste(requests, collapse = "\n"), "\n"))
}

batch_retry_legacy_fits <- function(args, os_type = .Platform$OS.type) {
  bytes <- nchar(enc2utf8(args), type = "bytes")
  if (os_type == "windows") {
    # Allow for processx's quotes and escaped backslashes within the Windows
    # command-line limit. UTF-8 byte lengths bound UTF-16 code-unit counts.
    unescaped <- nchar(gsub('["\\\\]', "", enc2utf8(args), perl = TRUE), type = "bytes")
    return(sum(bytes + (bytes - unescaped) + 3) < 30000L)
  }
  # Leave space for the launcher, environment and pointers under the common
  # 128 KiB POSIX process budget.
  sum(bytes + 9) < 96 * 1024L
}

with_batch_retry_arguments <- function(run, arguments, dispatch) {
  if (is.null(arguments$bytes)) return(dispatch(arguments$args))
  fail <- function() {
    stop(errorCondition("Could not write a private Batch retry selector in the R temporary directory.",
                        class = "rubricllm_batch_retry_selection_error", run = run))
  }
  scratch <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  if (identical(scratch, run$store) || fs::path_has_parent(scratch, run$store)) fail()
  directory <- tempfile("rubric-batch-retry-", tmpdir = scratch)
  suspendInterrupts({
    if (!dir.create(directory, showWarnings = FALSE, mode = "0700")) fail()
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  })
  path <- file.path(directory, "selected requests.txt")
  tryCatch({
    if (!file.create(path) || (.Platform$OS.type == "unix" && !Sys.chmod(path, "0600"))) fail()
    writeBin(arguments$bytes, path)
    if (!isTRUE(file.info(path)$size == length(arguments$bytes))) fail()
  }, error = function(e) fail(), warning = function(w) fail())
  dispatch(c(arguments$args, "--request-uid-file", path))
}

openai_wave_retry_guidance <- c(
  original_pending = "Collect and verify all original OpenAI Batch waves before retrying",
  retry_pending = "Reconcile and collect the existing OpenAI Batch retry before starting another",
  job_limit = "Select fewer request UIDs to fit the retry within one sealed OpenAI Batch job",
  wait_unregistered = "Retry wait requires a registered multi-job retry selection"
)

batch_retry_collect_next <- paste(
  "Collect accepted jobs with collect_scoring_batch(save_reference = TRUE).",
  "Repeat the same retry_scoring_batch() call to reconcile or advance the saved selection."
)

batch_retry_report_next <- paste(
  "Read combined scores and usage with scoring_batch_provenance() and",
  "scoring_batch_usage(), using include_retries = TRUE and the returned bundle ID."
)

retry_decision <- function(plan, decision) {
  list(schema_version = 1L, retry_id = plan$retry_id, decision = decision)
}

openai_retry_directory <- function(run) file.path(run$store, ".rubricllm-openai-retry")

batch_retry_directory <- function(run) {
  if (identical(run$provider, "anthropic")) {
    file.path(run$store, ".rubricllm-anthropic-retry")
  } else openai_retry_directory(run)
}

retry_original_args <- function(run, cut) {
  c("--bundle-id", cut$bundle_id,
    if (identical(run$provider, "anthropic") && !is.null(cut$create_proof_sha256)) c("--expected-create-proof-sha256", cut$create_proof_sha256))
}

read_retry_original <- function(run) {
  guidance <- if (batch_openai_waves(run)) {
    paste("Finish all original waves, then save the original cut with",
          "collect_scoring_batch(save_reference = TRUE) before retrying.",
          "Use inspect = TRUE with the named bundle_id to inspect a partial cut.")
  } else if (batch_anthropic_waves(run)) {
    "Finish all original Anthropic jobs and collect with save_reference = TRUE before retrying."
  } else "Collect the original job with collect_scoring_batch(save_reference = TRUE) before retrying."
  read_batch_result_reference(
    run, guidance
  )
}

openai_retry_backend <- function(run, backend, waiting = FALSE) {
  waves <- batch_openai_waves(run)
  if (!identical(run$mode, "batch_native") || (!batch_ordinary_openai(run) && !(waves && batch_direct_responses(run)))) {
    batch_unsupported("Retry requires ordinary OpenAI Responses or direct Anthropic Messages native Batch.", run)
  }
  if (!waves && (!openai_create_receipt(run$batch$create_receipt) ||
      !result_sha256(run$batch$create_proof_sha256) || length(run$batch$accepted_jobs) != 1L)) {
    batch_result_reference_error("Retry requires the original verified create receipt. Collect the original job first.", run)
  }
  backend <- scoring_run_backend(run, backend)
  if (batch_study_waves(run)) {
    return(study_retry_backend(run, backend))
  }
  roles <- if (waiting) openai_retry_wait_role else if (waves) openai_wave_retry_backend_role else
    openai_wave_backend_role
  identity <- check_named_batch_audit_backend(backend, 2L, run, roles)
  backend$openai_partitioned_retry <- waves &&
    batch_partitioned_retry_identity(identity, openai_partitioned_retry_role)
  if (waves && !scoring_progress_capability(backend, "openai-responses-wave-retry-v1")) {
    batch_unsupported("The reviewed JudgmentLLM console must advertise OpenAI wave retry support.", run)
  }
  if (waiting && !scoring_progress_capability(backend, "openai-responses-wave-retry-wait-v1")) {
    batch_unsupported("The reviewed JudgmentLLM console must advertise OpenAI retry wait support.", run)
  }
  backend
}

retry_digest <- function(value) digest::digest(rubric_encode_json(value), algo = "sha256",
                                                serialize = FALSE)

retry_identity_list <- function(value) {
  is.list(value) && is.null(names(value)) && length(value) > 0L &&
    all(vapply(value, function(id) result_string(id) && nzchar(id), logical(1))) &&
    !anyDuplicated(value)
}

read_batch_retry_document <- function(path, run, limit = 1048576L) {
  directory <- dirname(path)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$type)) return(NULL)
  invalid <- function() batch_result_reference_error("Invalid saved Batch retry document.", run)
  if (!identical(normalizePath(directory, winslash = "/", mustWork = FALSE), directory) ||
      !isTRUE(info$type == "file") || !result_count(info$size) || info$size > limit) invalid()
  document <- tryCatch({
    bytes <- readBin(path, "raw", n = info$size + 1)
    if (length(bytes) != info$size) invalid()
    jsonlite::parse_json(rawToChar(bytes))
  }, error = function(e) invalid(), warning = function(w) invalid())
  if (!live_object(document) || !length(document)) invalid()
  document
}

write_batch_retry_document <- function(document, path, run, claim = FALSE, limit = 1048576L) {
  directory <- dirname(path)
  if (!identical(normalizePath(directory, winslash = "/", mustWork = FALSE), directory) ||
      !isTRUE(fs::file_info(directory, follow = FALSE, fail = FALSE)$type == "directory")) {
    batch_result_reference_error("The saved Batch retry directory is unavailable.", run)
  }
  # A racing caller must reuse the already published document. No partially
  # written selection or receipt can replace an earlier one.
  created <- FALSE
  if (is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
    too_large <- function() batch_result_reference_error("The Batch retry document exceeds its size limit.", run)
    json <- enc2utf8(rubric_encode_json(document))
    if (nchar(json, type = "bytes") + 1 > limit) too_large()
    staged <- tempfile(".new-", tmpdir = directory)
    on.exit(unlink(staged))
    write_live_document(json, staged, run)
    if (!isTRUE(file.info(staged)$size <= limit)) too_large()
    created <- isTRUE(suppressWarnings(file.link(staged, path)))
  }
  saved <- read_batch_retry_document(path, run, limit)
  if (is.null(saved)) batch_result_reference_error("Could not save the Batch retry document.", run)
  if (claim) list(document = saved, created = created) else saved
}

batch_retry_inspect <- function(run, backend, cut, audit, ready, progress = NULL) {
  if (!is.null(progress)) progress("Inspecting retry eligibility for the original cut")
  waves <- batch_original_waves(run)
  anthropic <- identical(run$provider, "anthropic")
  if (waves) {
    usage <- batch_usage_rows(audit)
    assessments <- audit$results
  } else {
    scratch <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
    if (identical(scratch, run$store) || fs::path_has_parent(scratch, run$store)) {
      stop("Use an R temporary directory outside the original Batch store.", call. = FALSE)
    }
    schedule <- verified_rubric_batch_schedule(run, backend, cut$bundle_id, cut, scratch,
                                               batch_audit_schema(run), progress = progress)
    usage <- batch_usage_rows(schedule$audit)
    assessments <- rubric_batch_assessments(schedule$rows, schedule$audit, usage, run)
  }
  invalid <- function() batch_protocol_error("batch retry", run)
  hashes <- c("bundle_id", "audit_manifest_sha256", "source_manifest_sha256")
  proof <- if (anthropic) "create_proof_sha256"
  if (anthropic && !waves) hashes <- c(hashes, proof)
  read_page <- function(response, uids) {
    data <- response$data
    rows <- data[["requests"]]
    if (!identical(response$run_id, run$run_id) ||
        !result_has_fields(data, c(unique(c(hashes, proof)), "requests")) ||
        !identical(data[hashes], cut[hashes]) ||
        (anthropic && !result_sha256(data$create_proof_sha256)) ||
        !is.list(rows) || !is.null(names(rows)) ||
        length(rows) != length(uids) ||
        !setequal(vapply(rows, function(row) row$request_uid %||% "", ""), uids)) invalid()
    data
  }
  args <- c(retry_original_args(run, cut), "--inspect")
  if (batch_study_waves(run)) {
    pages <- study_retry_inspection_pages(run, backend, args, usage$request_uid, read_page,
                                         progress = progress)
  } else {
    limit <- max(1048576L, backend$anthropic_retry_inspection_bytes)
    if (batch_openai_waves(run)) {
      limit <- min(.Machine$integer.max - 1L,
                   max(limit, 4096 + 640 * nrow(usage) + 80 * nrow(assessments)))
    }
    response <- batch_call("retry", run, backend, args, max_output_bytes = limit)
    if (response$status == "error") batch_command_error(response, run)
    pages <- list(read_page(response, usage$request_uid))
  }
  rows <- do.call(c, lapply(pages, `[[`, "requests"))
  create_proof <- pages[[1L]]$create_proof_sha256
  if (anthropic && !all(vapply(pages, function(page) {
    identical(page$create_proof_sha256, create_proof)
  }, logical(1)))) invalid()

  ids <- c("request_uid", "original_attempt_id", "member_key", "shard_id", "submission_id")
  reasons <- c("verified_expiration", "successful", "response_received", "superseded",
               "stopped", "missing_member_evidence", "failure_unverified_or_disputed",
               "invalid_json_line", "failure_not_normalized_at_cut",
               "original_job_or_sources_unverified")
  if (anthropic) {
    ids <- c("request_uid", "original_attempt_id", "member_key")
    reasons <- c("verified_expiration", if (batch_study_waves(run)) "verified_server_error",
                 "successful", "other_provider_outcome",
                 "missing_member_evidence", "original_source_unverified", "retry_slot_used")
  }
  if (!all(vapply(rows, function(row) {
    if (anthropic) {
      return(result_has_fields(row, c("schema_version", ids, "task_ids", "reason")) &&
               identical(row$schema_version, 1L) &&
               all(vapply(row[ids], result_string, logical(1))) &&
               retry_identity_list(row$task_ids) && credential_choice(row$reason, reasons))
    }
    result_has_fields(row, c("schema_version", ids, "task_ids", "reason", "failure_category")) &&
      identical(row$schema_version, 1L) && retry_identity_list(row$task_ids) &&
      all(vapply(row[setdiff(ids, "submission_id")], result_string, logical(1))) &&
      (result_string(row$submission_id) || (waves && is.null(row$submission_id))) &&
      credential_choice(row$reason, reasons) &&
      (row$reason != "verified_expiration" || identical(row$failure_category, "batch_expired"))
  }, logical(1)))) invalid()
  requests <- vapply(rows, `[[`, "", "request_uid")
  if (anyDuplicated(requests) || !setequal(requests, usage$request_uid)) invalid()
  usage <- usage[match(requests, usage$request_uid), ]
  for (field in ids) {
    expected <- if (field == "original_attempt_id") usage$attempt_id else usage[[field]]
    reported <- vapply(rows, function(row) row[[field]] %||% NA_character_, "")
    if (!identical(reported, expected)) invalid()
  }
  tasks <- split(assessments, assessments$request_uid)[requests]
  reason <- vapply(rows, `[[`, "", "reason")
  eligible <- reason %in% c("verified_expiration", "verified_server_error")
  items <- vapply(seq_along(rows), function(i) {
    task <- tasks[[i]]
    item <- unique(task$item_id)
    planned <- unlist(rows[[i]]$task_ids, use.names = FALSE)
    if (length(item) > 1L || !all(task$task_id %in% planned) ||
        ((!waves || eligible[[i]]) &&
         (length(item) != 1L || !setequal(task$task_id, planned)))) invalid()
    if (length(item)) item else NA_character_
  }, character(1))
  report <- data.frame(item_id = items, eligible = eligible, reason = reason)
  report$trait_ids <- unname(lapply(tasks, function(task) task$trait_id %||% character()))
  if (isTRUE(backend$openai_partitioned_retry) || isTRUE(backend$anthropic_partitioned_retry)) {
    report$request_uid <- requests
  }
  if (waves || anthropic) {
    report$task_ids <- lapply(rows, function(row) unlist(row$task_ids, use.names = FALSE))
    current_ready <- if (ready && any(eligible) && batch_openai_waves(run)) {
      openai_retry_dispatch_status(run, backend)
    } else ready
    report$dispatch_ready <- eligible & current_ready
  }
  provider_codes <- if (!anthropic) vapply(rows, function(row) {
    code <- row$failure_category
    if (is.null(code)) return(NA_character_)
    if (!credential_choice(code, c("batch_expired", "invalid_json_line"))) invalid()
    code
  }, "")
  if (!is.null(progress)) progress("Verified retry inspection is ready")
  list(requests = report, request_uids = requests, create_proof_sha256 = create_proof,
       provider_codes = provider_codes)
}

openai_retry_dispatch_status <- function(run, backend) {
  # This is a local snapshot. The backend rechecks release under ownership
  # before sending, including for selections registered after this read.
  status <- tryCatch(
    batch_call("status", run, backend),
    rubricllm_backend_process_error = function(e) NULL,
    rubricllm_backend_protocol_error = function(e) NULL
  )
  batch <- status$data$batch
  if (!batch_summary(batch) || !identical(status$status, "ok") ||
      !identical(status$data$source_manifest_sha256, run$batch$manifest_sha256)) return(NA)
  !batch$local_stop && !batch$cancel_all && !batch$recovery_required &&
    batch$accepted_jobs == batch$jobs && batch$jobs >= batch_original_job_count(run)
}

check_batch_retry_dispatch <- function(response, run, plan, partitioned = FALSE, waiting = FALSE,
                                       single_wait = FALSE) {
  invalid <- function() batch_protocol_error("batch retry", run, attr(response, "exit_status"))
  data <- response$data
  counts <- c("eligible_requests", "selected_requests", "retried_requests",
              "successful_requests", "remaining_failed_requests")
  hashes <- c("bundle_id", "audit_manifest_sha256", "source_manifest_sha256")
  ok <- response$status == "ok"
  retried <- if (ok) data[["selected_requests"]] else 0L
  receipt <- data[["create_receipt"]]
  waves <- batch_original_waves(run)
  anthropic <- identical(run$provider, "anthropic")
  valid_receipt <- if (anthropic) anthropic_create_receipt else openai_create_receipt
  if (anthropic) hashes <- c(hashes, "create_proof_sha256")
  originals <- if (waves) batch_wave_jobs(response, run)$accepted else run$batch$accepted_jobs
  if (!identical(response$run_id, run$run_id) ||
      !all(c(hashes, counts, "retry_id", "retry_shard_id") %in% names(data)) ||
      !identical(data[hashes], plan$original[hashes]) ||
      !identical(data$retry_id, plan$retry_id) ||
      !result_string(data$retry_shard_id) || !nzchar(data$retry_shard_id) ||
      !all(vapply(data[counts], result_count, logical(1))) ||
      data$selected_requests != length(plan$request_uids) ||
      data$eligible_requests < data$selected_requests) invalid()

  if (single_wait) {
    accepted <- !is.null(receipt)
    if (!is.null(data$retry_shard_ids) ||
        length(originals) != length(run$batch$original_shards) ||
        data$batch$jobs != length(originals) + 1L ||
        data$batch$accepted_jobs != length(originals) + as.integer(accepted) ||
        data$retried_requests != (if (accepted) data$selected_requests else 0L) ||
        data$successful_requests > data$retried_requests ||
        data$successful_requests + data$remaining_failed_requests != data$selected_requests ||
        (ok && !accepted) ||
        data$retry_shard_id %in% vapply(originals, `[[`, "", "shard_id") ||
        (accepted && (!valid_receipt(receipt) ||
          receipt$instance_id %in% vapply(originals, `[[`, "", "submission_id") ||
          receipt$remote_id %in% vapply(originals, `[[`, "", "remote_id")))) invalid()
    return(invisible(NULL))
  }

  if (!is.null(data$retry_shard_ids)) {
    shards <- data$retry_shard_ids
    accepted_retries <- data$batch$accepted_jobs - length(originals)
    all_accepted <- !is.null(receipt) && data$retried_requests == data$selected_requests
    if (!partitioned || !retry_identity_list(shards) || length(shards) < 2L ||
        length(shards) > data$selected_requests || !identical(shards[[1L]], data$retry_shard_id) ||
        any(unlist(shards, use.names = FALSE) %in% unlist(run$batch$original_shards, use.names = FALSE)) ||
        length(originals) != length(run$batch$original_shards) ||
        data$batch$jobs < length(originals) + length(shards) ||
        (anthropic && (data$batch$jobs != length(originals) + length(shards) ||
          accepted_retries < 0L || accepted_retries > data$retried_requests ||
          (accepted_retries == 0L) != (data$retried_requests == 0L) ||
          (accepted_retries == length(shards)) != (data$retried_requests == data$selected_requests))) ||
        data$successful_requests > data$retried_requests ||
        data$successful_requests + data$remaining_failed_requests != data$selected_requests ||
        data$retried_requests > data$selected_requests ||
        (waiting && ((ok && !all_accepted) ||
          (all_accepted && accepted_retries < length(shards)) ||
          (is.null(receipt) != (data$retried_requests == 0L)))) ||
        (!waiting && ok != all_accepted) ||
        (!is.null(receipt) && (!valid_receipt(receipt) || data$retried_requests == 0L ||
          data$batch$accepted_jobs <= length(originals) ||
          receipt$instance_id %in% vapply(originals, `[[`, "", "submission_id") ||
          receipt$remote_id %in% vapply(originals, `[[`, "", "remote_id")))) invalid()
    # The verified named audit binds each job to its own registered members
    # and receipt, including acknowledgments R never received.
    return(invisible(NULL))
  }
  if (waiting) invalid()
  if (data$retried_requests != retried) invalid()
  if (data$successful_requests + data$remaining_failed_requests != data$selected_requests ||
      (ok && (!valid_receipt(receipt) ||
                    data$batch$accepted_jobs <= length(originals) ||
                    (anthropic && (data$batch$accepted_jobs != length(originals) + 1L ||
                      data$batch$jobs != data$batch$accepted_jobs ||
                      (waves && length(originals) != length(run$batch$original_shards)) ||
                      receipt$remote_id %in% vapply(originals, `[[`, "", "remote_id") ||
                      data$retry_shard_id %in% vapply(originals, `[[`, "", "shard_id"))) ||
                    receipt$instance_id %in% vapply(originals, `[[`, "", "submission_id") ||
                    data$retry_shard_id %in% unlist(run$batch$original_shards, use.names = FALSE))) ||
      (!ok && !is.null(receipt))) invalid()
  # Messages collection verifies retained acceptance even when R was
  # interrupted before receiving the reply.
  if (ok && !anthropic) {
    acknowledgment <- list(schema_version = 1L, original = plan$original, retry_id = plan$retry_id,
                           retry_shard_id = data$retry_shard_id, create_receipt = receipt,
                           request_uids = plan$request_uids)
    path <- file.path(batch_retry_directory(run), paste0("accepted-", plan$retry_id, ".json"))
    if (!identical(write_batch_retry_document(acknowledgment, path, run), acknowledgment)) {
      batch_result_reference_error("Saved retry acceptance differs from the verified receipt.", run)
    }
  }
}
