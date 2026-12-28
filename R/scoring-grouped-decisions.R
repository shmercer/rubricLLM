grouped_decisions_route <- function(x) {
  paste(x$provider, x$endpoint, sep = "/") %in%
    c("openai/decisions", "typesafe/systemone", "gemini/decisions", "mock/synthetic")
}

grouped_decisions_spec <- function(wire) {
  identical(wire$schema_version, 4L) && grouped_decisions_route(wire) &&
    identical(wire$execution$request_grouping$mode, "auto")
}

independent_bound_decisions_spec <- function(wire) {
  identical(wire$schema_version, 4L) &&
    bound_rubric_decisions_route(wire) &&
    identical(wire$execution$request_grouping$mode, "single")
}

grouped_decisions_handle <- function(run) identical(run[["schema_version"]], 2L)

grouped_decisions_backend_hint <-
  "Use the installed JudgmentLLM console from the grouped_decisions_backend wheel in compatibility.json."

openai_decisions_route <- function(run) {
  identical(run$provider, "openai") && identical(run$endpoint, "decisions")
}

gemini_bound_decisions_route <- function(run) {
  identical(run$provider, "gemini") && identical(run$endpoint, "decisions") &&
    identical(run$model, "gemini-decision-1")
}

jev_bound_decisions_route <- function(run) {
  identical(run$provider, "typesafe") && identical(run$endpoint, "systemone") &&
    identical(run$model, "jev-1.14.0")
}

bound_rubric_decisions_route <- function(run) {
  openai_decisions_route(run) || gemini_bound_decisions_route(run) || jev_bound_decisions_route(run)
}

jev_decisions_backend_role <- "jev_decisions_results_backend"
gemini_decisions_backend_role <- "gemini_decisions_results_backend"
gemini_decisions_backend_roles <- c("consolidated_native_batch_backend",
                                    jev_decisions_backend_role, gemini_decisions_backend_role)
openai_bound_progress_roles <- c("bound_decisions_progress_backend", gemini_decisions_backend_roles)

rubric_decisions_backend_roles <- function(run, openai_roles) {
  if (jev_bound_decisions_route(run)) return(c(study_batch_backend_role, jev_decisions_backend_role))
  if (gemini_bound_decisions_route(run)) return(gemini_decisions_backend_roles)
  openai_roles
}

grouped_decisions_can_start <- function(run, backend, deadline = NULL) {
  if (!is.null(run$managed_backend_payload_sha256)) return(TRUE)
  if (jev_bound_decisions_route(run)) {
    verify_decisions_backend(backend, run, rubric_decisions_backend_roles(run), deadline = deadline)
    return(TRUE)
  }
  if (gemini_bound_decisions_route(run)) {
    # Older consoles still support grouped local preparation. Only the
    # reviewed builds with Gemini result handoff can proceed to start.
    return(tryCatch({
      verify_decisions_backend(backend, run, gemini_decisions_backend_roles, deadline = deadline)
      TRUE
    }, rubricllm_backend_command_error = function(e) FALSE))
  }
  if (!openai_decisions_route(run)) return(identical(run$provider, "mock"))

  # Keep the historical preparation-only and grouped start contracts.
  # Current consoles also need the verified result handoff before dispatch.
  help <- run_backend_process(backend$executable, c("runs", "start", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "160"), deadline = deadline)
  if (identical(help$status, 0L)) {
    if (grepl("Start or recover an eligible Decisions preparation", help$stdout, fixed = TRUE)) {
      verify_decisions_backend(backend, run, roles = decisions_results_roles, deadline = deadline)
      return(TRUE)
    }
    if (grepl("Start or recover an eligible grouped preparation", help$stdout, fixed = TRUE)) {
      return(TRUE)
    }
    if (grepl("Start or recover an admitted run using its original preparation seal",
              help$stdout, fixed = TRUE)) return(FALSE)
  }
  grouped_decisions_unsupported(paste(
    "Could not identify the bound OpenAI Decisions start contract.",
    "Use the openai_decisions_results_backend wheel in compatibility.json."
  ), run)
}

score_grouped_decisions <- function(wire, run_dir, backend, api_key, timeout, mock_fixture, progress,
                                    common = FALSE, deadline = scoring_deadline(timeout),
                                    study_fingerprint = scoring_study_fingerprint(wire),
                                    project = NULL, reused_storage = FALSE) {
  if (!is.null(mock_fixture) || (!is.null(api_key) && (!common || wire$provider == "mock"))) {
    grouped_decisions_unsupported(
      if (common) "For sealed synthetic Decisions scoring, omit api_key and mock_fixture." else
        "Bound Decisions uses configured session credentials. Omit api_key and mock_fixture."
    )
  }
  report_progress <- scoring_work_progress(progress, "Decisions preparation")
  target <- prepare_grouped_decisions_run(wire, run_dir, backend, timeout, common = common,
                                          report_progress = report_progress, deadline = deadline,
                                          study_fingerprint = study_fingerprint,
                                          reused_storage = reused_storage, project = project)
  run <- scoring_publish_project(project, target$run, deadline)
  outcome_path <- file.path(run$store, "run-outcome.json")
  if (grouped_decisions_can_start(run, target$backend, deadline)) {
    response <- tryCatch(
      start_grouped_decisions(target, scoring_remaining_time(deadline, run), progress,
                              api_key = api_key, deadline = deadline),
      rubricllm_scoring_interrupted = function(e) {
        # Record only the observed interruption. The original preparation
        # proof is already durable; provider state must come from status.
        run[c("run_status", "outcome", "exit_status", "category", "retryable", "counts")] <-
          list(NULL, "interrupted", 130L, "interrupted", FALSE, NULL)
        suspendInterrupts(tryCatch(write_live_handle(run, outcome_path),
                                  rubricllm_run_storage_error = function(error) NULL))
        stop(e)
      }
    )
    outcome <- live_exit_outcome(attr(response, "exit_status"))
  } else {
    response <- target$status
    outcome <- "prepared"
  }
  run[c("run_status", "outcome", "exit_status", "category", "retryable", "counts")] <- list(
    response$run_status, outcome, attr(response, "exit_status"), response$error$category,
    response$error$retryable, response$data[grouped_decisions_count_fields]
  )
  # Keep the synchronized pre-dispatch identity in its original directory
  # entry. The launch outcome can be reconstructed from backend status.
  write_live_handle(run, outcome_path)
  scoring_run(run)
}

validate_grouped_decisions_wire <- function(wire) {
  independent <- independent_bound_decisions_spec(wire)
  if (!(grouped_decisions_spec(wire) || independent) ||
      (identical(wire$provider, "typesafe") && !jev_bound_decisions_route(wire)) ||
      !credential_choice(wire$execution$mode, live_modes)) {
    grouped_decisions_unsupported(paste(
      "`recovery_safe = TRUE` requires explicit V4 auto grouping on mock/synthetic,",
      "OpenAI Decisions, Gemini Decisions or TypeSafe Jev jev-1.14.0, or explicit single grouping",
      "on OpenAI Decisions, Gemini Developer gemini-decision-1 or Jev jev-1.14.0.",
      "Use live or bulk-live mode."
    ))
  }
  independent
}

prepare_grouped_decisions_run <- function(wire, run_dir, backend, timeout, common = FALSE,
                                          report_progress = NULL,
                                          deadline = scoring_deadline(timeout),
                                          study_fingerprint = scoring_study_fingerprint(wire),
                                          reused_storage = FALSE, project = NULL) {
  independent <- validate_grouped_decisions_wire(wire)
  requested_managed <- is.list(backend) && !is.null(backend[["managed"]])
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- ordinary_scoring_backend(backend, deadline)
  identity <- if (!requested_managed && is.null(backend$managed)) installed_backend_identity(backend, deadline)
  managed <- backend$managed %||% if (requested_managed) {
    verify_managed_backend(backend, deadline = deadline)
  } else managed_backend_for_run(backend, identity, deadline = deadline)
  if (is.null(managed)) {
    # Historical consoles retain their stderr relay and never call an R
    # message handler for the managed preparation phases.
    report_progress <- NULL
    grouped_receipt_helper()
  } else if (!is.null(report_progress)) {
    report_progress("Checking the Decisions preparation")
  }
  if (is.null(managed) && (independent || jev_bound_decisions_route(wire))) {
    roles <- rubric_decisions_backend_roles(wire, independent_decisions_results_roles)
    verify_decisions_backend(backend, roles = roles, identity = identity)
  }
  run <- stage_scoring_run(wire, run_dir, backend, run_id = new_scoring_run_id(), bound = TRUE,
                           managed = managed, progress = report_progress, deadline = deadline,
                           study_fingerprint = study_fingerprint, reused_storage = reused_storage,
                           project = project)
  seal_grouped_decisions_run(run, backend, common, report_progress, deadline)
}

seal_grouped_decisions_run <- function(run, backend, common, report_progress = NULL, deadline = NULL) {
  managed <- run$managed_backend_payload_sha256
  handle_path <- file.path(run$store, "run-handle.json")
  config <- file.path(run$store, "scoring.json")
  guarded <- if (common || !is.null(managed)) {
    c("--expect-provider", run$provider, "--expect-endpoint", run$endpoint,
      "--expect-config-sha256", digest::digest(config, algo = "sha256", file = TRUE))
  }
  if (!valid_grouped_decisions_identity(run$preparation_identity)) {
    identity <- scoring_lifecycle_call(c("runs", "prepare-identity"), run, backend, deadline = deadline)
    run$preparation_identity <- identity$data$preparation_identity
    write_live_handle(run, handle_path)
  }
  receipts <- c("scoring.json", "run-handle.json")
  if (is.null(managed)) sync_grouped_receipts(run, receipts, deadline) else
    sync_managed_scoring_receipts(backend, run, receipts, deadline)

  if (!is.null(report_progress)) report_progress("Sealing the original Decisions requests")
  prepared <- scoring_lifecycle_call(c("runs", "prepare"), run, backend,
    extra = c("--config", config, "--preparation-identity", run$preparation_identity, guarded),
    timeout = scoring_remaining_time(deadline, run), on_poll = report_progress, deadline = deadline)
  if (!identical(prepared$run_status, "submitted") ||
      !identical(prepared$data$results, 0L) ||
      !identical(prepared$data$decisions$known_invocations, 0L) ||
      !identical(prepared$data$submission_certainty$unknown, 0L) ||
      !identical(prepared$data$submission_certainty$accepted, 0L)) {
    grouped_decisions_identity_error(run)
  }
  target <- prove_grouped_decisions(run, backend, status = prepared, deadline = deadline)
  if (!is.null(report_progress)) report_progress("Original Decisions reference saved")
  target
}

grouped_decisions_counts <- function(counts) {
  result_has_fields(counts, grouped_decisions_count_fields) &&
    live_counts(counts[live_count_fields]) && result_count(counts$planned_requests)
}

grouped_decisions_unsupported <- function(message, run = NULL) {
  stop(errorCondition(message, class = "rubricllm_backend_command_error",
                      category = "unsupported_capability", retryable = FALSE, run = run))
}

grouped_decisions_identity_error <- function(run, cause = NULL) {
  stop(errorCondition(
    "Could not verify the original Decisions preparation. Preserve the original store for reconciliation.",
    class = "rubricllm_run_identity_error", run = run, cause = cause
  ))
}

grouped_receipt_storage_error <- function(message, run = NULL) {
  stop(errorCondition(message, class = "rubricllm_run_storage_error", run = run))
}

grouped_receipt_helper <- function(run = NULL) {
  helper <- if (identical(unname(Sys.info()[["sysname"]]), "Linux")) backend_exec_helper()
  if (is.null(helper)) {
    grouped_receipt_storage_error(
      "Bound Decisions requires the verified Linux receipt sync helper and a persistent local ext-family filesystem.",
      run
    )
  }
  helper
}

sync_grouped_receipts <- function(run, files, deadline = NULL) {
  helper <- grouped_receipt_helper(run)
  timeout <- min(scoring_remaining_time(deadline, run), 30)
  synced <- tryCatch(
    processx::run(helper, c("--sync-receipts", run$store, files),
                  env = backend_process_env(), timeout = as.difftime(timeout, units = "secs"),
                  error_on_status = FALSE),
    error = function(e) NULL
  )
  scoring_remaining_time(deadline, run)
  if (!identical(synced$status, 0L)) {
    grouped_receipt_storage_error(
      paste("Could not synchronize Decisions receipts and their directories.",
            "Use the installed Linux receipt sync helper on persistent local storage (verified on ext4).",
            "Preserve the original store for reconciliation."),
      run
    )
  }
}

valid_grouped_decisions_identity <- function(x) result_string(x) && nzchar(x)

valid_grouped_decisions_binding <- function(response, run) {
  if (!identical(response$run_id, run$run_id) || !is.null(response$run_status) ||
      !live_object(response$artifacts) || !live_store_matches(response$artifacts, run)) return(FALSE)
  data <- response$data
  if (response$command == "runs prepare-identity") {
    return(result_has_fields(data, c("preparation_identity_version", "preparation_identity")) &&
      identical(data$preparation_identity_version, 1L) &&
      valid_grouped_decisions_identity(data$preparation_identity))
  }
  result_has_fields(data, c("preparation_proof_version", "preparation_identity", "source_manifest_sha256")) &&
    identical(data$preparation_proof_version, 1L) &&
    identical(data$preparation_identity, run$preparation_identity) &&
    result_sha256(data$source_manifest_sha256)
}

grouped_decisions_preparation_seal <- function(run, backend, deadline = NULL) {
  if (is.null(run$preparation_identity)) grouped_decisions_identity_error(run)
  proof <- scoring_lifecycle_call(c("runs", "preparation-proof"), run, backend,
                                  extra = c("--preparation-identity", run$preparation_identity),
                                  deadline = deadline)
  original <- proof$data$source_manifest_sha256
  if (!is.null(run$source_manifest_sha256) && !identical(run$source_manifest_sha256, original)) {
    grouped_decisions_identity_error(run)
  }
  original
}

prove_grouped_decisions <- function(run, backend, status = NULL, inspect = FALSE, deadline = NULL) {
  if (is.null(status)) require_saved_decisions_seal(run)
  seal <- tryCatch({
    original <- grouped_decisions_preparation_seal(run, backend, deadline)
    if (is.null(status)) status <- scoring_lifecycle_call(c("runs", "status"), run, backend,
                                                         deadline = deadline)
    original
  },
    rubricllm_backend_command_error = function(e) grouped_decisions_identity_error(run, e),
    rubricllm_backend_protocol_error = function(e) grouped_decisions_identity_error(run, e)
  )
  require_grouped_decisions_seal(status, run, seal)
  if (inspect) {
    run <- read_grouped_decisions_receipt(run, function() grouped_decisions_identity_error(run))
    if (!is.null(run$source_manifest_sha256) && !identical(run$source_manifest_sha256, seal)) {
      grouped_decisions_identity_error(run)
    }
  } else {
    run <- publish_grouped_decisions_proof(
      run, seal, if (!is.null(run$managed_backend_payload_sha256)) backend, deadline
    )
  }
  list(run = run, backend = backend, status = status)
}

publish_grouped_decisions_proof <- function(run, seal, backend = NULL, deadline = NULL) {
  path <- grouped_decisions_proof_path(run)
  if (is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
    receipt <- grouped_decisions_proof_address(run)
    receipt$source_manifest_sha256 <- seal
    staged <- tempfile(".rubricllm-proof-", tmpdir = run$store)
    on.exit(unlink(staged))
    write_live_document(rubric_encode_json(receipt), staged, run)
    # The target appears as a complete file. A racing publisher can win, but
    # this call cannot replace its receipt.
    linked <- link_grouped_decisions_proof(staged, path)
    unlink(staged)
    if (!linked && is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
      grouped_receipt_storage_error("Could not publish the Decisions preparation proof.", run)
    }
  }
  saved <- read_grouped_decisions_receipt(run, function() grouped_decisions_identity_error(run))
  if (!identical(saved$source_manifest_sha256, seal)) grouped_decisions_identity_error(run)
  # A receipt published by another session may still need synchronization.
  receipts <- c("run-handle.json", basename(path))
  if (is.null(backend)) sync_grouped_receipts(run, receipts, deadline) else
    sync_managed_scoring_receipts(backend, run, receipts, deadline)
  saved
}

link_grouped_decisions_proof <- function(from, to) suppressWarnings(file.link(from, to))

require_grouped_decisions_seal <- function(response, run, seal) {
  data <- response$data
  preparation <- data[["preparation"]]
  if (is.null(response$run_status) ||
      !result_has_fields(preparation, c("preparation_version", "source_manifest_sha256")) ||
      !identical(preparation$preparation_version, 1L) ||
      !identical(preparation$source_manifest_sha256, seal) ||
      !grouped_decisions_counts(data[intersect(grouped_decisions_count_fields, names(data))])) {
    grouped_decisions_identity_error(run)
  }
}

bound_decisions_progress_supported <- function(target, progress, deadline = NULL) {
  run <- target$run
  if (!openai_decisions_route(run) || !run$mode %in% live_modes ||
      !identical(unname(Sys.info()[["sysname"]]), "Linux") ||
      !scoring_progress_requested(progress) ||
      !scoring_progress_capability(target$backend, "openai-decisions-grouped-rubric-bound-start-progress-v1",
                                    deadline)) {
    return(FALSE)
  }

  # The status address and proof refer to the sealed configuration. The staged
  # scoring.json can be edited and cannot establish grouping during recovery.
  paths <- target$status$artifacts
  directory <- paths[["run_directory"]]
  path <- paths[["manifest"]]
  if (!result_string(directory) || !fs::path_has_parent(directory, run$store) ||
      !identical(path, file.path(directory, "manifest.json"))) return(FALSE)
  manifest <- tryCatch(read_decisions_metadata(path, run$source_manifest_sha256, 1024L^2),
                       error = function(e) NULL, warning = function(w) NULL)
  if (!identical(manifest$execution$mode, run$mode) ||
      !identical(manifest$execution$request_grouping$mode, "auto")) return(FALSE)

  verify_decisions_backend(target$backend, run, roles = openai_bound_progress_roles, deadline = deadline)
  TRUE
}

start_grouped_decisions <- function(target, timeout, progress, api_key = NULL, deadline = NULL) {
  run <- target$run
  seal <- run$source_manifest_sha256
  display <- NULL
  drain_display <- FALSE
  on.exit(scoring_progress_stop(display, drain_display), add = TRUE)
  windows_progress <- .Platform$OS.type == "windows" &&
    !is.null(run$managed_backend_payload_sha256) &&
    (isTRUE(progress) || (is.null(progress) && rubric_interactive()))
  common_progress <- windows_progress ||
    (scoring_progress_requested(progress) && common_study_backend(target$backend, deadline))
  if (!windows_progress && (common_progress || bound_decisions_progress_supported(target, progress, deadline))) {
    suspendInterrupts(display <- scoring_progress_display())
  }
  callback <- if (windows_progress) {
    scoring_progress_reader(function(line) message(line, appendLF = FALSE),
                            preparing = "opening the original preparation",
                            decisions_mode = run$mode)
  } else if (!is.null(display)) {
    scoring_progress_reader(display$write_input, preparing = "opening the original preparation",
                            decisions_mode = if (common_progress) run$mode)
  }
  report_progress <- if (!is.null(run$managed_backend_payload_sha256)) {
    scoring_work_progress(progress, "Decisions execution")
  }
  if (!is.null(report_progress)) report_progress("Waiting for original provider requests")
  response <- scoring_lifecycle_call(c("runs", "start"), run, target$backend,
    extra = c("--preparation-seal", seal, if (!is.null(callback)) {
      if (common_progress) "--decisions-progress" else "--progress-jsonl"
    }),
    api_key = api_key, timeout = timeout, stderr_callback = callback,
    on_poll = report_progress, deadline = deadline)
  if (!is.null(report_progress)) report_progress("Verifying the original preparation seal")
  require_grouped_decisions_seal(response, run, seal)
  if (response$status == "ok" && response$run_status != "completed") {
    grouped_decisions_identity_error(run)
  }
  drain_display <- TRUE
  response
}

grouped_decisions_proof_path <- function(run) file.path(run$store, "preparation-proof.json")

grouped_decisions_proof_address <- function(run) {
  list(schema_version = 1L, run_id = run$run_id, store = run$store,
       preparation_identity = run$preparation_identity)
}

read_grouped_decisions_receipt <- function(run, invalid) {
  if (is.null(run$run_id) || (!is.null(run$preparation_identity) &&
      !valid_grouped_decisions_identity(run$preparation_identity))) invalid()
  path <- grouped_decisions_proof_path(run)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$type)) {
    if (run$outcome != "unknown") invalid()
    run$source_manifest_sha256 <- NULL
    return(run)
  }
  if (is.null(run$preparation_identity) || !isTRUE(info$type == "file") ||
      !isTRUE(info$size <= scoring_handle_max_bytes)) invalid()
  proof <- tryCatch(jsonlite::parse_json(rubric_read_text(path, "Preparation proof")),
                    error = function(e) invalid())
  address <- grouped_decisions_proof_address(run)
  if (!result_has_fields(proof, c(names(address), "source_manifest_sha256")) ||
      !identical(proof[names(address)], address) ||
      !result_sha256(proof$source_manifest_sha256)) invalid()
  run$source_manifest_sha256 <- proof$source_manifest_sha256
  run
}
