#' Publish and reopen verified Decisions rubric results
#'
#' @param run The original live or managed bulk-live Decisions handle from
#'   [score_responses()] or its original directory. Use the common reviewed
#'   backend for ordinary and synthetic Decisions snapshots. Earlier reviewed
#'   backends still read their supported bound Decisions cuts.
#' @param handoff_sha256 The digest returned by [publish_scoring_results()].
#'   Omit it to read the result reference saved for the original run.
#' @param save_reference Logical or `NULL`. By default an ordinary managed
#'   publication saves a result reference beside the original run handle.
#'   Set `TRUE` to save an explicit publication or `FALSE` to leave it detached.
#' @param progress Logical scalar or `NULL` for the interactive default.
#' @param timeout Seconds to allow for the local backend publication or open command.
#' @param destination Separate output directory for a managed Decisions export.
#'   Omit it to use the saved reference's directory or an adjacent results directory.
#'   To reopen it without the active store, supply the original run handle,
#'   publication digest and export directory explicitly.
#' @param cut_id Optional exact managed cut ID reported by JudgmentLLM when
#'   publication did not complete. Use the original run and a separate
#'   export directory to regenerate the sealed selection.
#' @param recover Set to `TRUE` to verify a managed receipt already published in
#'   the trusted directory reserved for the original attempt. This reads the
#'   named receipt and returns its verified digest without selecting a new cut.
#'   If the receipt is absent and a sealed ID was reported, use `cut_id`
#'   instead. Keep the original store and destination for reconciliation if
#'   neither is available.
#' @param backend `NULL` to use the `rubricllm.backend` option, then
#'   `RUBRICLLM_BACKEND`, then the first executable `judgmentllm` on `PATH`.
#'   An explicit executable path or [rubricllm_backend()] descriptor takes
#'   precedence. The common reviewed backend is
#'   `consolidated_native_batch_backend` in `compatibility.json`.
#' @return `publish_scoring_results()` returns a character SHA-256 digest.
#'   `scoring_results()` returns
#'   a list with `results` (the normalized data frame from
#'   [read_rubric_results()]), `usage` (one row per physical submission),
#'   `handoff_sha256` and `bundle_id`. Join usage to results by `run_id`,
#'   `request_uid` and `attempt_id` within the saved cut. Sum usage from its
#'   own table to count grouped requests once. Unavailable counters and cost
#'   are `NA`. Reported cost retains the original decimal string.
#'   For Gemini and Jev, `transport_rejection` on each physical usage row contains
#'   the verified definitive rejection evidence when present. The linked
#'   logical results retain their original `errored` status.
#'   A snapshot also returns cut-specific `coverage` and the planned
#'   `assessments`, with indicators for committed results and admitted scores.
#'   Use [summary()][summary.rubric_scoring_results] for an offline overview.
#' @details Both operations run offline without provider credentials.
#'   Managed publication writes the cut to the supplied separate directory.
#'   Historical publication writes derived artifacts in the original store.
#'   The common backend supports snapshots with partial or zero
#'   committed results. An earlier console may require a settled run.
#'   Invalid or unsuccessful trait results are included.
#'
#'   `save_reference = TRUE` saves the verified digest in
#'   `rubricllm-managed-result.json` for managed runs or
#'   `rubricllm-result-reference.json` for historical runs beside the handle.
#'   A repeat verifies and returns the saved digest. The reference stays
#'   pinned to one cut even when other cuts are published. Pass an explicit
#'   digest to reopen a historical cut or to use a digest saved separately.
#'   A missing, malformed or mismatched reference stops an implicit selection.
#'   The Linux helper bounds reference reads and checks file identity during
#'   validation and synchronization.
#'
#'   Managed reopening checks the sealed export against the original handle.
#'   Historical reopening verifies the saved cut in the original store on
#'   stable local Linux storage (verified on ext4).
#'   The receipt and metadata have separate size limits. R reads checked JSONL
#'   snapshots in bounded chunks, with a 16 MiB limit per record. It preserves
#'   missing scores, selections and explanations. Published cut sizes also
#'   depend on the verified backend.
#'   Gemini and Jev results retain the ordered native probabilities, provider expected
#'   index, code-weighted expected score, modal category and supplied confidence
#'   in their respective normalized fields.
#'   Verify the pinned wheel SHA-256 at installation. Both operations check
#'   the selected backend's installed payload fingerprint. A missing or
#'   incompatible selection stops the operation. Only use trusted consoles.
#' @export
publish_scoring_results <- function(run, backend = NULL, save_reference = NULL, destination = NULL,
                                    cut_id = NULL, recover = FALSE, progress = NULL, timeout = 3600) {
  report_progress <- scoring_work_progress(progress, "Decisions publication")
  live_timeout(timeout)
  if (!is.null(save_reference) && !live_flag(save_reference)) stop("`save_reference` must be TRUE or FALSE.", call. = FALSE)
  if (!live_flag(recover)) stop("`recover` must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(cut_id) && (!result_sha256(cut_id) || recover)) {
    stop("Supply an exact managed cut ID without `recover = TRUE`.", call. = FALSE)
  }
  portable <- recover && !isTRUE(save_reference) && !is.null(destination) &&
    inherits(run, "rubricllm_run") && result_sha256(run$managed_backend_payload_sha256)
  if (!is.null(report_progress)) report_progress("Verifying the original run")
  run <- decisions_results_handle(run, portable = portable, backend = backend)
  managed <- !is.null(run$managed_backend_payload_sha256)
  save_reference <- save_reference %||% (managed && is.null(destination) && is.null(cut_id))
  if (!is.null(report_progress)) report_progress("Publishing or reopening the verified cut")
  call_results <- function(...) decisions_results_call(..., timeout = timeout, on_poll = report_progress)
  if (managed) {
    backend <- decisions_results_backend(run, backend)
    original <- if (save_reference) read_managed_scoring_reference(run, allow_missing = TRUE)
    destination <- managed_scoring_export_directory(
      run, destination %||% original$destination %||% paste0(run$store, "-results")
    )
    if (!is.null(original) && !identical(destination, original$destination)) {
      decisions_result_reference_error("A different managed export is already saved for this run.", run)
    }
    if (!is.null(original) && !is.null(cut_id)) {
      decisions_result_reference_error("This run already has a pinned managed export. To regenerate another cut, use a separate destination with save_reference = FALSE.", run)
    }
    cut <- if (is.null(original)) {
      if (recover) {
        if (managed_saved_cut_payload(backend$managed$package_payload_sha256)) {
          call_results("publish-decisions", run, backend, destination = destination,
                       recover_bound = TRUE)
        } else if (file.exists(file.path(destination, "handoff.json"))) {
          digest <- managed_scoring_publication_digest(run, destination)
          call_results("open-decisions", run, backend, digest, destination)
        } else {
          decisions_result_reference_error("No verified publication receipt was found.", run)
        }
      } else if (!is.null(cut_id)) {
        call_results("publish-decisions", run, backend, destination = destination, cut_id = cut_id)
      } else call_results("publish-decisions", run, backend, destination = destination)
    } else call_results("open-decisions", run, backend, original$handoff_sha256, destination)
    verify_decisions_result_source(cut, read_decisions_handoff(cut, run), run)
    if (save_reference) save_managed_scoring_reference(run, backend, destination, cut$digest)
    if (!is.null(report_progress)) report_progress("Publication verified")
    return(cut$digest)
  }
  if (recover || !is.null(cut_id)) decisions_cut_invalid("Recovery requires the original managed run.")
  managed_scoring_export_directory(run, destination)
  saved_run <- run
  reference <- if (save_reference) read_decisions_result_reference(run, allow_missing = TRUE)
  saved <- reference$digest
  backend <- decisions_results_backend(run, backend)
  if (is.null(saved)) {
    prove_grouped_decisions(run, backend, inspect = TRUE)
    cut <- call_results("publish-decisions", run, backend)
  } else {
    cut <- call_results("open-decisions", run, backend, saved)
  }
  receipt <- read_decisions_handoff(cut, run)
  if (identical(cut$version, 5L) || save_reference) {
    verify_decisions_result_source(cut, receipt, run)
  }
  if (save_reference) save_decisions_result_reference(saved_run, cut$digest, reference)
  if (!is.null(report_progress)) report_progress("Publication verified")
  cut$digest
}

#' @rdname publish_scoring_results
#' @export
scoring_results <- function(run, handoff_sha256, backend = NULL, destination = NULL,
                            progress = NULL, timeout = 3600) {
  report_progress <- scoring_work_progress(progress, "Decisions results")
  live_timeout(timeout)
  if (!is.null(report_progress)) report_progress("Checking the saved reference")
  if (!missing(handoff_sha256) && !result_sha256(handoff_sha256)) {
    stop("Supply the SHA-256 digest from publish_scoring_results().", call. = FALSE)
  }
  portable <- !missing(handoff_sha256) && !is.null(destination) &&
    inherits(run, "rubricllm_run") && result_sha256(run$managed_backend_payload_sha256)
  run <- decisions_results_handle(run, portable = portable, backend = backend)
  if (missing(handoff_sha256)) {
    if (!is.null(run$managed_backend_payload_sha256)) {
      record <- read_managed_scoring_reference(run, allow_missing = TRUE)
      if (is.null(record) && is.null(destination) &&
          managed_saved_cut_payload(run$managed_backend_payload_sha256)) {
        publish_scoring_results(run, backend = backend, recover = TRUE, progress = progress,
                                timeout = timeout)
        record <- read_managed_scoring_reference(run, allow_missing = TRUE)
      }
      if (is.null(record)) {
        decisions_result_reference_error("Publish the selected local cut with publish_scoring_results().", run)
      }
      destination <- destination %||% record$destination
      if (!identical(managed_scoring_export_directory(run, destination), record$destination)) {
        decisions_result_reference_error("Use the saved managed export directory.", run)
      }
      handoff_sha256 <- record$handoff_sha256
    } else handoff_sha256 <- read_decisions_result_reference(run)$digest
  } else if (!is.null(run$managed_backend_payload_sha256) && is.null(destination)) {
    record <- read_managed_scoring_reference(run, allow_missing = TRUE)
    if (!is.null(record) && identical(record$handoff_sha256, handoff_sha256)) {
      destination <- record$destination
    }
  }
  destination <- managed_scoring_export_directory(run, destination)
  backend <- decisions_results_backend(run, backend)
  if (!is.null(report_progress)) report_progress("Verifying the saved cut")
  cut <- if (is.null(destination)) {
    decisions_results_call("open-decisions", run, backend, handoff_sha256,
                           timeout = timeout, on_poll = report_progress)
  } else decisions_results_call("open-decisions", run, backend, handoff_sha256, destination,
                                timeout = timeout, on_poll = report_progress)
  receipt <- read_decisions_handoff(cut, run)
  verify_decisions_result_source(cut, receipt, run)
  result <- read_decisions_results(cut, receipt, run, progress = report_progress)
  if (!is.null(report_progress)) report_progress("Verified results ready")
  result
}

verify_decisions_result_source <- function(cut, receipt, run) {
  source_path <- if (isTRUE(cut$portable)) decisions_object_path(receipt$source_manifest_sha256) else
    "manifest.json"
  source <- read_decisions_metadata(file.path(cut$directory, source_path),
                                    receipt$source_manifest_sha256, 1024L^2)
  if (grouped_decisions_handle(run) &&
      !identical(source[["preparation_identity"]], run$preparation_identity)) {
    decisions_cut_invalid("Saved preparation identity does not match the sealed manifest.")
  }
  if (identical(receipt$handoff_version, 5L)) {
    route <- c("provider", "endpoint", "model")
    if (!identical(source$run_id, run$run_id) || !identical(source$task_kind, "rubric") ||
        !identical(source$generation[route], unclass(run)[route]) ||
        !identical(source$execution$mode, run$mode) ||
        !identical(receipt$coverage$planned_assessments, source$logical_task_count) ||
        !identical(receipt$coverage$planned_requests, source$initial_transport_count)) {
      decisions_cut_invalid("Saved route or coverage does not match the sealed rubric configuration.")
    }
  } else if (decisions_handoff_version(run) >= 3L) {
    source_version <- if (jev_bound_decisions_route(run)) 10L else 11L
    route <- c("provider", "endpoint", "model")
    if (!identical(source$schema_version, source_version) || !identical(source$task_kind, "rubric") ||
        !identical(source$generation[route], unclass(run)[route]) ||
        !identical(source$execution$mode, run$mode) ||
        !credential_choice(source$execution$request_grouping$mode, c("auto", "single"))) {
      decisions_cut_invalid("Saved route does not match the sealed rubric configuration.")
    }
  }
}

decisions_result_reference_identity <- function(run) {
  list(schema_version = 1L, store = run$store, run_id = run$run_id,
       preparation_identity = run$preparation_identity,
       source_manifest_sha256 = run$source_manifest_sha256)
}

decisions_result_reference_error <- function(message, run) {
  stop(errorCondition(message, class = "rubricllm_result_reference_error", run = run))
}

decisions_result_reference_io <- function(run, args = character()) {
  helper <- grouped_receipt_helper(run)
  reply <- tryCatch(
    run_backend_process(helper, c("--result-reference", run$store, args), max_output_bytes = 16L * 1024L + 384L),
    rubricllm_backend_process_error = function(e) NULL
  )
  if (!identical(reply$status, 0L) || !identical(reply$stderr, "")) {
    decisions_result_reference_error(
      "Could not validate or synchronize the saved Decisions result reference on stable local storage.", run
    )
  }
  reply$stdout
}

read_decisions_result_reference <- function(run, allow_missing = FALSE) {
  output <- decisions_result_reference_io(run)
  end <- regexpr("\n", output, fixed = TRUE)[[1L]]
  ids <- strsplit(substr(output, 1L, end - 1L), " ", fixed = TRUE)[[1L]]
  if (end < 1L || length(ids) != 2L ||
      !grepl("^[0-9][0-9:-]*$", ids[[1L]]) ||
      !grepl("^(-|[0-9][0-9:-]*)$", ids[[2L]])) {
    decisions_result_reference_error("The Linux helper returned an invalid result reference identity.", run)
  }
  snapshot <- list(store = ids[[1L]], file = ids[[2L]], document = substring(output, end + 1L))
  if (identical(snapshot$file, "-") && !nzchar(snapshot$document)) {
    if (allow_missing) return(snapshot)
    decisions_result_reference_error(paste(
      "No saved Decisions result reference.",
      "Publish with save_reference = TRUE or supply an explicit handoff digest."
    ), run)
  }
  reference <- tryCatch(jsonlite::parse_json(snapshot$document),
                        error = function(e) NULL, warning = function(w) NULL)
  address <- decisions_result_reference_identity(run)
  if (identical(snapshot$file, "-") ||
      !result_has_fields(reference, c(names(address), "handoff_sha256")) ||
      !result_sha256(reference$handoff_sha256)) {
    decisions_result_reference_error("Expected one valid cut in the saved Decisions result reference.", run)
  }
  if (!identical(reference[names(address)], address)) {
    decisions_result_reference_error("Saved Decisions result reference disagrees with the original preparation.", run)
  }
  snapshot$digest <- reference$handoff_sha256
  snapshot
}

save_decisions_result_reference <- function(run, digest, snapshot) {
  if (is.null(snapshot$digest)) {
    document <- c(decisions_result_reference_identity(run), list(handoff_sha256 = digest))
    snapshot$document <- paste0(rubric_encode_json(document), "\n")
  } else if (!identical(snapshot$digest, digest)) {
    decisions_result_reference_error("A different Decisions cut is already saved for this run.", run)
  }
  decisions_result_reference_io(run, c(snapshot$store, snapshot$file, snapshot$document))
  invisible(NULL)
}

decisions_results_handle <- function(run, portable = FALSE, backend = NULL) {
  if (portable) {
    if (is.null(run$run_id) || !live_run_identity(run$run_id, run$run_status) ||
        !valid_grouped_decisions_identity(run$preparation_identity) ||
        !result_string(run$store) || !fs::is_absolute_path(run$store)) {
      decisions_cut_invalid("Use the original sealed scoring handle for this export.")
    }
  } else run <- scoring_saved_handle(run, backend)
  offline <- identical(run$provider, "mock") && identical(run$endpoint, "synthetic")
  if (!(bound_rubric_decisions_route(run) || offline) || !run$mode %in% live_modes) {
    decisions_results_unsupported(
      paste("Result handoff requires live or managed bulk-live on OpenAI Decisions,",
            "Gemini Developer gemini-decision-1 or TypeSafe Jev jev-1.14.0."),
      run
    )
  }
  if (ordinary_decisions_handle(run)) require_saved_decisions_seal(run)
  if (is.null(run$run_id) || !grouped_decisions_handle(run)) {
    stop(errorCondition(paste(
      "Result handoff requires the original sealed Decisions handle",
      "with its saved preparation proof."
    ), class = "rubricllm_run_identity_error", run = run))
  }
  require_saved_decisions_seal(run)
  run
}

decisions_results_unsupported <- function(message, run) {
  stop(errorCondition(message, class = "rubricllm_backend_command_error",
                      category = "unsupported_capability", retryable = FALSE, run = run))
}

decisions_control_fields <- c("schema_version", "command", "status", "run_id",
                              "run_status", "artifacts", "data", "error")

managed_scoring_reference_name <- "rubricllm-managed-result.json"

managed_scoring_publication_digest <- function(run, destination) {
  path <- file.path(destination, "handoff.json")
  invalid <- function() decisions_result_reference_error(
    "No verifiable receipt in the reserved export directory. Use its exact sealed cut ID if available.", run)
  resolved <- tryCatch(as.character(audit_resolved_path(path, "Decisions publication receipt")),
                       error = function(e) NULL)
  if (!identical(resolved, path)) invalid()
  size <- tryCatch(audit_regular_file_size(path, "Decisions publication receipt"), error = function(e) NULL)
  if (is.null(size) || size <= 0 || size > 16384L) invalid()
  bytes <- read_audit_bytes(path, size)
  if (length(bytes) != size) invalid()
  digest::digest(bytes, algo = "sha256", serialize = FALSE)
}

read_managed_scoring_reference <- function(run, allow_missing = FALSE) {
  path <- file.path(run$store, managed_scoring_reference_name)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (allow_missing && is.na(info$type)) return(NULL)
  invalid <- function() {
    decisions_result_reference_error("Could not verify the saved managed Decisions export reference.", run)
  }
  if (!isTRUE(info$type == "file") || !isTRUE(info$size <= 16384L)) invalid()
  bytes <- read_audit_bytes(path, info$size)
  if (length(bytes) != info$size) invalid()
  report <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  address <- decisions_result_reference_identity(run)
  if (!result_has_fields(report, c(names(address), "destination", "handoff_sha256")) ||
      !identical(report[names(address)], address) || !result_sha256(report$handoff_sha256) ||
      !result_string(report$destination) || !fs::is_absolute_path(report$destination)) invalid()
  report
}

save_managed_scoring_reference <- function(run, backend, destination, digest) {
  path <- file.path(run$store, managed_scoring_reference_name)
  document <- c(decisions_result_reference_identity(run),
                list(destination = destination, handoff_sha256 = digest))
  staged <- tempfile(".rubricllm-export-", tmpdir = run$store)
  on.exit(unlink(staged))
  write_live_document(rubric_encode_json(document), staged, run)
  link_grouped_decisions_proof(staged, path)
  if (!identical(read_managed_scoring_reference(run), document)) {
    decisions_result_reference_error("A different managed export is already saved for this run.", run)
  }
  sync_managed_scoring_receipts(backend, run, managed_scoring_reference_name)
}

managed_scoring_export_directory <- function(run, destination) {
  if (is.null(run$managed_backend_payload_sha256)) {
    if (!is.null(destination)) decisions_cut_invalid("A separate export directory requires a managed run.")
    return(NULL)
  }
  if (is.null(destination)) decisions_cut_invalid("Supply the separate managed export directory.")
  path <- path.expand(scoring_value(destination, "path", "destination"))
  parent <- normalizePath(dirname(path), winslash = "/", mustWork = TRUE)
  if (dir.exists(path)) normalizePath(path, winslash = "/", mustWork = TRUE) else
    file.path(parent, basename(path))
}

decisions_results_backend <- function(run, backend) {
  if (!is.null(run$managed_backend_payload_sha256)) {
    backend <- scoring_run_backend(run, backend)
    backend$decisions_snapshots <- TRUE
    return(backend)
  }
  if (!identical(unname(Sys.info()[["sysname"]]), "Linux")) {
    decisions_results_unsupported("Decisions result handoff requires Linux.", run)
  }
  common_required <- ordinary_decisions_handle(run) || identical(run$provider, "mock")
  roles <- if (common_required) study_batch_backend_role else
    c(rubric_decisions_backend_roles(run, decisions_results_roles), study_batch_backend_role)
  backend <- tryCatch(scoring_run_backend(run, backend),
    rubricllm_backend_not_found = function(e) {
      stop(errorCondition(
        sprintf("No usable JudgmentLLM executable found via %s. %s", e$source,
                decisions_backend_hint(roles)),
        class = "rubricllm_backend_not_found", source = e$source
      ))
    }
  )
  identity <- verify_decisions_backend(backend, run, roles)
  backend$decisions_snapshots <- backend_identity_matches(identity, read_backend_pin(study_batch_backend_role))
  backend
}

independent_decisions_results_roles <- c("openai_decisions_results_backend", openai_bound_progress_roles)
decisions_results_roles <- c(independent_decisions_results_roles, "grouped_decisions_results_backend")

decisions_backend_hint <- function(roles) {
  paste(
    "Use a console from compatibility.json with the reviewed wheel role",
    paste(roles, collapse = " or "), "as applicable.",
    "Select it with `backend`, the `rubricllm.backend` option or `RUBRICLLM_BACKEND`.",
    "With no override, discovery uses only the first executable `judgmentllm` on PATH."
  )
}

verify_decisions_backend <- function(backend, run = NULL, roles,
                                     identity = installed_backend_identity(backend, deadline),
                                     deadline = NULL) {
  pins <- lapply(roles, read_backend_pin)
  hint <- decisions_backend_hint(roles)
  if (all(vapply(pins, is.null, logical(1)))) {
    decisions_results_unsupported(
      paste("This rubricLLM build has no accepted Decisions backend pin for these roles.", hint), run
    )
  }
  if (is.null(identity)) {
    decisions_results_unsupported(paste(
      "The selected JudgmentLLM console did not provide compatible installed build identity.", hint
    ), run)
  }
  if (!any(vapply(pins, function(pin) backend_identity_matches(identity, pin), logical(1)))) {
    decisions_results_unsupported(paste(
      "The selected JudgmentLLM build does not match the reviewed Decisions payload.",
      hint
    ), run)
  }
  invisible(identity)
}

decisions_handoff_version <- function(run) {
  if (jev_bound_decisions_route(run)) return(4L)
  if (gemini_bound_decisions_route(run)) return(3L)
  1L
}

decisions_extra_cut_marks <- function(run, version = decisions_handoff_version(run)) {
  if (version >= 3L) c("usage_high_water_mark", "event_high_water_mark")
}

decisions_results_call <- function(operation, run, backend, digest = NULL, destination = NULL,
                                   cut_id = NULL, timeout = 3600, on_poll = NULL,
                                   recover_bound = FALSE) {
  command <- paste("results", operation)
  publish <- operation == "publish-decisions"
  snapshot <- publish && isTRUE(backend$decisions_snapshots) && is.null(cut_id) && !recover_bound
  reply <- run_backend_process(
    backend$executable, c("results", operation, "--run", run$run_id,
                          if (is.null(destination) || publish) c("--store", run$store),
                          if (!is.null(destination)) c("--destination", destination),
                          if (!is.null(digest)) c("--handoff-sha256", digest),
                          if (!is.null(cut_id)) c("--cut-id", cut_id),
                          if (snapshot) "--snapshot", if (recover_bound) "--recover", "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    max_output_bytes = 16384L, timeout = timeout, on_poll = on_poll
  )
  response <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL)
  invalid <- function() stop(errorCondition(
    "JudgmentLLM returned no compatible Decisions result handoff response.",
    class = "rubricllm_backend_protocol_error", command = command, run = run,
    exit_status = reply$status
  ))
  if (!result_has_fields(response, decisions_control_fields) ||
      !identical(response$schema_version, 1L) || !identical(response$command, command) ||
      !is.null(response$run_status)) invalid()
  if (reply$status %in% c(1L, 2L) && identical(response$status, "error") &&
      (is.null(response$run_id) || identical(response$run_id, run$run_id)) &&
      !length(response$artifacts) && result_string(response$error$category) &&
      live_flag(response$error$retryable)) {
    managed_failure <- publish && !is.null(destination) &&
      identical(response$run_id, run$run_id) && identical(response$error$category, "execution")
    failure <- if (managed_failure && is.list(response$data)) response$data$storage_failure
    storage_hint <- scoring_storage_guidance(failure)
    id <- if (!is.null(storage_hint) && result_sha256(failure$cut_id)) {
      failure$cut_id
    } else if (managed_failure && result_string(response$error$message)) {
      prefix <- "Decisions export publication did not complete. Recover cut "
      tails <- c(" with --cut-id and use a new destination if it contains another cut.",
                 " with --recover at the original destination.")
      tail <- tails[endsWith(response$error$message, tails)][1L]
      if (startsWith(response$error$message, prefix) && !is.na(tail)) {
        recovered <- substr(response$error$message, nchar(prefix) + 1L, nchar(response$error$message) - nchar(tail))
        if (result_sha256(recovered)) recovered
      }
    }
    if (!is.null(id) && !is.null(cut_id) && !identical(id, cut_id)) invalid()
    hint <- if (!is.null(id)) {
      sprintf("Recover the sealed cut with cut_id = \"%s\".", id)
    } else if (publish && !is.null(destination) && identical(reply$status, 2L) &&
               identical(response$run_id, run$run_id) && identical(response$error$category, "validation") &&
               result_string(response$error$message) &&
               startsWith(response$error$message, "Decisions export directory is not trusted.")) {
      paste("The export folder or a parent failed a permission or link check.",
            "Keep the original run and receipt. For a new export use a private folder.",
            "For an existing export, keep the files unchanged and ask for recovery help.")
    } else if (publish && !is.null(destination)) {
      "Verify the receipt with recover = TRUE, or supply the original sealed cut_id."
    } else if (snapshot) "Check the saved preparation and retry publication when the local executor is idle." else
      if (is.null(digest)) "Check that every original request has a settled result." else
      "Use the exact digest saved from publication and the original run store."
    stop(errorCondition(paste(c(sprintf("JudgmentLLM %s rejected this cut.", command),
                               storage_hint, hint), collapse = " "),
                        class = "rubricllm_backend_command_error", command = command,
                        run = run, exit_status = reply$status, category = response$error$category,
                        retryable = response$error$retryable, cut_id = id,
                        destination = destination,
                        storage_failure = if (!is.null(storage_hint)) failure))
  }
  data <- response$data
  version <- data$handoff_version
  v5 <- identical(version, 5L)
  allowed_versions <- if (snapshot || recover_bound || !is.null(cut_id) || ordinary_decisions_handle(run)) 5L else
    c(decisions_handoff_version(run), if (isTRUE(backend$decisions_snapshots)) 5L)
  if (!identical(reply$status, 0L) || !identical(response$status, "ok") ||
      !identical(response$run_id, run$run_id) || !is.null(response$error) ||
      !result_has_fields(data, c("handoff_version", "handoff_sha256",
                                 if (v5) c("coverage", "result_high_water_mark"))) ||
      !is.integer(version) || !result_count(version) || !version %in% allowed_versions ||
      (v5 && (!valid_decisions_cut_coverage(data$coverage) || !result_count(data$result_high_water_mark))) ||
      !result_sha256(data$handoff_sha256) ||
      (!is.null(digest) && !identical(data$handoff_sha256, digest)) ||
      !result_has_fields(response$artifacts, "handoff") ||
      !result_string(response$artifacts$handoff)) invalid()

  path <- batch_path(response$artifacts$handoff)
  directory <- dirname(dirname(dirname(path)))
  digest <- data$handoff_sha256
  location <- if (!is.null(destination)) {
    v5 && identical(directory, destination)
  } else {
    fs::path_has_parent(directory, run$store) &&
      (!v5 || identical(dirname(directory), file.path(run$store, "runs")))
  }
  if (!location || !identical(path, file.path(directory, decisions_object_path(digest)))) invalid()
  list(path = path, directory = directory, digest = digest, version = version,
       portable = !is.null(destination),
       coverage = data$coverage, result_high_water_mark = data$result_high_water_mark)
}

valid_decisions_cut_coverage <- function(coverage) {
  counts <- c("planned_assessments", "planned_requests", "admitted_assessments", "unresolved_attempts")
  result_has_fields(coverage, c(counts, "execution_settled")) &&
    all(vapply(coverage[counts], result_count, logical(1))) &&
    live_flag(coverage$execution_settled) &&
    coverage$admitted_assessments <= coverage$planned_assessments &&
    (!coverage$execution_settled || coverage$unresolved_attempts == 0L)
}

decisions_object_path <- function(sha256) file.path("objects", substr(sha256, 1L, 2L), sha256)

decisions_cut_invalid <- function(detail) {
  stop(errorCondition(paste("Invalid verified Decisions result cut.", detail),
                      class = "rubricllm_decisions_cut_invalid"))
}

read_decisions_metadata <- function(path, sha256, limit, byte_length = NULL) {
  resolved <- as.character(audit_resolved_path(path, "Decisions cut metadata"))
  if (!identical(resolved, path)) decisions_cut_invalid("Metadata path changed.")
  size <- audit_regular_file_size(path, "Decisions cut metadata")
  if (size > limit || (!is.null(byte_length) && size != byte_length)) {
    decisions_cut_invalid("Metadata exceeds its byte commitment.")
  }
  bytes <- read_audit_bytes(path, size)
  if (length(bytes) != size || !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE),
                                           sha256)) {
    decisions_cut_invalid("Metadata bytes differ from the saved SHA-256.")
  }
  result_json(rubric_decode_text(bytes, "Decisions cut metadata"), "Decisions cut metadata")
}

read_decisions_handoff <- function(cut, run) {
  receipt <- read_decisions_metadata(cut$path, cut$digest, 16L * 1024L)
  version <- cut$version %||% decisions_handoff_version(run)
  v5 <- identical(version, 5L)
  marks <- decisions_extra_cut_marks(run, version)
  fields <- c("handoff_version", "run_id", "store_identity", "source_manifest_sha256", "bundle_id",
              "provenance_manifest", "result_high_water_mark", "result_rows", "results", marks,
              if (v5) "coverage")
  if (!result_has_fields(receipt, fields) ||
      !identical(receipt$handoff_version, version) ||
      !identical(receipt$run_id, run$run_id) ||
      !result_sha256(receipt$source_manifest_sha256) ||
      (!is.null(run$source_manifest_sha256) &&
        !identical(receipt$source_manifest_sha256, run$source_manifest_sha256)) ||
      !result_sha256(receipt$bundle_id) || !result_count(receipt$result_rows) ||
      !result_count(receipt$result_high_water_mark) || (!v5 && receipt$result_rows < 1) ||
      (v5 && (!valid_decisions_cut_coverage(receipt$coverage) ||
               !identical(receipt$coverage[names(cut$coverage)], cut$coverage) ||
               !identical(receipt$result_high_water_mark, cut$result_high_water_mark))) ||
      receipt$result_rows > receipt$result_high_water_mark ||
      !all(vapply(receipt[marks], result_count, logical(1)))) {
    decisions_cut_invalid("Receipt does not match the original run or result cut.")
  }
  receipt
}

read_decisions_results <- function(cut, receipt, run, progress = NULL) {
  file <- receipt$provenance_manifest
  if (!live_object(file) || !identical(file$schema_version, 1L) ||
      !identical(file$media_type, "application/json") || !result_count(file$byte_length) ||
      !result_sha256(file$sha256) || !identical(file$relative_path, decisions_object_path(file$sha256))) {
    decisions_cut_invalid("Invalid provenance descriptor.")
  }
  manifest <- read_decisions_metadata(file.path(cut$directory, file$relative_path), file$sha256,
                                      1024L^2, file$byte_length)
  v5 <- identical(receipt$handoff_version, 5L)
  provenance_version <- if (jev_bound_decisions_route(run)) 3L else
    if (gemini_bound_decisions_route(run)) 4L else
      if (v5 && identical(run$provider, "mock")) 1L else 2L
  marks <- decisions_extra_cut_marks(run, receipt$handoff_version %||% decisions_handoff_version(run))
  binding <- c("run_id", "bundle_id", "source_manifest_sha256", "result_high_water_mark", marks)
  files <- manifest[["files"]]
  if (!live_object(manifest) || !identical(manifest$schema_version, 1L) ||
      !identical(manifest$provenance_manifest_version, provenance_version) ||
      !identical(manifest$normalized_result_schema, 1L) ||
      (provenance_version != 1L && (!identical(manifest$physical_row_version, provenance_version) ||
                                   !identical(manifest$question_row_version, 1L))) ||
      !identical(manifest[binding], receipt[binding]) || !is.list(files) ||
      !identical(vapply(files, function(f) f[["name"]], ""), c("questions.jsonl", "questions.csv",
                                                               "physical.jsonl", "physical.csv"))) {
    decisions_cut_invalid("Provenance does not match the saved result cut.")
  }
  read_records <- function(entry) read_audit_records(entry, cut$directory, progress = progress,
                                                    stream = TRUE)
  records <- read_records(list(name = "results.jsonl", schema_version = 1L,
                               rows = receipt$result_rows, artifact = receipt$results))
  results <- rubric_result_frame(records)
  questions <- read_records(files[[1L]])
  physical <- read_records(files[[3L]])
  if (!is.null(progress)) progress("Checking result and usage links")
  usage <- decisions_usage_rows(list(manifest = manifest, questions = questions, physical = physical))
  task_ids <- vapply(questions, decisions_usage_task, "")
  question_key <- if (v5) {
    ids <- vapply(lapply(questions, `[[`, "identity"), `[[`, "", "attempt_id")
    paste(ids, task_ids, sep = "\r", recycle0 = TRUE)
  } else task_ids
  result_key <- if (v5) paste(results$attempt_id, results$task_id, sep = "\r", recycle0 = TRUE) else
    results$task_id
  at <- match(result_key, question_key)
  if ((!v5 && (length(questions) != nrow(results) || anyDuplicated(usage$request_uid))) ||
      anyDuplicated(question_key) || anyDuplicated(result_key) || anyNA(at) ||
      any(usage$n_score_slots == 0L) ||
      !all(results$run_id %in% run$run_id & results$provider %in% run$provider &
           results$endpoint %in% run$endpoint & results$mode %in% run$mode &
           results$manifest_sha256 %in% receipt$source_manifest_sha256)) {
    decisions_cut_invalid("Result, question or physical identities differ.")
  }
  ordered <- questions[at]
  identities <- lapply(ordered, `[[`, "identity")
  members <- lapply(ordered, `[[`, "question")
  if (!identical(vapply(ordered, `[[`, "", "source_record_id"), results$item_id) ||
      !identical(vapply(members, `[[`, "", "trait_id"), results$trait_id) ||
      !identical(vapply(ordered, `[[`, "", "status"), results$status) ||
      !identical(vapply(identities, `[[`, "", "request_uid"), results$request_uid) ||
      !identical(vapply(identities, `[[`, "", "attempt_id"), results$attempt_id)) {
    decisions_cut_invalid("A result differs from its committed question link.")
  }
  for (record in physical) {
    evidence <- record$selected_usage
    fields <- c("run_id", "request_uid", "attempt_id", "submission_id")
    if (!identical(record$physical_provenance_version, provenance_version) ||
        (!v5 && identical(record$invocation_evidence, "unknown")) ||
        (!is.null(evidence) &&
         (!identical(evidence[fields], record$identity[fields]) ||
          !identical(evidence$observation_id, record$observation_id) ||
          !identical(evidence$provider, run$provider) || !identical(evidence$endpoint, run$endpoint)))) {
      decisions_cut_invalid("Usage differs from its physical submission.")
    }
  }
  if (provenance_version >= 3L) {
    # The backend verifies each rejection against its original invocation and
    # terminal results. Keep that evidence on the physical row.
    usage$transport_rejection <- I(lapply(physical, `[[`, "rejection"))
  }
  output <- list(results = results, usage = usage, handoff_sha256 = cut$digest, bundle_id = receipt$bundle_id)
  if (v5) {
    output$coverage <- receipt$coverage
    output$assessments <- decisions_snapshot_assessments(questions, results, receipt$coverage, run)
  }
  structure(output, class = "rubric_scoring_results")
}

decisions_snapshot_assessments <- function(questions, results, coverage, run) {
  initial <- Filter(function(row) is.null(row$parent_commitment_sha256), questions)
  ids <- lapply(initial, `[[`, "identity")
  tasks <- vapply(initial, decisions_usage_task, "")
  request <- vapply(ids, `[[`, "", "request_uid")
  admitted <- unique(results$task_id[results$status == "complete"])
  answered <- vapply(questions, function(row) !is.null(row$status) &&
                       result_sha256(row$normalized_result_sha256), logical(1))
  if (length(tasks) != coverage$planned_assessments || anyDuplicated(tasks) ||
      length(unique(request)) != coverage$planned_requests ||
      sum(answered) != nrow(results) || !all(results$task_id %in% tasks) ||
      length(admitted) != coverage$admitted_assessments) {
    decisions_cut_invalid("Rows do not match the sealed scientific coverage.")
  }
  data.frame(run_id = rep(run$run_id, length(tasks)), task_id = tasks,
             item_id = vapply(initial, `[[`, "", "source_record_id"),
             trait_id = vapply(lapply(initial, `[[`, "question"), `[[`, "", "trait_id"),
             request_uid = request, has_result = tasks %in% results$task_id,
             score_admitted = tasks %in% admitted)
}
