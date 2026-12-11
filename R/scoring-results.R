#' Publish and reopen verified Decisions rubric results
#'
#' @param run The original live or managed bulk-live run for OpenAI Decisions,
#'   Gemini Developer `gemini-decision-1` or TypeSafe Jev `jev-1.14.0`, as a
#'   handle from [score_responses()] with `recovery_safe = TRUE`, or its
#'   original directory. The saved preparation proof must be available for
#'   either grouped or explicit single-question scoring.
#' @param handoff_sha256 The digest returned by [publish_scoring_results()].
#'   Omit it to read the result reference saved for the original run.
#' @param save_reference Logical. Set to `TRUE` to save one result reference
#'   beside the original run handle. The default returns the publication
#'   digest without saving a reference.
#' @param backend `NULL` to use the `rubricllm.backend` option, then
#'   `RUBRICLLM_BACKEND`, then the first executable `judgmentllm` on `PATH`.
#'   An explicit executable path or [rubricllm_backend()] descriptor takes
#'   precedence. Use the verified `jev_decisions_results_backend` wheel in
#'   `compatibility.json` for all three routes. The earlier OpenAI and Gemini
#'   result pins remain available for their supported cuts.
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
#'   Use [summary()][summary.rubric_scoring_results] for an offline overview.
#' @details Both operations run offline without provider credentials.
#'   Publication explicitly writes derived result artifacts in the original
#'   store. The backend requires every original question to have a committed
#'   result and every original request to have a settled disposition.
#'   Invalid or unsuccessful trait results are included. Uncertain sends
#'   block publication.
#'
#'   `save_reference = TRUE` saves the verified digest in
#'   `rubricllm-result-reference.json` beside the original run handle.
#'   A repeat verifies and returns the saved digest. The reference stays
#'   pinned to one cut even when other cuts are published. Pass an explicit
#'   digest to reopen a historical cut or to use a digest saved separately.
#'   A missing, malformed or mismatched reference stops an implicit selection.
#'   The Linux helper bounds reference reads and checks file identity during
#'   validation and synchronization.
#'
#'   Reopening verifies the saved cut in the original store generation
#'   without querying the execution registry or writing files. Keep the
#'   original directory on stable local Linux storage (verified on ext4).
#'   The backend caps the receipt at 16 KiB, metadata at 1 MiB per file and
#'   each JSONL file at 16 MiB. R checks the exact bytes it consumes against
#'   the verified cut and preserves missing scores, selections and explanations.
#'   Gemini and Jev results retain the ordered native probabilities, provider expected
#'   index, code-weighted expected score, modal category and supplied confidence
#'   in their respective normalized fields.
#'   Verify the pinned wheel SHA-256 at installation. Both operations check
#'   the selected backend's installed payload fingerprint. A missing or
#'   incompatible selection stops the operation. Only use trusted consoles.
#' @export
publish_scoring_results <- function(run, backend = NULL, save_reference = FALSE) {
  if (!live_flag(save_reference)) stop("`save_reference` must be TRUE or FALSE.", call. = FALSE)
  run <- decisions_results_handle(run)
  reference <- if (save_reference) read_decisions_result_reference(run, allow_missing = TRUE)
  saved <- reference$digest
  backend <- decisions_results_backend(run, backend)
  if (is.null(saved)) {
    # Check the saved preparation before asking the backend to publish.
    prove_grouped_decisions(run, backend, inspect = TRUE)
    cut <- decisions_results_call("publish-decisions", run, backend)
  } else {
    cut <- decisions_results_call("open-decisions", run, backend, saved)
  }
  receipt <- read_decisions_handoff(cut, run)
  if (save_reference) {
    verify_decisions_result_source(cut, receipt, run)
    save_decisions_result_reference(run, cut$digest, reference)
  }
  cut$digest
}

#' @rdname publish_scoring_results
#' @export
scoring_results <- function(run, handoff_sha256, backend = NULL) {
  if (!missing(handoff_sha256) && !result_sha256(handoff_sha256)) {
    stop("Supply the SHA-256 digest from publish_scoring_results().", call. = FALSE)
  }
  run <- decisions_results_handle(run)
  if (missing(handoff_sha256)) handoff_sha256 <- read_decisions_result_reference(run)$digest
  backend <- decisions_results_backend(run, backend)
  cut <- decisions_results_call("open-decisions", run, backend, handoff_sha256)
  receipt <- read_decisions_handoff(cut, run)
  verify_decisions_result_source(cut, receipt, run)
  read_decisions_results(cut, receipt, run)
}

verify_decisions_result_source <- function(cut, receipt, run) {
  source <- read_decisions_metadata(file.path(cut$directory, "manifest.json"),
                                    receipt$source_manifest_sha256, 1024L^2)
  if (!identical(source[["preparation_identity"]], run$preparation_identity)) {
    decisions_cut_invalid("Saved preparation identity does not match the sealed manifest.")
  }
  if (decisions_handoff_version(run) >= 3L) {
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

decisions_results_handle <- function(run) {
  run <- scoring_saved_handle(run)
  if (!bound_rubric_decisions_route(run) || !run$mode %in% live_modes) {
    decisions_results_unsupported(
      paste("Result handoff requires live or managed bulk-live on OpenAI Decisions,",
            "Gemini Developer gemini-decision-1 or TypeSafe Jev jev-1.14.0."),
      run
    )
  }
  if (!grouped_decisions_handle(run) || is.null(run$run_id) ||
      !result_sha256(run[["source_manifest_sha256"]])) {
    stop(errorCondition(paste(
      "Result handoff requires the original recovery_safe = TRUE Decisions handle",
      "with its saved preparation proof."
    ), class = "rubricllm_run_identity_error", run = run))
  }
  run
}

decisions_results_unsupported <- function(message, run) {
  stop(errorCondition(message, class = "rubricllm_backend_command_error",
                      category = "unsupported_capability", retryable = FALSE, run = run))
}

decisions_control_fields <- c("schema_version", "command", "status", "run_id",
                              "run_status", "artifacts", "data", "error")

decisions_results_backend <- function(run, backend) {
  if (!identical(unname(Sys.info()[["sysname"]]), "Linux")) {
    decisions_results_unsupported("Decisions result handoff requires Linux.", run)
  }
  roles <- rubric_decisions_backend_roles(run, decisions_results_roles)
  backend <- tryCatch(scoring_run_backend(run, backend),
    rubricllm_backend_not_found = function(e) {
      stop(errorCondition(
        sprintf("No usable JudgmentLLM executable found via %s. %s", e$source,
                decisions_backend_hint(roles)),
        class = "rubricllm_backend_not_found", source = e$source
      ))
    }
  )
  verify_decisions_backend(backend, run, roles)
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

verify_decisions_backend <- function(backend, run = NULL, roles) {
  pins <- lapply(roles, read_backend_pin)
  hint <- decisions_backend_hint(roles)
  if (all(vapply(pins, is.null, logical(1)))) {
    decisions_results_unsupported(
      paste("This rubricLLM build has no accepted Decisions backend pin for these roles.", hint), run
    )
  }
  reply <- run_backend_process(
    backend$executable, c("installed-identity", "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 5, max_output_bytes = 4096L
  )
  response <- tryCatch(jsonlite::parse_json(reply$stdout),
                       error = function(e) NULL, warning = function(w) NULL)
  if (!identical(reply$status, 0L) || !result_has_fields(response, decisions_control_fields) ||
      !identical(response$schema_version, 1L) || !identical(response$command, "installed-identity") ||
      !identical(response$status, "ok") || !is.null(response$run_id) ||
      !is.null(response$run_status) || !is.null(response$error) ||
      !live_object(response$artifacts) || length(response$artifacts) ||
      !live_object(response$data) ||
      !identical(response$data$installed_identity_version, 1L) ||
      !identical(response$data$package_version, backend$version) ||
      !result_sha256(response$data$package_payload_sha256)) {
    decisions_results_unsupported(paste(
      "The selected JudgmentLLM console did not provide compatible installed build identity.", hint
    ), run)
  }
  if (!any(vapply(pins, function(pin) {
    identical(response$data$package_version, pin$version) &&
      identical(response$data$package_payload_sha256, pin$package_payload_sha256)
  }, logical(1)))) {
    decisions_results_unsupported(paste(
      "The selected JudgmentLLM build does not match the reviewed Decisions payload.",
      hint
    ), run)
  }
}

decisions_handoff_version <- function(run) {
  if (jev_bound_decisions_route(run)) return(4L)
  if (gemini_bound_decisions_route(run)) return(3L)
  1L
}

decisions_extra_cut_marks <- function(run) {
  if (decisions_handoff_version(run) >= 3L) c("usage_high_water_mark", "event_high_water_mark")
}

decisions_results_call <- function(operation, run, backend, digest = NULL) {
  command <- paste("results", operation)
  reply <- run_backend_process(
    backend$executable, c("results", operation, "--run", run$run_id, "--store", run$store,
                          if (!is.null(digest)) c("--handoff-sha256", digest), "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    max_output_bytes = 16384L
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
    hint <- if (is.null(digest)) "Check that every original request has a settled result." else
      "Use the exact digest saved from publication and the original run store."
    stop(errorCondition(sprintf("JudgmentLLM %s rejected this cut. %s", command, hint),
                        class = "rubricllm_backend_command_error", command = command,
                        run = run, exit_status = reply$status, category = response$error$category,
                        retryable = response$error$retryable))
  }
  data <- response$data
  if (!identical(reply$status, 0L) || !identical(response$status, "ok") ||
      !identical(response$run_id, run$run_id) || !is.null(response$error) ||
      !result_has_fields(data, c("handoff_version", "handoff_sha256")) ||
      !identical(data$handoff_version, decisions_handoff_version(run)) ||
      !result_sha256(data$handoff_sha256) ||
      (!is.null(digest) && !identical(data$handoff_sha256, digest)) ||
      !result_has_fields(response$artifacts, "handoff") ||
      !result_string(response$artifacts$handoff)) invalid()

  path <- response$artifacts$handoff
  directory <- dirname(dirname(dirname(path)))
  digest <- data$handoff_sha256
  if (!fs::path_has_parent(directory, run$store) ||
      !identical(path, file.path(directory, decisions_object_path(digest)))) invalid()
  list(path = path, directory = directory, digest = digest)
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
  marks <- decisions_extra_cut_marks(run)
  fields <- c("handoff_version", "run_id", "store_identity", "source_manifest_sha256", "bundle_id",
              "provenance_manifest", "result_high_water_mark", "result_rows", "results", marks)
  if (!result_has_fields(receipt, fields) ||
      !identical(receipt$handoff_version, decisions_handoff_version(run)) ||
      !identical(receipt$run_id, run$run_id) ||
      !identical(receipt$source_manifest_sha256, run$source_manifest_sha256) ||
      !result_sha256(receipt$bundle_id) || !result_count(receipt$result_rows) ||
      !result_count(receipt$result_high_water_mark) || receipt$result_rows < 1 ||
      receipt$result_rows > receipt$result_high_water_mark ||
      !all(vapply(receipt[marks], result_count, logical(1)))) {
    decisions_cut_invalid("Receipt does not match the original run or result cut.")
  }
  receipt
}

read_decisions_results <- function(cut, receipt, run) {
  file <- receipt$provenance_manifest
  if (!live_object(file) || !identical(file$schema_version, 1L) ||
      !identical(file$media_type, "application/json") || !result_count(file$byte_length) ||
      !result_sha256(file$sha256) || !identical(file$relative_path, decisions_object_path(file$sha256))) {
    decisions_cut_invalid("Invalid provenance descriptor.")
  }
  manifest <- read_decisions_metadata(file.path(cut$directory, file$relative_path), file$sha256,
                                      1024L^2, file$byte_length)
  provenance_version <- if (jev_bound_decisions_route(run)) 3L else
    if (gemini_bound_decisions_route(run)) 4L else 2L
  marks <- decisions_extra_cut_marks(run)
  binding <- c("run_id", "bundle_id", "source_manifest_sha256", "result_high_water_mark", marks)
  files <- manifest[["files"]]
  if (!live_object(manifest) || !identical(manifest$schema_version, 1L) ||
      !identical(manifest$provenance_manifest_version, provenance_version) ||
      !identical(manifest$normalized_result_schema, 1L) ||
      !identical(manifest$physical_row_version, provenance_version) ||
      !identical(manifest$question_row_version, 1L) ||
      !identical(manifest[binding], receipt[binding]) || !is.list(files) ||
      !identical(vapply(files, function(f) f[["name"]], ""), c("questions.jsonl", "questions.csv",
                                                               "physical.jsonl", "physical.csv"))) {
    decisions_cut_invalid("Provenance does not match the saved result cut.")
  }
  read_records <- function(entry) read_audit_records(entry, cut$directory, 16L * 1024L^2)
  records <- read_records(list(name = "results.jsonl", schema_version = 1L,
                               rows = receipt$result_rows, artifact = receipt$results))
  results <- rubric_result_frame(records)
  questions <- read_records(files[[1L]])
  physical <- read_records(files[[3L]])
  usage <- decisions_usage_rows(list(manifest = manifest, questions = questions, physical = physical))
  task_ids <- vapply(questions, decisions_usage_task, "")
  at <- match(results$task_id, task_ids)
  if (length(questions) != nrow(results) || anyDuplicated(task_ids) ||
      anyDuplicated(results$task_id) || anyNA(at) || anyDuplicated(usage$request_uid) ||
      any(usage$n_score_slots == 0L) ||
      !all(results$run_id %in% run$run_id & results$provider %in% run$provider &
           results$endpoint %in% run$endpoint & results$mode %in% run$mode &
           results$manifest_sha256 %in% run$source_manifest_sha256)) {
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
        identical(record$invocation_evidence, "unknown") ||
        (!is.null(evidence) &&
         (!identical(evidence[fields], record$identity[fields]) ||
          !identical(evidence$observation_id, record$observation_id) ||
          !identical(evidence$provider, run$provider) || !identical(evidence$endpoint, run$endpoint)))) {
      decisions_cut_invalid("Usage differs from its physical submission.")
    }
  }
  if (length(marks)) {
    # The backend verifies each rejection against its original invocation and
    # terminal results. Keep that evidence on the physical row.
    usage$transport_rejection <- I(lapply(physical, `[[`, "rejection"))
  }
  structure(
    list(results = results, usage = usage, handoff_sha256 = cut$digest, bundle_id = receipt$bundle_id),
    class = "rubric_scoring_results"
  )
}
