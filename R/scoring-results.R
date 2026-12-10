#' Publish and reopen grouped OpenAI Decisions results
#'
#' @param run The original `openai/decisions` live or managed bulk-live run
#'   handle from [score_responses()] with `recovery_safe = TRUE`, or its
#'   original directory. The saved preparation proof must be available.
#' @param handoff_sha256 The digest returned by [publish_scoring_results()].
#' @param backend `NULL` for [rubricllm_backend()] discovery, or an explicit
#'   executable path or descriptor for the reviewed
#'   `grouped_decisions_results_backend` in `compatibility.json`.
#' @return `publish_scoring_results()` returns a character SHA-256 digest.
#'   Save it alongside the original run handle. `scoring_results()` returns
#'   a list with `results` (the normalized data frame from
#'   [read_rubric_results()]), `usage` (one row per physical submission),
#'   `handoff_sha256` and `bundle_id`. Join usage to results by `run_id`,
#'   `request_uid` and `attempt_id` within the saved cut. Sum usage from its
#'   own table to count grouped requests once. Unavailable counters and cost
#'   are `NA`. Reported cost retains the original decimal string.
#' @details Both operations run offline without provider credentials.
#'   Publication explicitly writes derived result artifacts in the original
#'   store. The backend requires every original question to have a committed
#'   result and every original request to have a settled disposition.
#'   Invalid or unsuccessful trait results are included. Uncertain sends
#'   block publication.
#'
#'   Reopening verifies the saved cut in the original store generation
#'   without querying the execution registry or writing files. Keep the
#'   original directory on stable local Linux storage (verified on ext4).
#'   The backend caps the receipt at 16 KiB, metadata at 1 MiB per file and
#'   each JSONL file at 16 MiB. R checks the exact bytes it consumes against
#'   the verified cut and preserves missing scores, selections and explanations.
#'   Verify the pinned wheel SHA-256 at installation. Both operations check
#'   the selected backend's installed payload fingerprint.
#' @export
publish_scoring_results <- function(run, backend = NULL) {
  run <- decisions_results_handle(run)
  backend <- decisions_results_backend(run, backend)
  # Check the saved preparation before asking the backend to publish.
  prove_grouped_decisions(run, backend, inspect = TRUE)
  cut <- decisions_results_call("publish-decisions", run, backend)
  read_decisions_handoff(cut, run)
  cut$digest
}

#' @rdname publish_scoring_results
#' @export
scoring_results <- function(run, handoff_sha256, backend = NULL) {
  if (missing(handoff_sha256) || !result_sha256(handoff_sha256)) {
    stop("Supply the SHA-256 digest from publish_scoring_results().", call. = FALSE)
  }
  run <- decisions_results_handle(run)
  backend <- decisions_results_backend(run, backend)
  cut <- decisions_results_call("open-decisions", run, backend, handoff_sha256)
  receipt <- read_decisions_handoff(cut, run)
  source <- read_decisions_metadata(file.path(cut$directory, "manifest.json"),
                                    receipt$source_manifest_sha256, 1024L^2)
  if (!identical(source[["preparation_identity"]], run$preparation_identity)) {
    decisions_cut_invalid("Saved preparation identity does not match the sealed manifest.")
  }
  read_decisions_results(cut, receipt, run)
}

decisions_results_handle <- function(run) {
  run <- scoring_saved_handle(run)
  if (!grouped_openai_decisions(run) || !run$mode %in% live_modes) {
    decisions_results_unsupported("Result handoff requires an OpenAI Decisions live or managed bulk-live run.", run)
  }
  if (!grouped_decisions_handle(run) || is.null(run$run_id) ||
      !result_sha256(run[["source_manifest_sha256"]])) {
    stop(errorCondition(paste(
      "Result handoff requires the original recovery_safe = TRUE grouped Decisions handle",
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
    decisions_results_unsupported("Grouped Decisions result handoff requires Linux.", run)
  }
  backend <- scoring_run_backend(run, backend)
  pin <- read_backend_pin("grouped_decisions_results_backend")
  reply <- run_backend_process(
    backend$executable, c("installed-identity", "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1"),
    timeout = 5, max_output_bytes = 4096L
  )
  response <- tryCatch(jsonlite::parse_json(reply$stdout), error = function(e) NULL)
  if (!identical(reply$status, 0L) || !result_has_fields(response, decisions_control_fields) ||
      !identical(response$schema_version, 1L) || !identical(response$command, "installed-identity") ||
      !identical(response$status, "ok") || !is.null(response$run_id) ||
      !is.null(response$run_status) || !is.null(response$error) ||
      !live_object(response$artifacts) || length(response$artifacts) ||
      !live_object(response$data) ||
      !identical(response$data$installed_identity_version, 1L) ||
      !identical(response$data$package_version, pin$version) ||
      !identical(response$data$package_payload_sha256, pin$package_payload_sha256)) {
    decisions_results_unsupported(paste(
      "The selected JudgmentLLM build does not match the reviewed grouped Decisions result handoff payload.",
      "Select the grouped_decisions_results_backend wheel in compatibility.json."
    ), run)
  }
  backend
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
      !identical(data$handoff_version, 1L) || !result_sha256(data$handoff_sha256) ||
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
  fields <- c("handoff_version", "run_id", "store_identity", "source_manifest_sha256", "bundle_id",
              "provenance_manifest", "result_high_water_mark", "result_rows", "results")
  if (!result_has_fields(receipt, fields) || !identical(receipt$handoff_version, 1L) ||
      !identical(receipt$run_id, run$run_id) ||
      !identical(receipt$source_manifest_sha256, run$source_manifest_sha256) ||
      !result_sha256(receipt$bundle_id) || !result_count(receipt$result_rows) ||
      !result_count(receipt$result_high_water_mark) || receipt$result_rows < 1 ||
      receipt$result_rows > receipt$result_high_water_mark) {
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
  binding <- c("run_id", "bundle_id", "source_manifest_sha256", "result_high_water_mark")
  files <- manifest[["files"]]
  if (!live_object(manifest) || !identical(manifest$schema_version, 1L) ||
      !identical(manifest$provenance_manifest_version, 2L) ||
      !identical(manifest$normalized_result_schema, 1L) ||
      !identical(manifest$physical_row_version, 2L) || !identical(manifest$question_row_version, 1L) ||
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
    if (!identical(record$physical_provenance_version, 2L) ||
        identical(record$invocation_evidence, "unknown") ||
        (!is.null(evidence) &&
         (!identical(evidence[fields], record$identity[fields]) ||
          !identical(evidence$observation_id, record$observation_id) ||
          !identical(evidence$provider, run$provider) || !identical(evidence$endpoint, run$endpoint)))) {
      decisions_cut_invalid("Usage differs from its physical submission.")
    }
  }
  list(results = results, usage = usage, handoff_sha256 = cut$digest, bundle_id = receipt$bundle_id)
}
