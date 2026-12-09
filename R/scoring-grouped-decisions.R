grouped_decisions_route <- function(x) {
  paste(x$provider, x$endpoint, sep = "/") %in%
    c("openai/decisions", "typesafe/systemone", "gemini/decisions", "mock/synthetic")
}

grouped_decisions_spec <- function(wire) {
  identical(wire$schema_version, 4L) && grouped_decisions_route(wire) &&
    identical(wire$execution$request_grouping$mode, "auto")
}

grouped_decisions_handle <- function(run) identical(run[["schema_version"]], 2L)

grouped_decisions_backend_hint <-
  "Use the installed JudgmentLLM console from the grouped_decisions_backend wheel in compatibility.json."

score_grouped_decisions <- function(wire, run_dir, backend, api_key, timeout, mock_fixture) {
  if (!is.null(mock_fixture) || !is.null(api_key)) {
    grouped_decisions_unsupported(
      "Bound grouped Decisions uses stock synthetic execution or offline production preparation. Omit api_key and mock_fixture."
    )
  }
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- rubricllm_backend(backend)
  run <- stage_scoring_run(wire, run_dir, backend, run_id = new_scoring_run_id(), bound = TRUE)
  handle_path <- file.path(run$store, "run-handle.json")
  identity <- scoring_lifecycle_call(c("runs", "prepare-identity"), run, backend)
  run$preparation_identity <- identity$data$preparation_identity
  write_live_handle(run, handle_path)

  prepared <- scoring_lifecycle_call(c("runs", "prepare"), run, backend,
    extra = c("--config", file.path(run$store, "scoring.json"),
              "--preparation-identity", run$preparation_identity), timeout = timeout)
  if (!identical(prepared$run_status, "submitted") ||
      !identical(prepared$data$results, 0L) ||
      !identical(prepared$data$decisions$known_invocations, 0L) ||
      !identical(prepared$data$submission_certainty$unknown, 0L) ||
      !identical(prepared$data$submission_certainty$accepted, 0L)) {
    grouped_decisions_identity_error(run)
  }
  target <- prove_grouped_decisions(run, backend, status = prepared)
  run <- target$run
  if (identical(run$provider, "mock")) {
    response <- start_grouped_decisions(run, backend, timeout)
    outcome <- live_exit_outcome(attr(response, "exit_status"))
  } else {
    response <- target$status
    outcome <- "prepared"
  }
  run[c("run_status", "outcome", "exit_status", "category", "retryable", "counts")] <- list(
    response$run_status, outcome, attr(response, "exit_status"), response$error$category,
    response$error$retryable, response$data[grouped_decisions_count_fields]
  )
  write_live_handle(run, handle_path)
  scoring_run(run)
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
    "Could not verify the original grouped Decisions preparation. Preserve the original store for reconciliation.",
    class = "rubricllm_run_identity_error", run = run, cause = cause
  ))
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

prove_grouped_decisions <- function(run, backend, status = NULL) {
  seal <- tryCatch({
    proof <- scoring_lifecycle_call(c("runs", "preparation-proof"), run, backend,
                                    extra = c("--preparation-identity", run$preparation_identity))
    original <- proof$data$source_manifest_sha256
    if (!is.null(run$source_manifest_sha256) && !identical(run$source_manifest_sha256, original)) {
      grouped_decisions_identity_error(run)
    }
    if (is.null(status)) status <- scoring_lifecycle_call(c("runs", "status"), run, backend)
    original
  },
    rubricllm_backend_command_error = function(e) grouped_decisions_identity_error(run, e),
    rubricllm_backend_protocol_error = function(e) grouped_decisions_identity_error(run, e)
  )
  require_grouped_decisions_seal(status, run, seal)
  if (is.null(run$source_manifest_sha256)) {
    # Recovery may record this proof while the original R process is still
    # running. Keep the immutable binding separate from its launch outcome.
    receipt <- grouped_decisions_proof_address(run)
    receipt$source_manifest_sha256 <- seal
    write_live_document(rubric_encode_json(receipt), grouped_decisions_proof_path(run), run)
    run$source_manifest_sha256 <- seal
  }
  list(run = run, backend = backend, status = status)
}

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

start_grouped_decisions <- function(run, backend, timeout) {
  if (!identical(run$provider, "mock")) {
    grouped_decisions_unsupported(
      "Bound production rubric dispatch is unavailable in JudgmentLLM #186. The original local preparation is saved.",
      run
    )
  }
  seal <- run$source_manifest_sha256
  response <- scoring_lifecycle_call(c("runs", "start"), run, backend,
                                     extra = c("--preparation-seal", seal), timeout = timeout)
  require_grouped_decisions_seal(response, run, seal)
  if (response$status == "ok" && response$run_status != "completed") {
    grouped_decisions_identity_error(run)
  }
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
