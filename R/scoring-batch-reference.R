batch_settled_backend_role <- "settled_direct_batch_backend"

batch_settled_cut <- function(cut, run, invalid, proof = run$batch$create_proof_sha256) {
  hashes <- c("store_sha256", "source_manifest_sha256", "create_proof_sha256",
              "bundle_id", "audit_manifest_sha256")
  fields <- c("schema_version", "run_id", "provider", "model", hashes)
  if (!result_has_fields(cut, fields) ||
      !identical(cut$schema_version, 1L) ||
      !identical(cut$run_id, run$run_id) ||
      !identical(cut$provider, run$provider) ||
      !identical(cut$model, run$model) ||
      !identical(cut$source_manifest_sha256, run$batch$manifest_sha256) ||
      !all(vapply(cut[hashes], result_sha256, logical(1))) ||
      (!is.null(proof) && !identical(cut$create_proof_sha256, proof))) invalid()
  cut[fields]
}

batch_result_reference_path <- function(run) {
  file.path(run$store, "rubricllm-batch-result-reference.json")
}

batch_result_reference_error <- function(message, run) {
  stop(errorCondition(message, class = "rubricllm_result_reference_error", run = run))
}

scoring_single_named_batch_cut <- function(run, backend) {
  directory <- dirname(batch_audit_manifest_path(run, strrep("0", 64L)))
  candidates <- sub("[.]json$", "", list.files(directory, pattern = "^[0-9a-f]{64}[.]json$"))
  candidates <- Filter(function(id) {
    verified <- tryCatch(scoring_batch_provenance(run, bundle_id = id, backend = backend,
                                                 progress = FALSE), error = function(e) NULL)
    identical(verified$manifest$bundle_id, id)
  }, candidates)
  if (length(candidates) > 1L) {
    batch_result_reference_error(
      paste("Choose the saved bundle_id:", paste(candidates, collapse = ", ")), run
    )
  }
  if (length(candidates)) candidates
}

read_batch_result_reference <- function(run, missing_message = NULL) {
  version <- if (batch_original_waves(run)) {
    2L
  } else if (batch_gemini_route(run)) {
    if (!batch_gemini_stream_run(run)) {
      batch_result_reference_error(
        "Only streamed Gemini V19 supports a saved final reference. Supply the published audit bundle_id for this run.",
        run
      )
    }
    3L
  }
  path <- batch_result_reference_path(run)
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (is.na(info$type)) {
    batch_result_reference_error(
      missing_message %||%
        "No saved settled Batch reference. Collect with save_reference = TRUE or supply an explicit bundle_id.",
      run
    )
  }
  invalid <- function() {
    batch_result_reference_error("Invalid or mismatched saved settled Batch reference.", run)
  }
  limit <- 4096L
  if (!isTRUE(info$type == "file") || !result_count(info$size) || info$size > limit) invalid()
  cut <- tryCatch({
    bytes <- readBin(path, "raw", n = limit + 1L)
    if (length(bytes) != info$size) invalid()
    jsonlite::parse_json(rawToChar(bytes))
  }, error = function(e) invalid(), warning = function(w) invalid())
  if (is.null(version)) return(batch_settled_cut(cut, run, invalid))
  hashes <- c("source_manifest_sha256", "bundle_id", "audit_manifest_sha256")
  fields <- c("schema_version", "run_id", "provider", "model", hashes)
  if (!result_has_fields(cut, fields) || !identical(cut$schema_version, version) ||
      !identical(cut$run_id, run$run_id) || !identical(cut$provider, run$provider) ||
      !identical(cut$model, run$model) ||
      !identical(cut$source_manifest_sha256, run$batch$manifest_sha256) ||
      !all(vapply(cut[hashes], result_sha256, logical(1)))) invalid()
  cut[fields]
}

save_batch_result_reference <- function(run, cut, keep_existing = FALSE) {
  path <- batch_result_reference_path(run)
  if (is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
    staged <- tempfile(".rubricllm-batch-reference-", tmpdir = run$store)
    on.exit(unlink(staged))
    write_live_document(rubric_encode_json(cut), staged, run)
    # Publish a complete document without replacing a racing or existing reference.
    if (!suppressWarnings(file.link(staged, path)) &&
        is.na(fs::file_info(path, follow = FALSE, fail = FALSE)$type)) {
      batch_result_reference_error("Could not save the settled Batch reference.", run)
    }
  }
  saved <- read_batch_result_reference(run)
  if (!keep_existing && !identical(saved, cut)) {
    batch_result_reference_error("A different settled Batch reference is already saved.", run)
  }
  invisible(saved)
}

named_batch_reference <- function(run, audit, schema_version) {
  manifest <- audit$manifest
  path <- batch_audit_manifest_path(run, manifest$bundle_id)
  bytes <- read_audit_manifest_bytes(path)
  recorded <- result_json(rubric_decode_text(bytes, "Audit"), "Audit manifest")
  if (!same_audit_manifest(recorded, manifest)) {
    batch_result_reference_error("The named Batch audit manifest changed during verification.", run)
  }
  list(schema_version = schema_version, run_id = run$run_id, provider = run$provider, model = run$model,
       source_manifest_sha256 = run$batch$manifest_sha256, bundle_id = manifest$bundle_id,
       audit_manifest_sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE))
}

same_audit_manifest <- function(x, y) {
  ordered <- function(value) {
    if (!is.list(value)) return(value)
    if (!is.null(names(value))) value <- value[order(names(value), method = "radix")]
    lapply(value, ordered)
  }
  identical(ordered(x), ordered(y))
}
