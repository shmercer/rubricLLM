gemini_batch_preflight_role <- "gemini_batch_preparation_proof_backend"
gemini_batch_stream_role <- "gemini_batch_stream_backend"
ordinary_gemini_batch_roles <- c(gemini_batch_preflight_role, gemini_batch_stream_role,
                                 "ordinary_gemini_batch_backend",
                                 "ordinary_gemini_batch_legacy_backend")

# Configured-credential execution is owned by the pinned backend. The
# original store contains its named create receipt and credential binding.
batch_gemini_route <- function(run) {
  identical(run$provider, "gemini") && identical(run$endpoint, "models.generate_content") &&
    credential_choice(run$model, c("gemini-3.5-flash-lite", "gemini-3.8-flash")) &&
    identical(run[["mode"]] %||% run[["execution"]][["mode"]], "batch_native")
}

batch_gemini_stream_run <- function(run) {
  batch_gemini_route(run) && if (is.null(run$batch)) {
    dir.exists(batch_gemini_marker(run, stream = TRUE))
  } else {
    manifest <- read_gemini_sealed_json(run$batch$manifest, run$batch$manifest_sha256, run)
    identical(manifest[["schema_version"]], 19L)
  }
}

check_gemini_batch_run <- function(run, backend, submitting = FALSE) {
  manifest <- read_gemini_sealed_json(run$batch$manifest, run$batch$manifest_sha256, run)
  version <- manifest[["schema_version"]]
  stream <- identical(version, 19L)
  if (!batch_gemini_configured(run) || !(identical(version, 16L) || stream) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["batch_shard_count"]], 1L) ||
      !live_object(manifest[["batch_context"]]) ||
      !identical(manifest[["batch_context"]][["model"]], run$model) ||
      (stream && (!identical(manifest[["max_result_file_bytes"]], 8388608L) ||
                  !identical(manifest$batch_context$protocol, "gemini-developer-batch-execution-v1")))) {
    batch_unsupported("Gemini execution requires the original one-job V16 or V19 preparation.", run)
  }
  roles <- if (stream) gemini_batch_stream_role else if (submitting) {
    c(gemini_batch_preflight_role, gemini_batch_stream_role)
  } else ordinary_gemini_batch_roles
  check_named_batch_audit_backend(backend, 4L, run, roles)
}

read_gemini_sealed_json <- function(path, sha256, run) {
  invalid <- function() batch_protocol_error("Gemini Batch preparation", run)
  bytes <- tryCatch({
    if (!identical(normalizePath(path, winslash = "/", mustWork = TRUE), path)) invalid()
    size <- audit_regular_file_size(path, "Gemini Batch preparation")
    if (size >= .Machine$integer.max) invalid()
    read_audit_bytes(path, size)
  }, error = function(e) invalid())
  if (length(bytes) != size ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), sha256)) invalid()
  value <- tryCatch(jsonlite::parse_json(rubric_decode_text(bytes, "Gemini Batch preparation")),
                    error = function(e) invalid())
  if (!live_object(value)) invalid()
  value
}

# Earlier V16 audit fixtures did not have an R-owned route marker or claim.
batch_gemini_marker <- function(run, stream = FALSE) {
  file.path(run$store, if (stream) ".gemini-configured-v19" else ".gemini-configured-v16")
}

batch_gemini_configured <- function(run) {
  dir.exists(batch_gemini_marker(run)) ||
    dir.exists(batch_gemini_marker(run, stream = TRUE)) ||
    dir.exists(batch_submit_claim(run))
}

batch_gemini_native_spec <- function(wire) {
  batch_gemini_route(wire) && identical(wire$prompt$structured_output, "native") &&
    identical(wire$prompt$native_mechanism, "gemini.generate_content.response_json_schema")
}

batch_gemini_prepare_remote <- function(wire, backend) {
  if (!batch_gemini_route(wire) || !identical(wire$prompt$structured_output, "native")) {
    return(FALSE)
  }
  identity <- installed_backend_identity(backend)
  if (is.null(identity)) return(FALSE)
  pins <- lapply(ordinary_gemini_batch_roles, read_backend_pin)
  any(vapply(pins, function(pin) backend_identity_matches(identity, pin), logical(1)))
}

# Submit independently verifies the preparation again under executor ownership.
check_gemini_batch_preparation <- function(run, backend, config) {
  action <- "verify-gemini-preparation"
  seal <- run$batch$manifest_sha256
  response <- batch_call(action, run, backend, c("--config", config, "--manifest-sha256", seal))
  if (response$status == "error") batch_command_error(response, run)
  proof <- response$data
  fields <- c("preparation_proof_version", "store", "config", "source_manifest_sha256")
  if (!identical(response$run_id, run$run_id) || !result_has_fields(proof, fields) ||
      !identical(proof$preparation_proof_version, 1L) ||
      !identical(batch_path(proof$store), run$store) ||
      !identical(batch_path(proof$config), config) ||
      !identical(proof$source_manifest_sha256, seal)) {
    batch_protocol_error(paste("batch", action), run, attr(response, "exit_status"))
  }
  invisible(NULL)
}

# Use the backend's offline resolver with exactly the same Gemini-only child
# environment that submission will use. This happens before the permanent R
# claim; once claimed, no absence of wire calls authorizes a second submit.
check_gemini_configured_credential <- function(run, backend, env) {
  args <- c("auth", "status", "--require", "gemini", "--json")
  process <- run_backend_credential_process(backend$executable, args, "gemini",
                                            env = env, check_configured = TRUE)
  status <- parse_auth_response(process, "status", backend$version)
  if (!identical(status$data$required_providers, list("gemini"))) {
    batch_protocol_error("auth status", run, process$status)
  }
  if (!identical(status$data$requirements_met, TRUE)) {
    stop(errorCondition("Configure a Gemini Developer key before submitting this prepared run.",
                        class = "rubricllm_backend_command_error", command = "auth status",
                        category = "validation", run = run))
  }
  invisible(NULL)
}

# Use only evidence from the named cut. The live run state can advance while
# the backend publishes or verifies an audit.
gemini_batch_final_cut <- function(run, audit) {
  jobs <- run$batch$accepted_jobs
  if (length(jobs) != 1L) return(FALSE)
  identity <- jobs[[1L]]$submission_id
  exhausted <- any(vapply(audit$controls, function(row) {
    identical(row$kind, "cursor") &&
      identical(row$record$submission_id, identity) &&
      identical(row$record$exhausted, TRUE)
  }, logical(1)))
  usage <- batch_usage_rows(audit)
  exhausted && nrow(usage) > 0L && !anyNA(usage$observation_id) &&
    all(is.na(usage$parent_receipt_sha256))
}
