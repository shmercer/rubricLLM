ordinary_gemini_batch_roles <- c("ordinary_gemini_batch_backend",
                                 "ordinary_gemini_batch_legacy_backend")

# V16 configured-credential execution is owned by the pinned backend. The
# original store contains its named create receipt and credential binding.
batch_gemini_route <- function(run) {
  identical(run$provider, "gemini") && identical(run$endpoint, "models.generate_content") &&
    credential_choice(run$model, c("gemini-3.5-flash-lite", "gemini-3.8-flash")) &&
    identical(run[["mode"]] %||% run[["execution"]][["mode"]], "batch_native")
}

check_gemini_batch_run <- function(run, backend, submitting = FALSE) {
  path <- run$batch$manifest
  manifest <- read_gemini_sealed_json(path, run$batch$manifest_sha256, run)
  if (!batch_gemini_configured(run) || !identical(manifest[["schema_version"]], 16L) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["batch_shard_count"]], 1L) ||
      !live_object(manifest[["batch_context"]]) ||
      !identical(manifest[["batch_context"]][["model"]], run$model)) {
    batch_unsupported("Gemini execution requires the original one-job V16 preparation.", run)
  }
  roles <- ordinary_gemini_batch_roles
  if (submitting && gemini_sealed_study_controls(manifest, run)) {
    roles <- "ordinary_gemini_batch_backend"
  }
  check_named_batch_audit_backend(backend, 4L, run, roles)
}

# Use the frozen specification referenced by the verified manifest. In
# particular, the staged scoring.json can differ from the sealed output order.
gemini_sealed_study_controls <- function(manifest, run) {
  artifact <- manifest[["specification"]]
  if (!live_object(artifact) || !identical(artifact[["schema_version"]], 1L) ||
      !result_sha256(artifact[["sha256"]]) || !result_count(artifact[["byte_length"]])) {
    batch_protocol_error("Gemini Batch specification", run)
  }
  sha256 <- artifact[["sha256"]]
  relative <- paste0("objects/", substr(sha256, 1L, 2L), "/", sha256)
  if (!identical(artifact[["relative_path"]], relative)) {
    batch_protocol_error("Gemini Batch specification", run)
  }
  path <- file.path(dirname(run$batch$manifest), relative)
  spec <- read_gemini_sealed_json(path, sha256, run, artifact[["byte_length"]])
  prompt <- spec[["prompt"]]
  generation <- spec[["generation"]]
  order <- if (live_object(prompt)) prompt[["output_order"]]
  if (!credential_choice(order, c("together", "scores_first", "explanations_first")) ||
      (!is.null(generation) && !live_object(generation))) {
    batch_protocol_error("Gemini Batch specification", run)
  }
  order != "together" || !is.null(generation[["reasoning"]])
}

read_gemini_sealed_json <- function(path, sha256, run, byte_length = NULL) {
  invalid <- function() batch_protocol_error("Gemini Batch preparation", run)
  bytes <- tryCatch({
    if (!identical(normalizePath(path, winslash = "/", mustWork = TRUE), path)) invalid()
    size <- audit_regular_file_size(path, "Gemini Batch preparation")
    if (size >= .Machine$integer.max ||
        (!is.null(byte_length) && size != byte_length)) invalid()
    read_audit_bytes(path, size)
  }, error = function(e) invalid())
  if (length(bytes) != size ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), sha256)) invalid()
  value <- tryCatch(jsonlite::parse_json(rubric_decode_text(bytes, "Gemini Batch preparation")),
                    error = function(e) invalid())
  if (!live_object(value)) invalid()
  value
}

# A marker records which public preparation selected configured V16 execution.
# Earlier V16 audit fixtures did not have this R-owned marker or submit claim.
batch_gemini_marker <- function(run) file.path(run$store, ".gemini-configured-v16")
batch_gemini_configured <- function(run) {
  dir.exists(batch_gemini_marker(run)) || dir.exists(batch_submit_claim(run))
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
