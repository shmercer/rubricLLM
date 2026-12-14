# V16 configured-credential execution is owned by the pinned backend. The
# original store contains its named create receipt and credential binding.
batch_gemini_route <- function(run) {
  identical(run$provider, "gemini") && identical(run$endpoint, "models.generate_content") &&
    credential_choice(run$model, c("gemini-3.5-flash-lite", "gemini-3.8-flash")) &&
    identical(run[["mode"]] %||% run[["execution"]][["mode"]], "batch_native")
}

check_gemini_batch_run <- function(run, backend) {
  check_named_batch_audit_backend(backend, 4L, run, "ordinary_gemini_batch_backend")
  if (!identical(batch_manifest_digest(run$batch$manifest, run), run$batch$manifest_sha256)) {
    batch_protocol_error("Batch manifest", run)
  }
  manifest <- tryCatch(jsonlite::read_json(run$batch$manifest), error = function(e) NULL)
  if (!batch_gemini_configured(run) || !identical(manifest$schema_version, 16L) ||
      !identical(manifest$batch_shard_count, 1L) ||
      !identical(manifest$batch_context$model, run$model)) {
    batch_unsupported("Gemini execution requires the original one-job V16 preparation.", run)
  }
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
  pin <- read_backend_pin("ordinary_gemini_batch_backend")
  !is.null(identity) && !is.null(pin) && backend_identity_matches(identity, pin)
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
