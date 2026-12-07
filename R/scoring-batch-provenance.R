#' Verify and read a saved provider Batch audit
#'
#' @param run The original OpenAI, Anthropic Messages or Gemini Developer native
#'   Batch handle, or the directory accepted by [read_scoring_run()]. The store
#'   and preparation receipt must be available.
#' @param bundle_id The exact `bundle_id` from a published OpenAI Batch v2,
#'   Anthropic Messages Batch v3 or Gemini Developer Batch v4 audit manifest.
#' @param backend Explicit path to the JudgmentLLM console installed from the
#'   `saved_batch_audit_backend` wheel in `compatibility.json`, or a result
#'   from [rubricllm_backend()] for that console. Check the wheel's SHA-256 at
#'   installation because the general wheel reports the same version.
#' @return The manifest, records and normalized results described in
#'   [read_rubric_audit()], with `verification = "verified"` and the backend
#'   control envelope in `provenance`.
#' @details The reviewed backend verifies the named cut in the original store
#'   offline. The cut must match the saved preparation and include any accepted
#'   job identities recorded in the supplied run receipt. The function reads
#'   the verified manifest and its JSONL companions, retaining unresolved
#'   members with null evidence and preserving the exact result rows at that
#'   cut, including unsuccessful results.
#'
#'   Verification requires the reviewed wheel identified in the compatibility
#'   record and a cut registered in the original store. OpenAI v2 cuts require
#'   snapshot attestation. For Anthropic v3, JudgmentLLM checks the cut against
#'   the run seal, the published artifacts, and the retained HTTP diagnostics.
#'   Use [read_rubric_audit()] to inspect detached bundles or older OpenAI v2
#'   bundles as `"not_verified"`.
#'   A failed verification raises an error. To publish the current cut, use
#'   the same console with `results provenance --run ID --store STORE --json`
#'   and use `data$manifest$bundle_id` from the JSON response to reopen it.
#' @export
scoring_batch_provenance <- function(run, bundle_id, backend) {
  original <- run
  run <- scoring_saved_handle(run)
  version <- switch(run$provider, openai = 2L, anthropic = 3L, gemini = 4L)
  if (run$mode != "batch_native" || is.null(version) || !batch_route(run)) {
    batch_unsupported(
      "Saved audit verification requires an OpenAI, Anthropic Messages or Gemini Developer native Batch run.",
      run
    )
  }
  if (is.null(run$run_id) || is.null(run$batch$accepted_jobs) ||
      (inherits(original, "rubricllm_run") &&
       !identical(original$batch$accepted_jobs, run$batch$accepted_jobs))) {
    stop(errorCondition("Saved audit verification requires the original Batch receipt and its job identities.",
                        class = "rubricllm_run_identity_error", run = run))
  }
  if (!result_sha256(bundle_id)) {
    stop("`bundle_id` must be the SHA-256 ID from the published audit manifest.", call. = FALSE)
  }
  audit_backend_required <- function() {
    batch_unsupported(paste0(
      "Set `backend` explicitly to the JudgmentLLM console from the `saved_batch_audit_backend` ",
      "wheel in `compatibility.json`. Its `results provenance --help` must list `--bundle-id`."
    ), run)
  }
  if (missing(backend) || is.null(backend)) audit_backend_required()
  backend <- scoring_run_backend(run, backend)
  help <- run_backend_process(
    backend$executable, c("results", "provenance", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "120"), timeout = 5
  )
  if (!identical(help$status, 0L) || !grepl("--bundle-id", help$stdout, fixed = TRUE)) {
    audit_backend_required()
  }
  response <- batch_call("provenance", run, backend, c("--bundle-id", bundle_id))
  if (response$status == "error") batch_command_error(response, run)
  invalid <- function() batch_protocol_error("results provenance", run, attr(response, "exit_status"))
  report <- response$data
  manifest <- report[["manifest"]]
  path <- file.path(dirname(run$batch$manifest), "batch", "audits", paste0(bundle_id, ".json"))
  if (!identical(response$run_id, run$run_id) ||
      !live_object(manifest) || !identical(manifest[["kind"]], "native_batch_audit") ||
      !identical(manifest[["schema_version"]], version) ||
      !identical(manifest[["run_id"]], run$run_id) ||
      !identical(manifest[["bundle_id"]], bundle_id) || !live_object(manifest[["cut"]]) ||
      !identical(manifest$cut[["source_manifest_sha256"]], run$batch$manifest_sha256) ||
      !identical(batch_path(report[["manifest_path"]]), path) ||
      !identical(batch_path(response$artifacts[["export"]]), path)) invalid()

  # Use the manifest from the successful named response. The local reader
  # checks the consumed bytes against those commitments.
  audit <- read_audit_bundle(manifest, path)
  jobs <- batch_audit_job_ids(audit$jobs, run, invalid)
  original_jobs <- run$batch$accepted_jobs
  positions <- match(vapply(original_jobs, `[[`, "", "submission_id"),
                     vapply(jobs, `[[`, "", "submission_id"))
  if (anyNA(positions) || !identical(original_jobs, jobs[positions]) ||
      !all(audit$results$provider %in% run$provider) ||
      !all(audit$results$endpoint %in% run$endpoint) ||
      !all(audit$results$mode %in% run$mode)) invalid()
  audit$verification <- "verified"
  audit$provenance <- response
  audit
}
