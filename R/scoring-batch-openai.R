batch_direct_responses <- function(run) {
  identical(run$mode, "batch_native") && identical(run$provider, "openai") &&
    identical(run$endpoint, "responses") &&
    (batch_study_waves(run) || credential_choice(run[["model"]], c("gpt-6-luna", "gpt-6.1-terra")))
}

# V13 has no rubric native-output marker. Select the R handoff from the
# original configuration committed by preparation. JudgmentLLM owns admission.
batch_openai_native_config <- function(run, config) {
  if (!batch_direct_responses(run)) return(FALSE)
  invalid <- function() batch_protocol_error("Batch configuration", run)
  manifest <- tryCatch(jsonlite::read_json(run$batch$manifest), error = function(e) invalid())
  if (!identical(manifest$schema_version, 13L)) return(FALSE)
  source <- Filter(function(x) identical(x$role, "configuration"), manifest$sources)
  if (length(source) != 1L || !identical(batch_path(source[[1L]]$original_location), config)) invalid()
  source <- source[[1L]]
  sha256 <- source$raw_sha256
  if (!result_sha256(sha256)) invalid()
  read_original <- function(path) {
    info <- fs::file_info(path, follow = FALSE, fail = FALSE)
    if (!isTRUE(info$type == "file") || !isTRUE(info$size == source$byte_length)) return(NULL)
    bytes <- tryCatch(readBin(path, "raw", n = info$size), error = function(e) invalid())
    if (!identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), sha256)) return(NULL)
    tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) invalid())
  }
  spec <- read_original(config)
  if (!is.null(spec)) return(identical(spec$prompt$structured_output, "native"))

  # A full-capture snapshot can identify the historical route. Submit still
  # receives the staged config, so the backend checks its original binding.
  relative <- paste0("objects/", substr(sha256, 1L, 2L), "/", sha256)
  snapshot <- file.path(dirname(run$batch$manifest), relative)
  if (!identical(manifest$capture, "full") ||
      !identical(source$snapshot$relative_path, relative) ||
      !identical(normalizePath(snapshot, winslash = "/", mustWork = FALSE), snapshot)) invalid()
  original <- read_original(snapshot)
  if (is.null(original) || identical(original$prompt$structured_output, "native")) invalid()
  FALSE
}

batch_openai_claim <- function(run) file.path(batch_submit_claim(run), "openai-direct")

batch_ordinary_openai <- function(run) {
  batch_direct_responses(run) &&
    (!is.null(run$batch$create_receipt) || dir.exists(batch_openai_claim(run)))
}

openai_create_receipt <- function(receipt) {
  fields <- c("schema_version", "instance_id", "intent_sha256", "outcome", "remote_id", "fence")
  result_has_fields(receipt, fields) && identical(receipt$schema_version, 1L) &&
    identical(receipt$outcome, "accepted") && is.null(receipt$fence) &&
    result_sha256(receipt$instance_id) && result_sha256(receipt$intent_sha256) &&
    live_run_identity(receipt$remote_id, NULL) && !is.null(receipt$remote_id)
}

check_openai_audit_receipt <- function(run, jobs, operations, invalid) {
  receipt <- run$batch$create_receipt
  create <- Filter(function(x) identical(x$intent$kind, "create"), operations)
  if (length(jobs) != 1L || length(create) != 1L) invalid()
  check_openai_create_operation(run, jobs[[1L]], create[[1L]], receipt, invalid)
}

check_openai_create_operation <- function(run, job, operation, receipt, invalid) {
  intent <- operation$intent
  if (!openai_create_receipt(operation$receipt) ||
      !identical(operation$receipt[names(receipt)], receipt) ||
      !identical(operation$receipt$instance_id, job$submission_id) ||
      !identical(operation$receipt$remote_id, job$remote_id) ||
      !identical(intent$instance_id, job$submission_id) ||
      !identical(intent$run_id, run$run_id) ||
      !identical(intent$shard_id, job$shard_id) ||
      !identical(intent$manifest_sha256, run$batch$manifest_sha256)) invalid()
}
