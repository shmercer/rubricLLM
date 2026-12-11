batch_direct_responses <- function(run) {
  identical(run$mode, "batch_native") && identical(run$provider, "openai") &&
    identical(run$endpoint, "responses") &&
    credential_choice(run[["model"]], c("gpt-6-luna", "gpt-6.1-terra"))
}

# V13 has no rubric native-output marker. Select the R handoff from the
# staged RunSpec bound to the preparation. JudgmentLLM owns admission.
batch_openai_native_config <- function(run, config) {
  if (!batch_direct_responses(run)) return(FALSE)
  invalid <- function() batch_protocol_error("Batch configuration", run)
  manifest <- tryCatch(jsonlite::read_json(run$batch$manifest), error = function(e) invalid())
  if (!identical(manifest$schema_version, 13L)) return(FALSE)
  source <- Filter(function(x) identical(x$role, "configuration"), manifest$sources)
  info <- fs::file_info(config, follow = FALSE, fail = FALSE)
  if (length(source) != 1L || !identical(batch_path(source[[1L]]$original_location), config) ||
      !isTRUE(info$type == "file") || !isTRUE(info$size == source[[1L]]$byte_length)) invalid()
  bytes <- tryCatch(readBin(config, "raw", n = info$size), error = function(e) invalid())
  if (!identical(digest::digest(bytes, algo = "sha256", serialize = FALSE),
                 source[[1L]]$raw_sha256)) invalid()
  spec <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) invalid())
  identical(spec$prompt$structured_output, "native")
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
  operation <- create[[1L]]
  intent <- operation$intent
  job <- jobs[[1L]]
  if (!openai_create_receipt(operation$receipt) ||
      !identical(operation$receipt[names(receipt)], receipt) ||
      !identical(intent$instance_id, job$submission_id) ||
      !identical(intent$run_id, run$run_id) ||
      !identical(intent$shard_id, job$shard_id) ||
      !identical(intent$manifest_sha256, run$batch$manifest_sha256)) invalid()
}
