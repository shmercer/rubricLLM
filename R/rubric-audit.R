#' Read a JudgmentLLM provenance bundle offline
#'
#' @param path Path to the manifest JSON file published by
#'   `judgmentllm results provenance --json` (the returned `manifest_path`).
#' @param run_dir Directory against which the manifest's artifact paths are
#'   relative. Defaults to the run directory above `batch/audits` or
#'   `decisions-provenance` in the original layout.
#' @return A list with the original parsed `manifest` and its JSONL companions.
#'   A Decisions bundle has `questions` and `physical` lists of records.
#'   A native Batch bundle has `jobs`, `members`, `operations` and `controls`
#'   lists of records and a normalized `results` data frame as in
#'   [read_rubric_results()].
#' @details Reads the version 1 Decisions and native Batch provenance manifests
#'   in the compatibility contract, including the Batch cut or Decisions
#'   snapshot totals. Each imported JSONL companion must match its published
#'   SHA-256, byte length and row count. Keep the manifest and its referenced
#'   files together to reopen a snapshot in a fresh R session.
#'
#'   Decisions usage stays in `physical`, once per submission ID, with the
#'   backend's `selected_usage`, evidence state and manifest totals intact.
#'   Batch evidence stays in the member receipts, once per member attempt,
#'   including separate retries. Result, question, and member references are
#'   preserved in their original form. Unknown and unreported evidence remains
#'   `NULL`. The reader does not open retained prompts or provider responses.
#' @export
read_rubric_audit <- function(path, run_dir = NULL) {
  path <- result_file(path)
  manifest <- result_json(rubric_read_text(path, "Audit"), "Audit manifest")
  batch <- is.list(manifest) && identical(manifest[["kind"]], "native_batch_audit")
  if (!is.list(manifest) || is.null(names(manifest)) || anyDuplicated(names(manifest)) ||
      !identical(manifest[["schema_version"]], 1L) ||
      !identical(manifest[["normalized_result_schema"]], 1L) ||
      !identical(manifest[["csv_encoding"]], "json_cells_v1") ||
      (!batch && !identical(manifest[["provenance_manifest_version"]], 1L))) {
    stop("Expected a version 1 JudgmentLLM Decisions or native Batch audit manifest.",
         call. = FALSE)
  }
  run_id <- assessment_text(manifest[["run_id"]], "run_id", 1L, "id")
  if (batch) {
    cut <- manifest[["cut"]]
    check_batch_audit_cut(cut)
  } else {
    check_decisions_audit_snapshot(manifest)
  }
  if (is.null(run_dir)) {
    parent <- dirname(dirname(path))
    run_dir <- if (batch) dirname(parent) else parent
  }
  run_dir <- assessment_text(run_dir, "run_dir", 1L)

  companions <- if (batch) c("jobs", "members", "operations", "controls", "results") else
    c("questions", "physical")
  files <- manifest[["files"]]
  expected <- c(paste0(companions, ".jsonl"), paste0(companions, ".csv"))
  if (batch) {
    expected <- c(expected, "results_r.csv")
  }
  if (!is.list(files) || !is.null(names(files)) ||
      !all(vapply(files, function(x) is.list(x) && !anyDuplicated(names(x)) &&
                    result_string(x[["name"]]), logical(1)))) {
    stop("Invalid audit file entries.", call. = FALSE)
  }
  file_names <- vapply(files, `[[`, character(1), "name")
  if (anyDuplicated(file_names) || !setequal(file_names, expected)) {
    stop("Audit manifest companion names do not match the version 1 schema.",
         call. = FALSE)
  }
  names(files) <- file_names
  bundle <- lapply(companions, function(name) {
    entry <- files[[paste0(name, ".jsonl")]]
    read_audit_records(entry, run_dir)
  })
  names(bundle) <- companions

  if (batch) {
    if (length(bundle$results) > cut[["result_high_water_mark"]]) {
      stop("Batch result row count exceeds the result high-water mark.", call. = FALSE)
    }
    results <- rubric_result_frame(bundle$results)
    members <- lapply(bundle$members, `[[`, "preparation")
    check_audit_identities(members, "attempt_id", run_id)
    if (any(results$run_id != run_id)) {
      stop("Batch result run ID differs from its manifest.", call. = FALSE)
    }
    bundle$results <- results
  } else {
    physical <- lapply(bundle$physical, `[[`, "identity")
    questions <- lapply(bundle$questions, `[[`, "identity")
    check_audit_identities(physical, "submission_id", run_id)
    check_audit_identities(questions, "submission_id", run_id, unique = FALSE)
  }
  c(list(manifest = manifest), bundle)
}

check_batch_audit_cut <- function(cut) {
  counts <- c("event_high_water_mark", "result_high_water_mark", "fact_high_water_mark",
              "operation_count", "member_receipt_count")
  if (!result_has_fields(cut, c("schema_version", "source_manifest_sha256", counts)) ||
      !identical(cut[["schema_version"]], 1L) || !result_string(cut[["source_manifest_sha256"]]) ||
      !all(vapply(cut[counts], result_count, logical(1)))) {
    stop("Invalid or missing Batch audit cut.", call. = FALSE)
  }
}

check_decisions_audit_snapshot <- function(manifest) {
  marks <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  if (!result_sha256(manifest[["source_manifest_sha256"]]) ||
      !all(vapply(manifest[marks], result_count, logical(1)))) {
    stop("Invalid or missing Decisions audit snapshot marks or source manifest SHA-256.",
         call. = FALSE)
  }

  totals <- manifest[["totals"]]
  counts <- c("logical_tasks", "physical_requests", "known_invocations",
              "invocation_unknown", "observed_responses")
  nullable_counts <- c("presentations", "input_tokens", "output_tokens")
  states <- c("unavailable", "unknown", "partial", "reported", "not_applicable")
  required <- c("detail_version", counts, nullable_counts, "cost", "usage_evidence",
                "cost_evidence")
  if (!is.list(totals) || anyDuplicated(names(totals)) ||
      !all(required %in% names(totals)) || !identical(totals[["detail_version"]], 1L) ||
      !all(vapply(totals[counts], result_count, logical(1))) ||
      !all(vapply(totals[nullable_counts], function(x) is.null(x) || result_count(x), logical(1))) ||
      !(is.null(totals[["cost"]]) || result_number(totals[["cost"]])) ||
      !all(vapply(totals[c("usage_evidence", "cost_evidence")], function(x) {
        result_string(x) && x %in% states
      }, logical(1)))) {
    stop("Invalid or missing Decisions audit totals.", call. = FALSE)
  }
}

check_result_export <- function(envelope, path) {
  if (!result_has_fields(envelope, c("schema_version", "command", "status", "run_id",
                                     "run_status", "artifacts", "data", "error")) ||
      !identical(envelope$schema_version, 1L) ||
      !identical(envelope$command, "results export") ||
      !identical(envelope$status, "ok") || !is.null(envelope$error)) {
    stop("Expected a successful version 1 JudgmentLLM results export envelope.",
         call. = FALSE)
  }
  assessment_text(envelope$run_id, "run_id", 1L, "id")
  data <- envelope$data
  if (!result_has_fields(data, c("export_id", "format", "view", "row_count",
                                 "result_high_water_mark", "incomplete_source", "files")) ||
      !result_string(data$export_id) || !result_string(data$format) ||
      !data$format %in% c("jsonl", "csv") || !result_string(data$view) ||
      !data$view %in% c("canonical", "r") || !result_count(data$row_count) ||
      !result_count(data$result_high_water_mark) ||
      !(identical(data$incomplete_source, TRUE) || identical(data$incomplete_source, FALSE)) ||
      !is.list(data$files) || !is.null(names(data$files)) || length(data$files) != 1L) {
    stop("Invalid metadata in the JudgmentLLM results export envelope.", call. = FALSE)
  }
  if (data$row_count > data$result_high_water_mark) {
    stop("Export row count exceeds the result high-water mark.", call. = FALSE)
  }
  file <- data$files[[1L]]
  if (!result_has_fields(file, c("path", "sha256", "byte_length")) ||
      !result_string(file$path)) {
    stop("Invalid file entry in the JudgmentLLM results export envelope.", call. = FALSE)
  }
  verify_result_artifact(path, file, "Result export")
}

result_sha256 <- function(x) {
  result_string(x) && grepl("\\A[0-9a-f]{64}\\z", x, perl = TRUE)
}

verify_result_artifact <- function(path, artifact, label) {
  sha256 <- artifact[["sha256"]]
  byte_length <- artifact[["byte_length"]]
  if (!result_sha256(sha256) || !result_count(byte_length) ||
      file.size(path) != byte_length ||
      digest::digest(path, algo = "sha256", file = TRUE) != sha256) {
    stop(label, " does not match its published byte length or SHA-256.", call. = FALSE)
  }
}

read_audit_records <- function(entry, run_dir) {
  artifact <- entry[["artifact"]]
  if (!identical(entry[["schema_version"]], 1L) || !result_count(entry[["rows"]]) ||
      !is.list(artifact) || anyDuplicated(names(artifact)) ||
      !identical(artifact[["schema_version"]], 1L) ||
      !identical(artifact[["media_type"]], "application/x-ndjson") ||
      !result_sha256(artifact[["sha256"]]) ||
      !identical(artifact[["relative_path"]],
                 paste0("objects/", substr(artifact[["sha256"]], 1L, 2L), "/",
                        artifact[["sha256"]]))) {
    stop("Invalid JSONL companion entry in the audit manifest.", call. = FALSE)
  }
  path <- result_file(file.path(run_dir, artifact[["relative_path"]]))
  verify_result_artifact(path, artifact, entry[["name"]])
  records <- result_jsonl(rubric_read_text(path, "Audit"))
  objects <- vapply(records, function(x) is.list(x) && !is.null(names(x)) &&
                      !anyDuplicated(names(x)), logical(1))
  if (length(records) != entry[["rows"]] || !all(objects)) {
    stop(entry[["name"]], " does not match its published record count or shape.", call. = FALSE)
  }
  records
}

check_audit_identities <- function(identities, field, run_id, unique = TRUE) {
  valid <- vapply(identities, function(x) {
    is.list(x) && !anyDuplicated(names(x)) &&
      identical(x[["run_id"]], run_id) && result_string(x[[field]]) && nzchar(x[[field]])
  }, logical(1))
  if (!all(valid) || (unique && anyDuplicated(vapply(identities, `[[`, character(1), field)))) {
    stop("Audit records have missing, conflicting or duplicate ", field, " identities.",
         call. = FALSE)
  }
}
