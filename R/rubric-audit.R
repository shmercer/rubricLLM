#' Read a JudgmentLLM provenance bundle offline
#'
#' @param path Path to the manifest JSON file published by
#'   `judgmentllm results provenance --json` (the returned `manifest_path`).
#' @param run_dir Directory against which the manifest's artifact paths are
#'   relative. Defaults to the run directory above `batch/audits` or
#'   `decisions-provenance` in the original layout.
#' @param max_companion_bytes Maximum bytes per synthetic Decisions JSONL
#'   companion. Defaults to 16 MiB. Supply a larger whole number below
#'   `.Machine$integer.max` for a larger trusted archive and allow memory for
#'   both the file bytes and parsed records. In usage mode this limits the
#'   physical companion.
#' @param usage_only If `TRUE`, retain only the question fields needed by
#'   [scoring_usage()] in a synthetic Decisions v1 rubric bundle.
#' @return A list with the original parsed `manifest` and its JSONL companions.
#'   A Decisions bundle has `questions` and `physical` lists of records.
#'   A native Batch bundle has `jobs`, `members`, `operations` and `controls`
#'   lists of records and a normalized `results` data frame as in
#'   [read_rubric_results()]. Native Batch bundles carry
#'   `verification = "not_verified"`. Use [scoring_batch_provenance()] to
#'   verify a registered OpenAI Batch v2, Anthropic Messages Batch v3 or
#'   Gemini Developer Batch v4 cut in its original store.
#' @details Reads synthetic Decisions v1 (`mock/synthetic`), native Batch v1,
#'   OpenAI Batch v2, Anthropic Messages Batch v3 and Gemini Developer Batch v4
#'   manifests, including the Batch cut or Decisions snapshot totals.
#'   Each imported JSONL companion must match the SHA-256, byte length and
#'   row count stated in the supplied manifest. Keep the manifest and its
#'   referenced files together to reopen a snapshot in a fresh R session.
#'
#'   Use a stable local archive. The manifest must resolve to a regular file
#'   of at most 1 MiB. Synthetic Decisions companions must resolve to regular
#'   files inside the resolved run directory. The reader checks their declared
#'   and actual sizes before reading, and verifies the bytes it reads before
#'   parsing them in memory.
#'
#'   Synthetic Decisions usage stays in `physical`, once per submission ID, with the
#'   backend's `selected_usage`, evidence state and manifest totals intact.
#'   Use [scoring_usage()] for a request-level table of synthetic rubric usage.
#'   With `usage_only = TRUE`, the question companion can be up to 32 MiB,
#'   with each JSONL record limited to 64 KiB including its line ending.
#'   The reader uses a verified temporary copy of that companion and parses
#'   it in bounded chunks. The returned question records contain the
#'   run, submission, request and attempt IDs and the kind, trait and task IDs.
#'   This mode requires v1 question and physical provenance records and
#'   nonempty trait and task IDs.
#'   The returned manifest and physical records include all fields.
#'   Batch evidence stays in the member receipts, once per member attempt,
#'   including separate retries. Result, question, and member references are
#'   preserved in their original form. Unknown and unreported evidence remains
#'   `NULL`. The reader does not open retained prompts or provider responses.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
read_rubric_audit <- function(path, run_dir = NULL, max_companion_bytes = 16L * 1024L^2,
                             usage_only = FALSE, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Scoring audit")
  if (!result_count(max_companion_bytes) || max_companion_bytes >= .Machine$integer.max) {
    stop("`max_companion_bytes` must be a nonnegative whole number below .Machine$integer.max.",
         call. = FALSE)
  }
  if (!identical(usage_only, TRUE) && !identical(usage_only, FALSE)) {
    stop("`usage_only` must be TRUE or FALSE.", call. = FALSE)
  }
  path <- assessment_text(path, "path", 1L)
  bytes <- read_audit_manifest_bytes(path)
  manifest <- result_json(rubric_decode_text(bytes, "Audit"), "Audit manifest")
  read_audit_bundle(manifest, path, run_dir, max_companion_bytes, usage_only,
                    progress = report_progress)
}

read_audit_manifest_bytes <- function(path) {
  manifest_path <- audit_resolved_path(path, "Audit manifest")
  size <- audit_regular_file_size(manifest_path, "Audit manifest")
  if (size > scoring_handle_max_bytes) {
    stop("Audit manifest exceeds the 1 MiB size limit.", call. = FALSE)
  }
  bytes <- read_audit_bytes(manifest_path, size)
  if (length(bytes) != size) stop("Audit manifest size changed while reading.", call. = FALSE)
  bytes
}

read_audit_bundle <- function(manifest, path, run_dir = NULL, max_companion_bytes = NULL,
                             usage_only = FALSE, progress = NULL) {
  batch <- live_object(manifest) && identical(manifest[["kind"]], "native_batch_audit")
  version <- if (batch) manifest[["schema_version"]]
  named_batch <- batch && is.integer(version) && length(version) == 1L &&
    version %in% c(2L, 3L, 4L, 5L)
  if (!live_object(manifest) ||
      !(identical(manifest[["schema_version"]], 1L) || named_batch) ||
      !identical(manifest[["normalized_result_schema"]], 1L) ||
      !identical(manifest[["csv_encoding"]], "json_cells_v1") ||
      (!batch && !identical(manifest[["provenance_manifest_version"]], 1L))) {
    stop(paste("Expected a JudgmentLLM Decisions v1, native Batch v1, OpenAI Batch v2,",
               "Anthropic Messages Batch v3 or Gemini Developer Batch v4 audit manifest."),
         call. = FALSE)
  }
  run_id <- assessment_text(manifest[["run_id"]], "run_id", 1L, "id")
  if (batch) {
    if (usage_only) stop("`usage_only` requires a synthetic Decisions v1 rubric audit.", call. = FALSE)
    cut <- manifest[["cut"]]
    check_batch_audit_cut(cut)
    if (named_batch && (!result_sha256(manifest[["bundle_id"]]) ||
                        !result_sha256(cut[["source_manifest_sha256"]]))) {
      stop("Invalid Batch bundle ID or source manifest SHA-256.", call. = FALSE)
    }
  } else {
    check_decisions_audit_snapshot(manifest)
  }
  if (is.null(run_dir)) {
    parent <- dirname(dirname(path))
    run_dir <- if (batch) dirname(parent) else parent
  }
  run_dir <- assessment_text(run_dir, "run_dir", 1L)
  if (!batch) {
    run_dir <- audit_resolved_path(run_dir, "Audit run directory")
    if (!dir.exists(run_dir)) stop("Expected an audit run directory.", call. = FALSE)
  }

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
    stop("Audit manifest companion names do not match its schema.",
         call. = FALSE)
  }
  names(files) <- file_names
  bundle <- lapply(companions, function(name) {
    entry <- files[[paste0(name, ".jsonl")]]
    read_audit_records(entry, run_dir, if (batch) NULL else max_companion_bytes,
                       usage_only && name == "questions", progress = progress)
  })
  names(bundle) <- companions

  if (batch) {
    if (length(bundle$results) > cut[["result_high_water_mark"]]) {
      stop("Batch result row count exceeds the result high-water mark.", call. = FALSE)
    }
    if (!is.null(progress)) progress("Checking normalized rubric results")
    results <- rubric_result_frame(bundle$results)
    members <- lapply(bundle$members, `[[`, "preparation")
    check_audit_identities(members, "attempt_id", run_id)
    if (any(results$run_id != run_id)) {
      stop("Batch result run ID differs from its manifest.", call. = FALSE)
    }
    bundle$results <- results
    bundle$verification <- "not_verified"
  } else {
    if (usage_only && !all(vapply(bundle$physical, function(row) {
      identical(row[["schema_version"]], 1L) &&
        identical(row[["physical_provenance_version"]], 1L)
    }, logical(1)))) {
      stop("Expected v1 Decisions physical provenance records.", call. = FALSE)
    }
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
  verify_result_artifact(path, result_export_file(envelope), "Result export")
}

result_export_file <- function(envelope) {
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
  file
}

result_sha256 <- function(x) {
  result_string(x) && grepl("\\A[0-9a-f]{64}\\z", x, perl = TRUE)
}

verify_result_artifact <- function(path, artifact, label) {
  sha256 <- artifact[["sha256"]]
  byte_length <- artifact[["byte_length"]]
  path <- windows_retained_path(path)
  if (!result_sha256(sha256) || !result_count(byte_length) ||
      file.size(path) != byte_length ||
      digest::digest(path, algo = "sha256", file = TRUE) != sha256) {
    stop(label, " does not match its published byte length or SHA-256.", call. = FALSE)
  }
}

audit_resolved_path <- function(path, label) {
  tryCatch(if (identical(windows_retained_path(path), path)) fs::path_real(path) else
    windows_retained_real_path(path), error = function(e) {
    stop(label, " must resolve to an existing local path.", call. = FALSE)
  })
}

audit_regular_file_size <- function(path, label) {
  native <- windows_retained_path(path)
  size <- if (identical(native, path)) {
    info <- fs::file_info(path, fail = FALSE, follow = FALSE)
    if (isTRUE(info$type == "file")) info$size
  } else if (windows_retained_regular(native)) file.size(native)
  if (!result_count(size)) {
    stop(label, " must be a regular file.", call. = FALSE)
  }
  as.numeric(size)
}

read_audit_bytes <- function(path, size) {
  # One extra byte detects growth without increasing the allocation to the new size.
  readBin(windows_retained_path(path), "raw", n = size + 1)
}

read_audit_records <- function(entry, run_dir, max_bytes = NULL, project_questions = FALSE,
                               progress = NULL, stream = FALSE) {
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
  path <- file.path(run_dir, artifact[["relative_path"]])
  byte_length <- artifact[["byte_length"]]
  mismatch <- function() {
    stop(entry[["name"]], " does not match its published byte length or SHA-256.", call. = FALSE)
  }
  if (!result_count(byte_length)) mismatch()
  if (!is.null(progress)) {
    progress(sprintf("Reading and verifying %s (%.2f MiB)", entry[["name"]], byte_length / 1024^2))
  }
  if (stream && byte_length > 16L * 1024L^2) {
    resolved <- audit_resolved_path(path, entry[["name"]])
    if (!fs::path_has_parent(resolved, audit_resolved_path(run_dir, entry[["name"]])) ||
        audit_regular_file_size(resolved, entry[["name"]]) != byte_length) mismatch()
    return(read_streamed_audit_records(entry, resolved, mismatch, progress))
  }
  if (stream) max_bytes <- 16L * 1024L^2
  if (is.null(max_bytes)) {
    if (file.size(result_file(path)) != byte_length) mismatch()
    bytes <- readBin(windows_retained_path(path), "raw", n = byte_length)
  } else {
    label <- entry[["name"]]
    oversized <- function() {
      if (project_questions) {
        stop(label, " exceeds the 32 MiB usage projection limit.", call. = FALSE)
      }
      stop(label, " exceeds `max_companion_bytes`.", call. = FALSE)
    }
    if (project_questions) max_bytes <- 32L * 1024L^2
    if (byte_length > max_bytes) oversized()
    path <- audit_resolved_path(path, label)
    if (!fs::path_has_parent(path, audit_resolved_path(run_dir, label))) {
      stop(label, " must resolve inside the audit run directory.", call. = FALSE)
    }
    size <- audit_regular_file_size(path, label)
    if (size > max_bytes) oversized()
    if (size != byte_length) mismatch()
    if (project_questions) {
      return(read_audit_usage_questions(path, artifact, entry[["rows"]], mismatch))
    }
    bytes <- read_audit_bytes(path, size)
  }
  if (length(bytes) != byte_length ||
      digest::digest(bytes, algo = "sha256", serialize = FALSE) != artifact[["sha256"]]) mismatch()
  on_rows <- if (!is.null(progress)) function(done, total) {
    progress(paste("Parsing", entry[["name"]]), done, total)
  }
  records <- result_jsonl(rubric_decode_text(bytes, "Audit"), on_rows = on_rows)
  objects <- vapply(records, function(x) is.list(x) && !is.null(names(x)) &&
                      !anyDuplicated(names(x)), logical(1))
  if (length(records) != entry[["rows"]] || !all(objects)) {
    stop(entry[["name"]], " does not match its published record count or shape.", call. = FALSE)
  }
  records
}

read_streamed_audit_records <- function(entry, path, mismatch, progress) {
  directory <- tempfile("rubric-verified-cut-")
  if (!dir.create(directory, mode = "0700")) {
    stop("Cannot create temporary space for the verified Decisions cut.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE))
  snapshot <- file.path(directory, "cut.jsonl")
  artifact <- entry[["artifact"]]
  size <- artifact[["byte_length"]]
  on_bytes <- if (!is.null(progress)) function(written) {
    progress(paste("Copying", entry[["name"]]), written, size, unit = "bytes")
  }
  copy_audit_bytes(path, snapshot, size, 256L * 1024L, mismatch, progress = on_bytes)
  if (!is.null(progress)) progress(paste("Verifying", entry[["name"]]))
  if (!identical(digest::digest(snapshot, algo = "sha256", file = TRUE), artifact[["sha256"]])) {
    mismatch()
  }
  chunks <- list()
  original_scoring_scan(snapshot, entry[["rows"]], mismatch, function(lines, at) {
    batch <- lapply(lines, result_json, where = entry[["name"]])
    if (!all(vapply(batch, live_object, logical(1)))) mismatch()
    chunks[[length(chunks) + 1L]] <<- batch
    if (!is.null(progress)) progress(paste("Parsing", entry[["name"]]),
                                      at[[length(at)]], entry[["rows"]])
  })
  as.list(unlist(chunks, recursive = FALSE, use.names = FALSE))
}

read_audit_usage_questions <- function(path, artifact, rows, mismatch) {
  directory <- tempfile("rubric-audit-")
  if (!dir.create(directory, mode = "0700")) {
    stop("Cannot create a temporary directory for the Decisions question companion.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE))
  snapshot <- file.path(directory, "questions.jsonl")
  chunk_size <- 64L * 1024L
  # Verify a private copy so the decoder reads the same bytes even if the source changes.
  copy_audit_bytes(path, snapshot, artifact[["byte_length"]], chunk_size, mismatch)
  if (digest::digest(snapshot, algo = "sha256", file = TRUE) != artifact[["sha256"]]) mismatch()

  stream <- file(snapshot, "rb")
  on.exit(close(stream), add = TRUE, after = FALSE)
  chunks <- list()
  pending <- raw()
  offset <- 0L
  repeat {
    chunk <- readBin(stream, "raw", n = chunk_size)
    bytes <- c(pending, chunk)
    ends <- if (length(chunk)) which(bytes == as.raw(10L)) else length(bytes)
    end <- max(c(0L, ends))
    if (any(diff(c(0L, ends)) > chunk_size) || length(bytes) - end > chunk_size) {
      stop("A questions.jsonl record exceeds the 64 KiB usage projection limit.", call. = FALSE)
    }
    if (end > 0L) {
      decoded <- rubric_decode_text(bytes[seq_len(end)], "Audit", strip_bom = offset == 0L)
      projected <- result_jsonl(decoded, project_usage_question, offset)
      offset <- offset + length(projected)
      if (offset > rows) break
      chunks[[length(chunks) + 1L]] <- projected
    }
    if (!length(chunk)) break
    pending <- if (end > 0L) bytes[-seq_len(end)] else bytes
  }
  if (offset != rows) {
    stop("questions.jsonl does not match its published record count or shape.", call. = FALSE)
  }
  as.list(unlist(chunks, recursive = FALSE, use.names = FALSE))
}

copy_audit_bytes <- function(path, snapshot, size, chunk_size, mismatch, progress = NULL) {
  input <- file(windows_retained_path(path), "rb")
  on.exit(close(input))
  output <- file(snapshot, "wb")
  on.exit(close(output), add = TRUE)
  remaining <- size
  while (remaining > 0L) {
    n <- min(remaining, chunk_size)
    bytes <- readBin(input, "raw", n = n)
    if (length(bytes) != n) mismatch()
    writeBin(bytes, output)
    remaining <- remaining - n
    if (!is.null(progress)) progress(size - remaining)
  }
  if (length(readBin(input, "raw", n = 1L))) mismatch()
}

project_usage_question <- function(row) {
  if (!live_object(row)) {
    stop("questions.jsonl does not match its published record count or shape.", call. = FALSE)
  }
  if (!identical(row[["schema_version"]], 1L) ||
      !identical(row[["question_provenance_version"]], 1L)) {
    stop("Expected v1 Decisions question provenance records.", call. = FALSE)
  }
  identity <- row[["identity"]]
  fields <- c("run_id", "submission_id", "request_uid", "attempt_id")
  if (!live_object(identity) || !all(vapply(fields, function(field) {
    value <- identity[[field]]
    result_string(value) && nzchar(value)
  }, logical(1)))) {
    stop("Audit questions have missing or invalid submission identities.", call. = FALSE)
  }
  task_id <- decisions_usage_task(row)
  question <- row[["question"]]
  if (!nzchar(question[["trait_id"]]) || !nzchar(task_id)) {
    stop("Expected nonempty Decisions rubric trait and task IDs.", call. = FALSE)
  }
  list(identity = identity[fields], question = question[c("kind", "trait_id", "task_id")])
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
