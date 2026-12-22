#' Read a verified generative scoring snapshot
#'
#' @param run A saved original generative scoring handle or its directory.
#' @param backend An installed backend returned by [rubricllm_backend()], an
#'   executable path, or `NULL` for backend discovery.
#' @return The normalized rubric `results`, physical `usage` and verified
#'   `provenance` for one committed cut. Usage is per attempt, with unavailable
#'   token or billing fields left missing.
#' @details Reading the original store needs no provider credentials. Call
#'   this in a fresh R session with the saved handle or original directory.
#'   Use [export_scoring_results()] for portable normalized results.
#' @seealso [scoring_usage()], [scoring_status()]
#' @export
read_scoring_live_results <- function(run, backend = NULL) {
  target <- original_scoring_target(run, backend)
  run <- target$run
  expected_kind <- if (run$mode == "bulk_live") "generative_bulk_live" else "generative_live"
  directory <- batch_path(target$status$artifacts$run_directory)
  report <- original_scoring_query(target, c("results", "provenance"))
  manifest <- report$data$manifest
  if (!identical(report$run_id, run$run_id) || !identical(manifest$schema_version, 1L) ||
      !identical(manifest$normalized_result_schema, 1L) ||
      !identical(manifest$kind, expected_kind) || !identical(manifest$run_id, run$run_id) ||
      !identical(manifest$source_manifest_sha256, target$seal) ||
      !result_sha256(manifest$bundle_id) || !identical(manifest$bundle_id, report$data$bundle_id) ||
      !result_count(manifest$result_high_water_mark) ||
      !result_count(manifest$usage_high_water_mark) || !is.list(manifest$files) ||
      length(manifest$files) != 2L || !identical(manifest$files[[1L]]$name, "physical.jsonl") ||
      !identical(manifest$files[[2L]]$name, "physical.csv")) original_scoring_error(run)
  physical <- read_audit_records(manifest$files[[1L]], directory, max_bytes = 16L * 1024L^2)
  export <- original_scoring_query(target, c("results", "export"),
    c("--format", "jsonl", "--view", "canonical", "--high-water-mark", as.character(manifest$result_high_water_mark)))
  artifact <- result_export_file(export)
  source <- batch_path(artifact$path)
  if (!identical(export$run_id, run$run_id) || !live_store_matches(export$artifacts, run) ||
      !identical(export$data$result_high_water_mark, manifest$result_high_water_mark) ||
      !identical(export$data$view, "canonical") || !identical(export$data$format, "jsonl") ||
      !result_sha256(artifact$sha256) || !identical(source, batch_path(file.path(
        directory, "objects", substr(artifact$sha256, 1L, 2L), artifact$sha256
      ))) || !identical(saved_run_real_path(source), source)) {
    original_scoring_error(run)
  }
  results <- original_scoring_rows(source, artifact, export$data$row_count, physical, run, manifest)
  usage <- original_scoring_usage(physical, run, manifest)
  structure(list(results = results, usage = usage, provenance = manifest),
            class = "rubric_scoring_live_results")
}

original_scoring_rows <- function(path, artifact, count, physical, run, manifest) {
  fail <- function() original_scoring_error(run)
  size <- audit_regular_file_size(path, "Generative results")
  if (!identical(as.numeric(artifact$byte_length), size) || size > 16L * 1024L^2) fail()
  bytes <- read_audit_bytes(path, size)
  if (length(bytes) != size ||
      !identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), artifact$sha256)) fail()
  lines <- strsplit(rawToChar(bytes), "\n", fixed = TRUE)[[1L]]
  Encoding(lines) <- "UTF-8"
  links <- unlist(lapply(physical, function(row) {
    if (!is.list(row$members) || !length(row$members)) fail()
    lapply(Filter(function(member) !is.null(member$result_seq) || !is.null(member$result_sha256),
                  row$members), function(member) {
      if (!result_count(member$result_seq) || member$result_seq < 1L ||
          !result_sha256(member$result_sha256)) fail()
      c(member, row[c("attempt_id", "request_uid")])
    })
  }), recursive = FALSE)
  sequences <- vapply(links, `[[`, numeric(1L), "result_seq")
  if (length(lines) != count || length(links) != count || anyDuplicated(sequences) ||
      max(c(0, sequences)) != manifest$result_high_water_mark) fail()
  links <- links[order(sequences)]
  records <- lapply(seq_along(lines), function(i) {
    row <- result_json(lines[[i]], "Canonical rubric result")
    link <- links[[i]]
    scope <- c(run[c("run_id", "provider", "endpoint", "model", "mode")],
               list(manifest_sha256 = manifest$source_manifest_sha256),
               link[c("attempt_id", "request_uid", "task_id")])
    if (!live_object(row) || !all(vapply(names(scope), function(field) {
      identical(row[[field]], scope[[field]])
    }, logical(1L))) || !identical(original_scoring_result_sha(lines[[i]], row, fail),
                                    link$result_sha256)) fail()
    row
  })
  rubric_result_frame(records)
}

original_scoring_result_sha <- function(line, row, fail) {
  # Preserve JSON scalar spellings when sorting keys for the backend's
  # normalized-result digest. R may serialize the same number differently.
  pattern <- r'{ "(?:[^"\\]|\\.)*" | [^\x20\x09\x0A\x0D{}\[\]:,"]+ | [][{}:,] }'
  tokens <- regmatches(line, gregexpr(paste0("(?x)", pattern), line, perl = TRUE, useBytes = TRUE))[[1L]]
  Encoding(tokens) <- "UTF-8"
  cursor <- 0L
  canonical <- function(value) {
    cursor <<- cursor + 1L
    if (!is.list(value)) return(tokens[cursor])
    keys <- names(value)
    if (anyDuplicated(keys)) fail()
    entries <- vapply(seq_along(value), function(i) {
      if (i > 1L) cursor <<- cursor + 1L
      if (is.null(keys)) return(canonical(value[[i]]))
      key <- tokens[cursor + 1L]
      cursor <<- cursor + 2L
      paste0(key, ":", canonical(value[[i]]))
    }, "")
    cursor <<- cursor + 1L
    if (is.null(keys)) return(paste0("[", paste(entries, collapse = ","), "]"))
    paste0("{", paste(entries[order(keys, method = "radix")], collapse = ","), "}")
  }
  record <- canonical(row)
  if (cursor != length(tokens)) fail()
  digest::digest(charToRaw(paste0('[1,"normalized-result",', record, ']')),
                 algo = "sha256", serialize = FALSE)
}

original_scoring_usage <- function(physical, run, manifest) {
  usage_kind <- if (run$mode == "bulk_live") "managed_bulk_live" else "live"
  ids <- function(x, name) vapply(x, function(row) {
    id <- row[[name]]
    if (!result_string(id) || !nzchar(id)) original_scoring_error(run)
    id
  }, character(1L))
  attempt_id <- ids(physical, "attempt_id")
  request_uid <- ids(physical, "request_uid")
  if (anyDuplicated(attempt_id) || anyDuplicated(request_uid) ||
      !all(ids(physical, "run_id") == run$run_id)) {
    original_scoring_error(run)
  }
  for (i in seq_along(physical)) {
    row <- physical[[i]]
    if (!is.list(row$members) || !length(row$members)) original_scoring_error(run)
    if (!identical(row$attempt_number, 1L) || !is.null(row$authorization_id) ||
        anyDuplicated(ids(row$members, "task_id"))) original_scoring_error(run)
    selected <- row$selected_usage
    if (!is.null(selected) &&
        (!identical(selected$run_id, run$run_id) || !identical(selected$invocation_kind, usage_kind) ||
         !identical(selected$attempt_id, attempt_id[[i]]) ||
         !identical(selected$request_uid, request_uid[[i]]) ||
         !identical(selected$submission_id, row$submission_id) ||
         !identical(selected$observation_id, row$observation_id) ||
         !identical(selected$provider, run$provider) ||
         !identical(selected$endpoint, run$endpoint) ||
         !identical(selected$requested_model, run$model))) original_scoring_error(run)
  }
  selected <- lapply(physical, `[[`, "selected_usage")
  tokens <- stats::setNames(lapply(decisions_usage_counters, function(field) {
    vapply(selected, function(record) {
      value <- record[[field]]
      if (is.null(value)) return(NA_real_)
      if (!result_count(value)) original_scoring_error(run)
      value
    }, numeric(1L))
  }), decisions_usage_counters)
  data.frame(
    source_manifest_sha256 = rep(manifest$source_manifest_sha256, length(physical)),
    run_id = rep(run$run_id, length(physical)),
    bundle_id = rep(manifest$bundle_id, length(physical)), request_uid = request_uid,
    attempt_id = attempt_id, attempt_state = ids(physical, "attempt_state"),
    submission_certainty = vapply(physical, function(row) row$certainty %||% NA_character_, ""),
    task_ids = I(lapply(physical, function(row) ids(row$members, "task_id"))),
    as.data.frame(tokens),
    reported_cost_amount = vapply(selected, function(row) row$reported_cost$amount %||% NA_character_, ""),
    reported_cost_currency = vapply(selected, function(row) row$reported_cost$currency %||% NA_character_, ""),
    reported_cost_source = vapply(selected, function(row) row$reported_cost$source %||% NA_character_, "")
  )
}
