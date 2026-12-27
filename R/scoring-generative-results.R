#' Read a verified generative scoring snapshot
#'
#' @param run A saved original generative scoring handle or its directory.
#' @param backend An installed backend returned by [rubricllm_backend()], an
#'   executable path, or `NULL` for backend discovery.
#' @param on_chunk Optional function that receives each verified data frame of
#'   normalized results in canonical export order. The callback runs after the
#'   full cut has been checked. Omit it to return a complete results data frame.
#' @param chunk_size Maximum number of rows in a results chunk.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @param timeout Seconds to wait for each local backend provenance or export
#'   command. R-side verification and chunk delivery run after publication.
#' @return The normalized rubric `results`, physical `usage` and verified
#'   `provenance` for one committed cut. `results` is `NULL` with `on_chunk`.
#'   On a backend that verifies the original assessment schedule, `assessments`
#'   lists all response and trait slots in preparation order, including missing
#'   and unsuccessful assessments. `coverage` provides overall, by-essay and
#'   by-trait counts. Both fields are `NULL` with older backend cuts that lack
#'   the schedule. See [scoring_usage()] for physical usage fields.
#' @details Reading the original store needs no provider credentials. Call
#'   this in a fresh R session with the saved handle or original directory.
#'   The reader uses checked temporary files and bounds individual JSONL
#'   records to 16 MiB. There is no aggregate file-size limit. Both forms keep
#'   the compact links, assessment and usage tables in memory. Materializing
#'   `results` also requires memory for all normalized data and list-columns.
#'   The callback form uses temporary disk for normalized result chunks and
#'   retains only one results chunk at a time. Use [export_scoring_results()]
#'   for portable normalized results.
#' @examples
#' \dontrun{
#' cut <- read_scoring_live_results("my-saved-run")
#' cut$coverage$by_essay
#' saveRDS(list(coverage = cut$coverage, assessments = cut$assessments,
#'              usage = scoring_usage(cut), provenance = cut$provenance),
#'         "scoring-report.rds")
#' parts <- 0L
#' index <- read_scoring_live_results("my-saved-run", on_chunk = function(rows) {
#'   parts <<- parts + 1L
#'   saveRDS(rows, sprintf("scoring-results-%04d.rds", parts))
#' })
#' }
#' @seealso [scoring_usage()], [scoring_status()]
#' @param view Read the immutable original cut or cumulative verified results for a managed run.
#' @param bundle_id Optional exact bundle ID from a previously read managed live cut.
#' @export
read_scoring_live_results <- function(run, backend = NULL, on_chunk = NULL, chunk_size = 1024L,
                                      timeout = 3600, progress = NULL,
                                      view = c("cumulative", "original"), bundle_id = NULL) {
  view <- match.arg(view)
  if (!is.null(bundle_id) && !result_sha256(bundle_id)) {
    stop("Supply the immutable live bundle ID returned in provenance.", call. = FALSE)
  }
  report_progress <- scoring_work_progress(progress, "Scoring results")
  if (!is.null(on_chunk) && !is.function(on_chunk)) {
    stop("`on_chunk` must be a function or NULL.", call. = FALSE)
  }
  if (!result_count(chunk_size) || chunk_size < 1 || chunk_size > .Machine$integer.max) {
    stop("`chunk_size` must be a positive integer.", call. = FALSE)
  }
  live_timeout(timeout)
  if (!is.null(report_progress)) report_progress("Verifying the original reference")
  target <- original_scoring_target(run, backend)
  run <- target$run
  fail <- function() original_scoring_error(run)
  expected_kind <- if (run$mode == "bulk_live") "generative_bulk_live" else "generative_live"
  directory <- batch_path(target$status$artifacts$run_directory)
  if (!result_string(directory) || !identical(dirname(directory), file.path(scoring_live_store(run), "runs")) ||
      !result_sha256(basename(directory)) || !identical(saved_run_real_path(directory), directory)) fail()
  if (!is.null(report_progress)) report_progress("Opening physical usage and provenance")
  managed <- !is.null(run$original_live$catalog)
  report <- original_scoring_query(target, c("results", "provenance"),
                                   if (!is.null(bundle_id)) c("--bundle-id", bundle_id) else
                                     if (managed) c("--view", view) else character(),
                                   timeout = timeout,
                                   on_poll = report_progress)
  manifest <- report$data$manifest
  if (!live_object(manifest) || !is.list(manifest$files) ||
      !all(vapply(manifest$files, live_object, logical(1)))) fail()
  companions <- original_scoring_text(manifest$files, "name", fail, required = TRUE)
  has_schedule <- identical(companions, c("physical.jsonl", "physical.csv", "assessments.jsonl"))
  if ((!is.null(bundle_id) && (!managed || !identical(manifest$bundle_id, bundle_id))) ||
      (managed && is.null(bundle_id) && !identical(manifest$view, view)) ||
      !identical(report$run_id, run$run_id) || !identical(manifest$schema_version, 1L) ||
      !identical(manifest$normalized_result_schema, 1L) ||
      !identical(manifest$kind, expected_kind) || !identical(manifest$run_id, run$run_id) ||
      !identical(manifest$source_manifest_sha256, target$seal) ||
      !result_sha256(manifest$bundle_id) || !identical(manifest$bundle_id, report$data$bundle_id) ||
      !result_count(manifest$result_high_water_mark) ||
      !result_count(manifest$usage_high_water_mark) || !result_count(manifest$event_high_water_mark) ||
      !(has_schedule || identical(companions, c("physical.jsonl", "physical.csv")))) fail()
  work <- tempfile("rubric-live-cut-")
  if (!dir.create(work, mode = "0700")) {
    stop("Cannot create temporary space to verify the generative result cut.", call. = FALSE)
  }
  on.exit(unlink(work, recursive = TRUE))
  physical <- original_scoring_physical(manifest$files[[1L]], directory, work, run, manifest,
                                        progress = report_progress)
  schedule <- if (has_schedule) original_scoring_assessments(manifest$files[[3L]], directory,
    work, physical$links, fail, progress = report_progress)
  if (!is.null(report_progress)) report_progress("Opening normalized results")
  export <- original_scoring_query(target, c("results", "export"),
    c("--format", "jsonl", "--view", "canonical", "--high-water-mark",
      format(manifest$result_high_water_mark, scientific = FALSE, trim = TRUE)), timeout = timeout, on_poll = report_progress)
  artifact <- result_export_file(export)
  if (!identical(export$run_id, run$run_id) || !live_store_matches(export$artifacts, run) ||
      !identical(export$data$result_high_water_mark, manifest$result_high_water_mark) ||
      !identical(export$data$view, "canonical") || !identical(export$data$format, "jsonl") ||
      !result_count(export$data$row_count) || !result_string(artifact$path)) fail()
  path <- original_scoring_snapshot(artifact, directory, work, "results.jsonl", fail)
  cut <- original_scoring_rows(path, export$data$row_count, physical$links, run, manifest,
                               schedule, work, on_chunk, chunk_size, progress = report_progress)
  if (!is.null(report_progress)) report_progress("Verified results ready")
  structure(list(results = cut$results, usage = physical$usage, provenance = manifest,
                 assessments = cut$assessments, coverage = cut$coverage),
            class = "rubric_scoring_live_results")
}

original_scoring_companion <- function(entry, directory, work, fail) {
  artifact <- entry$artifact
  if (!identical(entry$schema_version %||% 1L, 1L) || !result_count(entry$rows) ||
      !live_object(artifact) || !identical(artifact$schema_version, 1L) ||
      !result_string(artifact$relative_path) ||
      !identical(artifact$media_type, "application/x-ndjson")) fail()
  original_scoring_snapshot(artifact, directory, work, entry$name, fail)
}

original_scoring_snapshot <- function(artifact, directory, work, name, fail) {
  if (!result_sha256(artifact$sha256) || !result_count(artifact$byte_length)) fail()
  object <- file.path("objects", substr(artifact$sha256, 1L, 2L), artifact$sha256)
  source <- batch_path(file.path(directory, object))
  if ((!is.null(artifact$path) && !identical(batch_path(artifact$path), source)) ||
      (!is.null(artifact$relative_path) && !identical(artifact$relative_path, object)) ||
      !identical(saved_run_real_path(source), source) ||
      audit_regular_file_size(source, name) != artifact$byte_length) fail()
  snapshot <- file.path(work, name)
  copy_audit_bytes(source, snapshot, artifact$byte_length, 256L * 1024L, fail)
  if (!identical(digest::digest(snapshot, algo = "sha256", file = TRUE), artifact$sha256)) fail()
  snapshot
}

original_scoring_scan <- function(path, count, fail, consume, chunk_size = 1024L,
                                  record_limit = 16L * 1024L^2) {
  # Raw blocks bound the working data independently of total artifact size.
  stream <- file(path, "rb")
  on.exit(close(stream))
  pending <- raw()
  offset <- 0
  repeat {
    chunk <- readBin(stream, "raw", n = 256L * 1024L)
    if (!length(chunk)) break
    if (any(chunk == as.raw(0))) fail()
    bytes <- c(pending, chunk)
    ends <- which(bytes == as.raw(10))
    end <- if (length(ends)) ends[[length(ends)]] else 0L
    if (length(bytes) - end > record_limit || any(diff(c(0L, ends)) - 1L > record_limit)) {
      stop("A generative JSONL record exceeds the 16 MiB per-record limit.", call. = FALSE)
    }
    if (offset + length(ends) > count) fail()
    if (end) {
      text <- rawToChar(bytes[seq_len(end)])
      Encoding(text) <- "UTF-8"
      if (!validUTF8(text)) fail()
      lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
      for (first in seq.int(1, length(lines), by = chunk_size)) {
        at <- seq.int(first, min(length(lines), first + chunk_size - 1))
        consume(lines[at], offset + at)
      }
      offset <- offset + length(lines)
    }
    pending <- if (end) bytes[-seq_len(end)] else bytes
  }
  if (length(pending) || offset != count) fail()
}

original_scoring_physical <- function(entry, directory, work, run, manifest, progress = NULL) {
  fail <- function() original_scoring_error(run)
  path <- original_scoring_companion(entry, directory, work, fail)
  usage_chunks <- list()
  link_chunks <- list()
  original_scoring_scan(path, entry$rows, fail, function(lines, at) {
    rows <- lapply(lines, result_json, where = "Generative physical provenance")
    usage <- original_scoring_usage(rows, run, manifest)
    members <- unlist(lapply(rows, `[[`, "members"), recursive = FALSE, use.names = FALSE)
    sequence <- vapply(members, function(member) {
      if (is.null(member$result_seq) && is.null(member$result_sha256)) return(NA_real_)
      if (!result_count(member$result_seq) || member$result_seq < 1L ||
          !result_sha256(member$result_sha256)) fail()
      member$result_seq
    }, numeric(1))
    links <- data.frame(
      task_id = unlist(usage$task_ids, use.names = FALSE),
      attempt_id = rep(usage$attempt_id, usage$n_score_slots),
      attempt_number = rep(usage$attempt_number, usage$n_score_slots),
      request_uid = rep(usage$request_uid, usage$n_score_slots),
      result_seq = sequence,
      result_sha256 = vapply(members, function(member) member$result_sha256 %||% NA_character_, "")
    )
    usage_chunks[[length(usage_chunks) + 1L]] <<- usage
    link_chunks[[length(link_chunks) + 1L]] <<- links
    if (!is.null(progress)) progress("Verifying physical usage", at[[length(at)]], entry$rows)
  })
  usage <- if (length(usage_chunks)) do.call(rbind, usage_chunks) else
    original_scoring_usage(list(), run, manifest)
  links <- if (length(link_chunks)) do.call(rbind, link_chunks) else data.frame(
    task_id = character(), attempt_id = character(), attempt_number = integer(), request_uid = character(),
    result_seq = numeric(), result_sha256 = character()
  )
  if (anyDuplicated(usage$attempt_id) ||
      anyDuplicated(usage[c("request_uid", "attempt_number")]) ||
      anyDuplicated(stats::na.omit(usage$submission_id)) ||
      anyDuplicated(stats::na.omit(usage$observation_id)) ||
      anyDuplicated(links[c("task_id", "attempt_number")])) fail()
  list(usage = usage, links = links)
}

original_scoring_assessments <- function(entry, directory, work, links, fail, progress = NULL) {
  path <- original_scoring_companion(entry, directory, work, fail)
  original <- links[links$attempt_number == 1L, , drop = FALSE]
  if (entry$rows != nrow(original)) fail()
  fields <- c("item_id", "trait_id", "task_id", "request_uid")
  chunks <- list()
  original_scoring_scan(path, entry$rows, fail, function(lines, at) {
    rows <- lapply(lines, result_json, where = "Generative planned assessment")
    if (!all(vapply(rows, function(row) {
      result_has_fields(row, c("schema_version", fields)) && identical(row$schema_version, 1L)
    }, logical(1)))) fail()
    chunks[[length(chunks) + 1L]] <<- as.data.frame(stats::setNames(lapply(fields, function(field) {
      original_scoring_text(rows, field, fail, required = TRUE)
    }), fields))
    if (!is.null(progress)) progress("Verifying the assessment schedule", at[[length(at)]], entry$rows)
  })
  plan <- if (length(chunks)) do.call(rbind, chunks) else as.data.frame(
    stats::setNames(rep(list(character()), length(fields)), fields)
  )
  if (anyDuplicated(plan[c("item_id", "trait_id")]) ||
      !identical(plan$task_id, original$task_id) ||
      !identical(plan$request_uid, original$request_uid)) fail()
  additional <- links[links$attempt_number == 2L, , drop = FALSE]
  if (nrow(additional)) {
    selected <- original[original$request_uid %in% additional$request_uid, , drop = FALSE]
    if (!identical(additional$task_id, selected$task_id) ||
        !identical(additional$request_uid, selected$request_uid)) fail()
  }
  plan$attempt_id <- original$attempt_id
  plan$result_seq <- original$result_seq
  plan
}

original_scoring_rows <- function(path, count, links, run, manifest, plan, work, on_chunk,
                                  chunk_size, progress = NULL) {
  fail <- function() original_scoring_error(run)
  selected <- which(!is.na(links$result_seq))
  sequences <- links$result_seq[selected]
  if (length(selected) != count || anyDuplicated(sequences) ||
      max(c(0, sequences)) != manifest$result_high_water_mark) fail()
  selected <- selected[order(sequences)]
  planned <- if (is.null(plan)) NULL else match(links$task_id, plan$task_id)
  if (!is.null(plan) && (anyNA(planned) ||
      any(links$request_uid != plan$request_uid[planned]))) fail()
  scope <- c(run[c("run_id", "provider", "endpoint", "model", "mode")],
             list(manifest_sha256 = manifest$source_manifest_sha256))
  chunks <- list()
  outcomes <- list()
  original_scoring_scan(path, count, fail, function(lines, at) {
    members <- selected[at]
    records <- lapply(seq_along(lines), function(i) {
      row <- result_json(lines[[i]], "Canonical rubric result")
      index <- members[[i]]
      if (!live_object(row) || !all(vapply(names(scope), function(field) {
        identical(row[[field]], scope[[field]])
      }, logical(1))) || !identical(row$attempt_id, links$attempt_id[[index]]) ||
          !identical(row$request_uid, links$request_uid[[index]]) ||
          !identical(row$task_id, links$task_id[[index]]) ||
          (!is.null(plan) && (!identical(row$item_id, plan$item_id[[planned[[index]]]]) ||
                              !identical(row$trait_id, plan$trait_id[[planned[[index]]]]))) ||
          !identical(original_scoring_result_sha(lines[[i]], row, fail),
                     links$result_sha256[[index]])) fail()
      row
    })
    results <- rubric_result_frame(records)
    if (!is.null(progress)) progress("Verifying scientific results", at[[length(at)]], count)
    if (!is.null(plan)) {
      outcomes[[length(outcomes) + 1L]] <<- results[c("status", "primary_score")]
    }
    if (is.null(on_chunk)) {
      chunks[[length(chunks) + 1L]] <<- results
    } else {
      destination <- file.path(work, paste0("results-", length(chunks) + 1L, ".rds"))
      saveRDS(results, destination, compress = FALSE)
      chunks[[length(chunks) + 1L]] <<- destination
    }
  }, chunk_size)
  coverage <- NULL
  if (!is.null(plan)) {
    plan$status <- rep(NA_character_, nrow(plan))
    plan$primary_score <- rep(NA_real_, nrow(plan))
    if (length(outcomes)) {
      outcome <- do.call(rbind, outcomes)
      targets <- planned[selected]
      successes <- outcome$status == "complete"
      if (anyDuplicated(targets[successes])) fail()
      ranked <- order(targets, !successes, -links$result_seq[selected])
      used <- ranked[!duplicated(targets[ranked])]
      plan$status[targets[used]] <- outcome$status[used]
      plan$primary_score[targets[used]] <- outcome$primary_score[used]
      plan$attempt_id[targets[used]] <- links$attempt_id[selected[used]]
      plan$result_seq[targets[used]] <- links$result_seq[selected[used]]
    }
    plan$score_admitted <- !is.na(plan$status) & plan$status == "complete"
    coverage <- original_scoring_coverage(plan)
  }
  results <- NULL
  if (is.null(on_chunk)) {
    results <- if (length(chunks)) do.call(rbind, chunks) else rubric_result_frame(list())
  } else {
    for (destination in chunks) on_chunk(readRDS(destination))
  }
  list(results = results, assessments = plan, coverage = coverage)
}

original_scoring_coverage <- function(plan) {
  summary <- cbind(planned = rep(1L, nrow(plan)), admitted = as.integer(plan$score_admitted),
                   unsuccessful = as.integer(!is.na(plan$status) & !plan$score_admitted),
                   missing = as.integer(is.na(plan$status)))
  counts <- function(field) {
    group <- plan[[field]]
    values <- rowsum(summary, group, reorder = FALSE)
    data.frame(stats::setNames(list(unique(group)), field), values, row.names = NULL)
  }
  list(overall = as.data.frame(as.list(colSums(summary))),
       by_essay = counts("item_id"), by_trait = counts("trait_id"))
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

original_scoring_text <- function(rows, field, fail, required = FALSE) {
  vapply(rows, function(row) {
    value <- row[[field]]
    if (is.null(value) && !required) return(NA_character_)
    if (!result_string(value) || !nzchar(value)) fail()
    value
  }, "")
}

original_scoring_usage <- function(physical, run, manifest) {
  fail <- function() original_scoring_error(run)
  usage_kind <- if (run$mode == "bulk_live") "managed_bulk_live" else "live"
  ids <- function(x, name) original_scoring_text(x, name, fail, required = TRUE)
  if (!all(vapply(physical, live_object, logical(1)))) fail()
  attempt_id <- ids(physical, "attempt_id")
  request_uid <- ids(physical, "request_uid")
  if (!all(ids(physical, "run_id") == run$run_id)) fail()
  task_ids <- vector("list", length(physical))
  for (i in seq_along(physical)) {
    row <- physical[[i]]
    if (!is.list(row$members) || !length(row$members) ||
        !all(vapply(row$members, live_object, logical(1)))) fail()
    task_ids[[i]] <- ids(row$members, "task_id")
    if ((!identical(row$attempt_number, 1L) ||
         !is.null(row$authorization_id)) &&
        (!identical(manifest$view, "cumulative") ||
         !identical(row$attempt_number, 2L) ||
         !result_string(row$authorization_id))) fail()
    if (anyDuplicated(task_ids[[i]]) || !result_sha256(row$payload_sha256)) fail()
    selected <- row$selected_usage
    if (!is.null(selected) &&
        (!live_object(selected) || !identical(selected$run_id, run$run_id) ||
         !identical(selected$invocation_kind, usage_kind) ||
         !identical(selected$attempt_id, attempt_id[[i]]) ||
         !identical(selected$request_uid, request_uid[[i]]) ||
         !identical(selected$submission_id, row$submission_id) ||
         !identical(selected$observation_id, row$observation_id) ||
         !identical(selected$provider, run$provider) ||
         !identical(selected$endpoint, run$endpoint) ||
         !identical(selected$requested_model, run$model))) fail()
  }
  selected <- lapply(physical, `[[`, "selected_usage")
  field <- function(rows, name) original_scoring_text(rows, name, fail)
  counter <- function(rows, name) vapply(rows, function(record) {
    value <- record[[name]]
    if (is.null(value)) return(NA_real_)
    if (!result_count(value)) fail()
    value
  }, numeric(1))
  tokens <- stats::setNames(lapply(decisions_usage_counters, function(field) {
    counter(selected, field)
  }), decisions_usage_counters)
  reported <- lapply(selected, `[[`, "reported_cost")
  estimated <- lapply(selected, `[[`, "estimated_cost")
  submission_id <- field(physical, "submission_id")
  observation_id <- field(physical, "observation_id")
  certainty <- field(physical, "certainty")
  state <- field(physical, "submission_state")
  if (!identical(is.na(state), is.na(submission_id)) ||
      !identical(is.na(certainty), is.na(submission_id)) ||
      any(is.na(submission_id) & !is.na(observation_id))) fail()
  data.frame(
    store = rep(run$store, length(physical)),
    source_manifest_sha256 = rep(manifest$source_manifest_sha256, length(physical)),
    run_id = rep(run$run_id, length(physical)),
    bundle_id = rep(manifest$bundle_id, length(physical)), request_uid = request_uid,
    attempt_id = attempt_id, attempt_number = vapply(physical, `[[`, 1L, "attempt_number"),
    submission_id = submission_id, observation_id = observation_id,
    attempt_state = ids(physical, "attempt_state"), submission_state = state,
    submission_certainty = certainty, task_ids = I(task_ids), n_score_slots = lengths(task_ids),
    provider = rep(run$provider, length(physical)), endpoint = rep(run$endpoint, length(physical)),
    requested_model = rep(run$model, length(physical)), reported_model = field(selected, "reported_model"),
    invocation_kind = field(selected, "invocation_kind"), observation_kind = field(selected, "observation_kind"),
    usage_source = field(selected, "usage_source"), usage_semantics_version = counter(selected, "semantics_version"),
    as.data.frame(tokens),
    reported_cost_amount = field(reported, "amount"), reported_cost_currency = field(reported, "currency"),
    reported_cost_source = field(reported, "source"), estimated_cost_amount = field(estimated, "amount"),
    estimated_cost_currency = field(estimated, "currency"), estimated_cost_source = field(estimated, "source"),
    estimated_cost_pricing_date = field(estimated, "pricing_date"),
    estimated_cost_pricing_source = field(estimated, "pricing_source")
  )
}
