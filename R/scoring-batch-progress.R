# Consume LF-terminated records from the existing process reader. Keep at
# most 511 bytes between reads, and skip oversized lines through their LF.
batch_progress_reader <- function(render = render_batch_progress) {
  pending <- raw()
  discarding <- FALSE
  function(bytes) {
    start <- 1L
    for (end in c(which(bytes == as.raw(10L)), length(bytes) + 1L)) {
      size <- end - start
      if (!discarding && size > 0L) {
        discarding <<- length(pending) + size > 511L
        pending <<- if (discarding) raw() else c(pending, bytes[seq.int(start, end - 1L)])
      }
      if (end <= length(bytes)) {
        if (!discarding && length(pending)) render(pending)
        pending <<- raw()
        discarding <<- FALSE
      }
      start <- end + 1L
    }
    invisible(NULL)
  }
}

render_batch_retry_progress <- function(bytes, partitioned = FALSE) {
  event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  labels <- c(
    checking = "Checking the saved retry",
    accepted = if (partitioned) "Saved retry has an accepted receipt" else "Retry accepted",
    pending = if (partitioned) "Saved retry needs another step" else "Retry acceptance unresolved"
  )
  if (is.list(event) && identical(event[["schema_version"]], 1L) &&
      identical(event[["event"]], "progress") &&
      credential_choice(event[["category"]], names(labels))) {
    message(sprintf("Batch: %s.", labels[[event[["category"]]]]))
  }
}

render_batch_progress <- function(bytes) {
  # V1 emits ASCII and its only strings are fixed keys and enums. Reject
  # escapes as well, so decoded control bytes cannot alias a key or enum.
  if (any(bytes < as.raw(32L) | bytes > as.raw(126L) | bytes == as.raw(92L))) return()
  event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  fields <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "wait_seconds", "local")
  labels <- if (is.list(event) && identical(event$mode, "prepare")) {
    c(started = "Preparing locally", indexing_inputs = "Indexing assessment inputs",
      building_shards = "Partitioning requests", prepared = "Preparation sealed",
      interrupted = "Preparation interrupted", failed = "Preparation failed")
  } else c(started = "Collection started", pending = "Collection pending",
              heartbeat = "Still collecting", settled = "Collection settled",
              partial = "Collection returned partial results",
              deadline_expired = "Collection wait deadline reached",
              approval_expired = "Collection approval expired",
              interrupted = "Collection interrupted", failed = "Collection failed")
  counter <- function(x) is.integer(x) && result_count(x) && x <= .Machine$integer.max
  if (!result_has_fields(event, fields) || !identical(event$schema_version, 1L) ||
      !identical(event$event, "batch_progress") ||
      !credential_choice(event$mode, c("prepare", "collect", "wait", "extended_wait")) ||
      !credential_choice(event$stage, names(labels)) || !counter(event$elapsed_seconds) ||
      !(is.null(event$wait_seconds) ||
        (result_number(event$wait_seconds) && event$wait_seconds > 0 && event$wait_seconds <= 86400))) {
    return()
  }

  local <- event$local
  counts <- c(prepared_jobs = "prepared jobs", accepted_jobs = "accepted jobs",
              missing_members = "members without a local result")
  summary <- ""
  if (!is.null(local)) {
    if (!result_has_fields(local, names(counts)) ||
        !all(vapply(local, function(x) is.null(x) || counter(x), logical(1)))) return()
    available <- names(counts)[!vapply(local[names(counts)], is.null, logical(1))]
    if (length(available)) {
      fields <- sprintf("%s = %d", counts[available], unlist(local[available], use.names = FALSE))
      summary <- paste0(". Local counts (", paste(fields, collapse = ", "), ")")
    }
  }
  message(sprintf("Batch: %s (%d s)%s.", labels[[event$stage]], event$elapsed_seconds,
                  summary))
}
