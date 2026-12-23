batch_read_progress <- function(progress, clock = proc.time) {
  if (identical(progress, FALSE) || (is.null(progress) && !rubric_interactive())) return(NULL)
  last <- 0
  function(stage, completed = NULL, total = NULL) {
    now <- clock()[["elapsed"]]
    if (is.null(completed) || now - last >= 3) {
      detail <- if (!is.null(completed)) sprintf(" (%.0f/%.0f records)", completed, total)
      message(paste0("Batch | ", stage, detail, "."))
      last <<- now
    }
  }
}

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
  if (is.list(event) && !is.null(event$collection)) return(render_batch_collection_progress(event))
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

render_batch_collection_progress <- function(event) {
  counts <- event$collection
  labels <- c(waiting = "Checking provider jobs", acquiring = "Acquiring a result source",
              processing = "Validating and saving results", verifying = "Verifying saved results",
              publishing = "Publishing a verified result cut", finished = "Collection finished")
  endings <- c(partial = "Collection returned partial results", interrupted = "Collection interrupted",
               failed = "Collection failed", deadline_expired = "Collection wait deadline reached",
               approval_expired = "Collection approval expired")
  fields <- c("phase", "expected", "saved", "new", "failed", "jobs", "accepted", "ready",
              "source_bytes", "source_total", "rate", "eta_seconds")
  number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
  count <- function(x) number(x) && x == floor(x) && x <= .Machine$integer.max
  envelope <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "wait_seconds",
                "local", "collection")
  choice <- function(x, allowed) is.character(x) && length(x) == 1L && x %in% allowed
  if (anyDuplicated(names(event)) || !setequal(names(event), envelope) ||
      !identical(event$schema_version, 1L) || !identical(event$event, "batch_progress") ||
      !choice(event$mode, c("collect", "wait", "extended_wait")) ||
      !choice(event$stage, c("pending", "settled", names(endings))) ||
      !is.null(event$local) || !count(event$elapsed_seconds) || !is.list(counts) || anyDuplicated(names(counts)) ||
      !setequal(names(counts), fields) || !is.character(counts$phase) ||
      length(counts$phase) != 1L || !counts$phase %in% names(labels) ||
      !all(vapply(counts[c("expected", "saved", "new", "failed", "jobs", "accepted", "ready")],
                  count, logical(1L))) ||
      !all(vapply(counts[c("source_bytes", "source_total")],
                  function(x) is.null(x) || number(x), logical(1L))) ||
      !(is.null(counts$eta_seconds) || count(counts$eta_seconds)) ||
      !(is.null(counts$rate) || (number(counts$rate) && counts$rate > 0))) return()
  elapsed <- function(seconds) sprintf("%02d:%02d:%02d",
    seconds %/% 3600L, (seconds %/% 60L) %% 60L, seconds %% 60L)
  durable <- as.double(counts$saved) + counts$new
  label <- labels[[counts$phase]]
  if (event$stage %in% names(endings)) {
    label <- endings[[event$stage]]
  }
  parts <- c(label,
    sprintf("provider jobs settled %d/%d (%d accepted)", counts$ready, counts$jobs, counts$accepted),
    sprintf("%.0f/%d physical results saved (%.1f%%)", durable, counts$expected,
            if (counts$expected) min(100, 100 * durable / counts$expected) else 0),
    sprintf("%d already saved, %d this collection, %d saved outcomes unsuccessful", counts$saved,
            counts$new, counts$failed))
  if (!is.null(counts$source_bytes) && counts$phase %in% c("acquiring", "processing")) {
    downloaded <- sprintf("source %.2f MiB", counts$source_bytes / 1024^2)
    if (!is.null(counts$source_total)) {
      downloaded <- paste0(downloaded, sprintf("/%.2f MiB", counts$source_total / 1024^2))
    }
    parts <- c(parts, downloaded)
  }
  if (!is.null(counts$rate)) parts <- c(parts, sprintf("%.2f results/s recently", counts$rate))
  parts <- c(parts, paste(elapsed(event$elapsed_seconds), "elapsed"))
  if (!is.null(counts$eta_seconds) && counts$phase %in% c("acquiring", "processing") &&
      durable < counts$expected) parts <- c(parts, paste("about", elapsed(counts$eta_seconds), "remaining"))
  message(paste(c("Batch", parts), collapse = " | "))
}
