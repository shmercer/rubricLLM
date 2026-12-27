#' List saved scoring runs in a study directory
#'
#' Find the saved rubricLLM runs in a selected project or run directory.
#' JudgmentLLM verifies managed generative live runs, bound Decisions
#' preparations and published Batch evidence using non-writing checks.
#' Use a verified managed generative location with [scoring_status()] or
#' [retry_scoring_live()].
#' To reopen a verified run, choose its location and pass it to
#' [read_scoring_run()].
#'
#' @param path A project or original run directory. Omit to see local saved
#'   project runs and the default study folder.
#' @param backend `NULL` for ordinary [rubricllm_backend()] discovery, or the
#'   path or descriptor of a reviewed JudgmentLLM console.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @return A data frame with run location, verification, last verified
#'   status, model, execution mode, creation time, and planned and completed
#'   task counts. Times are in the format reported by JudgmentLLM. Counts
#'   refer to task execution. Use the scientific result views to count
#'   admitted scores. `interrupted` records a reported local interruption.
#'   A verified Batch audit can report unresolved job submissions and terminal
#'   job outcomes at that cut. A preparation proof alone leaves current
#'   execution status and completed task counts as `NA`.
#'   For projects that use private storage, `saved_original` is the local
#'   identifier, `authority_bytes` shows retained bytes, and `recovery_path`
#'   selects the original when its private record is available.
#'   Provide the former path to locate a missing project. Opening the
#'   recovery path does not start or resubmit work.
#' @details Discovery is local and requires no credentials. It does not
#'   resume, retry, collect, or start runs. A recognizable directory that
#'   cannot be verified has an explanation in `detail`. Its `location`
#'   describes where it was found. A local record alone cannot verify status
#'   or establish an original run identity. Legacy runs and Batch audits
#'   can remain visible without a verified executable storage identity.
#'   A Decisions receipt without a saved original seal remains visible for
#'   reconciliation. A verified preparation proof is required for continuation.
#'
#'   Discovery examines directories at most four levels below `path` and
#'   visits at most 2,048 directories and inspects up to 128 recognized
#'   locations. It skips directory links within the
#'   search tree and does not descend into recognized run stores. It
#'   considers up to 32 named audits per Batch run. If the project search
#'   reaches a bound, specify a narrower directory.
#'
#'   A moved or copied run can appear without a verified status. Reopen
#'   the original at its recorded location if available. To analyze results
#'   from a portable export after moving files, use [read_rubric_results()].
#' @export
list_scoring_runs <- function(path = scoring_study_root(), backend = NULL, progress = NULL) {
  projects <- scoring_project_rows(if (!missing(path)) path, backend)
  if (missing(path) && !dir.exists(path)) return(projects)
  report_progress <- scoring_work_progress(progress, "Saved scoring runs")
  root <- path.expand(scoring_value(path, "path", "path"))
  root <- tryCatch(normalizePath(root, winslash = "/", mustWork = TRUE),
                   error = function(e) NA_character_, warning = function(w) NA_character_)
  if ((is.na(root) || !dir.exists(root)) && nrow(projects)) return(projects)
  if (is.na(root) || !dir.exists(root) || identical(dirname(root), root)) {
    stop("Supply an existing project or run directory in `path`.", call. = FALSE)
  }
  locations <- saved_run_locations(root, report_progress)
  # A protected project record owns discovery even when an older unsealed
  # handle was deliberately retained in the public directory.
  protected <- projects$location[!is.na(projects$saved_original)]
  locations <- setdiff(locations, vapply(protected, batch_path, ""))
  if (!length(locations)) return(projects)

  runs <- lapply(locations, saved_run_locator, backend = backend)
  usable <- vapply(runs, inherits, logical(1), "rubricllm_run")
  if (any(usable)) {
    inspect <- vapply(runs[usable], saved_run_can_inspect, logical(1))
    selected <- if (any(inspect)) tryCatch(saved_run_backend(backend), error = identity)
    candidates <- runs[usable]
    runs[usable] <- lapply(seq_along(candidates), function(index) {
      if (!is.null(report_progress)) report_progress("Verifying saved references", index - 1L,
                                                     length(candidates))
      saved_run_status_row(candidates[[index]], backend = selected, root = root)
    })
  }
  result <- rbind(do.call(rbind, runs), projects)
  rows <- which(result$verification == "verified")
  duplicates <- rows[duplicated(result[rows, c("location", "run_id")])]
  result <- result[!seq_len(nrow(result)) %in% duplicates, , drop = FALSE]
  row.names(result) <- NULL
  if (!is.null(report_progress)) report_progress("Saved run scan complete")
  result
}

saved_run_locations <- function(root, progress = NULL) {
  max_depth <- 4L
  max_directories <- 2048L
  max_locations <- 128L
  locations <- character()
  visited <- 0L
  truncated <- FALSE
  visit <- function(directory, depth) {
    visited <<- visited + 1L
    if (!is.null(progress)) progress("Searching local run directories")
    if (file.access(directory, mode = 5L) != 0L) {
      locations <<- c(locations, directory)
      return(invisible(NULL))
    }
    handle <- file.path(directory, "run-handle.json")
    type <- fs::file_info(handle, follow = FALSE, fail = FALSE)$type
    if (!is.na(type)) {
      locations <<- c(locations, directory)
      return(invisible(NULL))
    }
    children <- tryCatch(
      fs::dir_ls(directory, all = TRUE, type = "directory"),
      error = function(e) NULL
    )
    if (is.null(children)) {
      locations <<- c(locations, directory)
      return(invisible(NULL))
    }
    for (child in children) {
      if (depth >= max_depth || visited >= max_directories || length(locations) >= max_locations) {
        truncated <<- TRUE
        break
      }
      # Do not follow a directory link, including a link swapped in after listing.
      if (isTRUE(fs::file_info(child, follow = FALSE, fail = FALSE)$type == "directory") &&
          identical(saved_run_real_path(child), as.character(child))) {
        visit(child, depth + 1L)
      }
    }
    invisible(NULL)
  }
  visit(root, 0L)
  if (truncated) {
    warning("Saved-run discovery reached its search limit. Choose a narrower directory.",
            call. = FALSE)
  }
  unique(locations)
}

saved_run_real_path <- function(path) {
  tryCatch(windows_retained_real_path(path),
           error = function(e) NA_character_, warning = function(w) NA_character_)
}

saved_run_row <- function(location = NA_character_, verification = "unverifiable",
                          detail = NA_character_) {
  data.frame(saved_original = NA_character_, recovery_path = NA_character_,
             authority_bytes = NA_real_,
    location = as.character(location), verification = verification, status = NA_character_,
    run_id = NA_character_, provider = NA_character_, model = NA_character_, mode = NA_character_,
    created_at = NA_character_, planned_tasks = NA_real_, completed_tasks = NA_real_,
    interrupted = NA, provider_outcome_unresolved = NA, detail = detail
  )
}

saved_run_locator <- function(location, backend = NULL) {
  if (!identical(saved_run_real_path(location), as.character(location)) ||
      file.access(location, mode = 5L) != 0L) {
    return(saved_run_row(location, "unreadable", "Could not read this directory."))
  }
  handle <- file.path(location, "run-handle.json")
  if (file.exists(handle) && file.access(handle, mode = 4L) != 0L) {
    return(saved_run_row(location, "unreadable", "Could not read the saved run record."))
  }
  tryCatch(
    read_scoring_run(location, backend),
    rubricllm_run_location_mismatch = function(e) {
      saved_run_row(location, "location_mismatch", conditionMessage(e))
    },
    rubricllm_run_format_unsupported = function(e) {
      saved_run_row(location, "incompatible", conditionMessage(e))
    },
    rubricllm_run_storage_error = function(e) {
      saved_run_row(location, "invalid_record", "The saved run record is missing or invalid.")
    }
  )
}

saved_run_backend <- function(backend) {
  if (is.list(backend) && result_string(backend[["executable"]])) backend <- backend$executable
  backend <- rubricllm_backend(backend)
  build <- setup_build_status(backend, details = TRUE)
  if (!identical(build$status, "verified")) {
    stop(errorCondition("Use a reviewed JudgmentLLM build to verify saved runs.",
                        class = "rubricllm_unsupported_backend_version"))
  }
  backend$roles <- build$roles
  backend
}

saved_run_managed_live <- function(run) {
  original_scoring_run(run) && !is.null(run$original_live$catalog) &&
    result_sha256(run$original_live$source_manifest_sha256)
}

saved_run_can_inspect <- function(run) {
  !is.null(run$run_id) &&
    (saved_run_managed_live(run) ||
     (grouped_decisions_handle(run) && result_sha256(run$source_manifest_sha256)) ||
     (identical(run$mode, "batch_native") && !is.null(run$batch)))
}

saved_run_status_row <- function(run, backend, root) {
  row <- saved_run_row(run$store)
  # These fields describe the local record until the backend verifies it.
  row$provider <- run$provider
  row$model <- run$model
  row$mode <- run$mode
  if (!identical(run$outcome, "unknown")) row$interrupted <- identical(run$outcome, "interrupted")
  if (unsealed_decisions_handle(run) ||
      (grouped_decisions_handle(run) && is.null(run$source_manifest_sha256))) {
    row$detail <- "The R receipt has no trusted original Decisions seal. Keep the store for reconciliation."
    return(row)
  }
  if (!saved_run_can_inspect(run)) {
    row$detail <- "The saved reference does not establish the original storage identity."
    return(row)
  }
  if (inherits(backend, "error")) {
    row$verification <- if (inherits(backend, "rubricllm_backend_not_found")) {
      "unverifiable"
    } else {
      "incompatible"
    }
    row$detail <- "Select the reviewed JudgmentLLM installation for this run."
    return(row)
  }
  if (!identical(backend$version, run$backend_version)) {
    row$verification <- "incompatible"
    row$detail <- "The saved run requires a different JudgmentLLM version."
    return(row)
  }
  managed <- any(managed_study_backend_roles %in% backend$roles)
  live <- saved_run_managed_live(run)
  if (!managed && (live || !study_batch_backend_role %in% backend$roles)) {
    row$detail <- "This installation has no reviewed non-writing discovery check for this reference."
    return(row)
  }
  scratch <- saved_run_real_path(tempdir())
  if (is.na(scratch) || identical(scratch, root) || fs::path_has_parent(scratch, root) ||
      !identical(saved_run_real_path(run$store), run$store)) {
    row$detail <- "Discovery verification requires a stable original path and scratch outside the project."
    return(row)
  }

  bound <- grouped_decisions_handle(run)
  evidence <- tryCatch({
    if (live) {
      original_scoring_target(run, backend)$status
    } else {
      if (managed) verify_managed_backend(backend)
      if (bound) grouped_decisions_preparation_seal(run, backend) else
        saved_run_batch_evidence(run, backend, scratch)
    }
  }, error = identity)
  if (inherits(evidence, "error")) {
    if (identical(evidence$category, "unsupported_capability")) {
      row$verification <- "incompatible"
      row$detail <- "This run requires verification support from the JudgmentLLM build and filesystem."
    } else if (live) {
      row$detail <- "JudgmentLLM could not verify the original managed generative run and preparation."
    } else if (bound && identical(evidence$category, "execution")) {
      row$detail <- paste("JudgmentLLM could not verify the original storage identity or saved data integrity.",
                          "Use the original location if available.")
    } else if (bound) {
      row$detail <- paste("JudgmentLLM could not verify the original storage identity or preparation.",
                          "Use the original location if available.")
    } else {
      row$detail <- "JudgmentLLM could not verify a published Batch audit against this saved store."
    }
    return(row)
  }
  if (live) {
    data <- evidence$data
    row$verification <- "verified"
    row$run_id <- run$run_id
    row$status <- evidence$run_status
    if (result_string(data$created_at)) row$created_at <- data$created_at
    if (result_count(data$planned_tasks)) row$planned_tasks <- as.double(data$planned_tasks)
    if (result_count(data$completed_tasks)) row$completed_tasks <- as.double(data$completed_tasks)
    if (result_count(data$unresolved_submissions)) {
      row$provider_outcome_unresolved <- data$unresolved_submissions > 0L ||
        isTRUE(data$gemini_cache_usage$unresolved_creates > 0L)
    }
  } else if (bound) {
    row$verification <- "verified"
    row$run_id <- run$run_id
    row$detail <- "Original Decisions preparation verified. Current status is unavailable in discovery."
  } else if (!is.null(evidence)) {
    row$planned_tasks <- as.double(evidence$planned_tasks)
    row$provider_outcome_unresolved <- evidence$unresolved
    row$detail <- sprintf(
      paste("Verified Batch audit (%s) records %d completed, %d failed and %d cancelled jobs.",
            "Executable store identity and current status are unverified."),
      evidence$scope, evidence$completed, evidence$failed, evidence$cancelled
    )
  } else {
    row$detail <- "No unambiguous published Batch audit was available for a non-writing check."
  }
  row
}

saved_run_batch_evidence <- function(run, backend, scratch) {
  if (!batch_study_waves(run)) return(NULL)
  bundle_id <- saved_run_batch_bundle(run)
  if (is.null(bundle_id)) return(NULL)
  # This public verifier reads the original registry without changing it
  # and can write its disposable schedule only outside the project.
  verify <- function(include_retries) {
    verified_rubric_batch_schedule(
      run, backend, bundle_id, settled = NULL, scratch = scratch,
      schema = batch_audit_schema(run), include_retries = include_retries, read_records = FALSE
    )
  }
  verified <- tryCatch(
    verify(FALSE),
    rubricllm_backend_command_error = function(e) {
      # A named cut from the same run can include follow-up jobs. Ask the
      # backend to verify that scope when it rejects the original scope.
      if (!identical(e$category, "validation")) stop(e)
      verify(TRUE)
    }
  )
  files <- verified$manifest$files
  names(files) <- vapply(files, `[[`, "", "name")
  directory <- dirname(run$batch$manifest)
  controls <- read_audit_records(files[["controls.jsonl"]], directory, max_bytes = 16L * 1024L^2)
  operations <- read_audit_records(files[["operations.jsonl"]], directory, max_bytes = 16L * 1024L^2)
  status <- batch_audit_status_records(controls)
  status <- status[!duplicated(vapply(status, function(row) row$record$submission_id, ""))]
  states <- vapply(status, function(row) row$record$state, "")
  unresolved <- any(vapply(operations, function(operation) {
    identical(operation$intent$kind, "create") &&
      (is.null(operation$receipt) || identical(operation$receipt$outcome, "unresolved"))
  }, logical(1)))
  scope <- if (identical(verified$cut_kind, "combined")) "including follow-up jobs" else "original jobs"
  list(scope = scope, planned_tasks = verified$planned_tasks, completed = sum(states == "completed"),
       failed = sum(states == "failed"), cancelled = sum(states == "cancelled"), unresolved = unresolved)
}

saved_run_batch_bundle <- function(run) {
  directory <- dirname(run$batch$manifest)
  batch_manifest_path(list(run_directory = directory, manifest = run$batch$manifest), run)
  audits <- dirname(batch_audit_manifest_path(run, "named"))
  if (!identical(saved_run_real_path(audits), audits)) return(NULL)
  files <- fs::dir_ls(audits, type = "file")
  files <- files[grepl("^[a-f0-9]{64}[.]json$", basename(files))]
  if (!length(files) || length(files) > 32L) return(NULL)
  # Compare the public cut positions. Directory timestamps cannot order
  # immutable cuts, especially after copying or restoring an archive.
  position <- function(path) {
    if (!identical(saved_run_real_path(path), as.character(path))) {
      stop("The saved Batch audit location changed during discovery.", call. = FALSE)
    }
    manifest <- result_json(rubric_decode_text(read_audit_manifest_bytes(path), "Audit"), "Audit")
    cut <- manifest$cut
    check_batch_audit_cut(cut)
    c(cut$event_high_water_mark, cut$fact_high_water_mark, cut$result_high_water_mark)
  }
  cut_positions <- vapply(files, position, numeric(3L))
  priority <- order(cut_positions[1L, ], cut_positions[2L, ], cut_positions[3L, ], decreasing = TRUE)
  best <- priority[[1L]]
  if (length(priority) > 1L &&
      identical(cut_positions[, best], cut_positions[, priority[[2L]]])) return(NULL)
  sub("[.]json$", "", basename(files[[best]]))
}
