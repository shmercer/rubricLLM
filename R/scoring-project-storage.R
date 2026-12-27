scoring_project_command <- function(backend, command, run_dir, extra = character(), deadline = NULL) {
  args <- c("runs", command, "--store", run_dir, "--run", "rubric", extra, "--json")
  process <- run_backend_process(backend$executable, args, timeout = 30, deadline = deadline)
  response <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  if (!identical(response$schema_version, 1L) ||
      !identical(response$command, paste("runs", command))) {
    stop("The backend returned no compatible project storage response.", call. = FALSE)
  }
  if (!identical(process$status, 0L) || !identical(response$status, "ok")) {
    code <- response$data$project_storage$code
    hints <- c(
      project_authority_unavailable = "The private run storage is unavailable. Reopen the saved original when its storage is available.",
      project_reference_missing = "The project reference is missing. Open the saved original or repeat the same preparation to restore it.",
      project_binding_conflict = "This location conflicts with a saved run. Open the original to verify its reference.",
      project_publication_failed = "The local run is saved. Reopen it to finish writing the project reference.",
      project_preparation_incomplete = "The original preparation has no verified seal. Check the saved run before preparing again."
    )
    message <- if (result_string(code) && code %in% names(hints)) unname(hints[[code]]) else
      response$error$message %||% "Project storage could not be verified. Check access to the location and the saved run."
    stop(errorCondition(message, class = "rubricllm_project_storage_error", code = code))
  }
  response$data
}

scoring_project_location <- function(run_dir, backend = NULL, prepare = FALSE, deadline = NULL) {
  run_dir <- path.expand(run_dir)
  # An existing authority-bearing legacy run stays on its original reader.
  legacy <- file.path(run_dir, c("authority.sqlite3", "registry.sqlite3", "authority/authority.sqlite3"))
  if (any(file.exists(legacy) & !dir.exists(legacy)) &&
      !dir.exists(file.path(run_dir, ".judgmentllm-project-v1"))) return(NULL)
  selected <- if (is.list(backend)) backend$executable else backend
  selected <- if (prepare || !is.null(selected) || dir.exists(file.path(run_dir, ".judgmentllm-project-v1"))) {
    discover_scoring_backend(selected, managed = TRUE, deadline = deadline)
  } else tryCatch(discover_scoring_backend(selected, managed = TRUE, deadline = deadline),
                  error = function(e) NULL)
  if (is.null(selected) ||
      !scoring_progress_capability(selected, "private-project-storage-v1", deadline)) {
    if (dir.exists(file.path(run_dir, ".judgmentllm-project-v1"))) {
      stop("Select a JudgmentLLM backend that supports this project reference.", call. = FALSE)
    }
    return(NULL)
  }
  registry <- selected
  if (prepare) {
    registry <- scoring_project_writer(selected, deadline)
    location <- scoring_project_command(registry, "project-reserve", run_dir, deadline = deadline)
  } else {
    location <- scoring_project_command(selected, "project-find", run_dir, deadline = deadline)$location
  }
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) || !result_string(location$workspace) ||
      !result_string(location$project)) {
    stop("The saved project run location could not be verified.", call. = FALSE)
  }
  list(location = location, backend = selected, registry = registry)
}

scoring_project_writer <- function(producer, deadline) {
  pin <- read_backend_pin(current_managed_backend_role)
  if (backend_identity_matches(producer$managed, pin)) return(producer)
  check <- function(path) {
    backend <- verified_backend_console(path, FALSE, deadline)
    backend$managed <- verify_managed_backend(backend, pin, deadline)
    backend
  }
  configured <- tryCatch(find_backend_executable(NULL), rubricllm_backend_not_found = function(e) NULL)
  if (!is.null(configured) && !identical(configured, producer$executable)) {
    available <- tryCatch(check(configured), error = function(e) NULL)
    if (!is.null(available)) return(available)
  }
  available <- tryCatch(find_compatible_backend(check, deadline = deadline), error = function(e) NULL)
  scoring_remaining_time(deadline)
  if (is.null(available)) {
    stop(errorCondition("Select a current JudgmentLLM installation to prepare or publish this project run.",
      class = "rubricllm_project_storage_error", code = "project_authority_unavailable"))
  }
  available
}

scoring_publish_project <- function(project, run, deadline = NULL) {
  if (is.null(project)) return(run)
  catalog <- scoring_live_store(run)
  scoring_project_command(project$registry, "project-publish", project$location$project,
    c("--catalog", catalog, "--original-run", run$run_id), deadline)
  attr(run, "project_location") <- project$location$project
  run
}

scoring_snapshot_project_sources <- function(wire, workspace, retain = TRUE) {
  directory <- paste0(workspace, ".inputs")
  dir.create(directory, mode = "0700", showWarnings = FALSE)
  copy_source <- function(path) {
    if (!result_string(path)) return(path)
    draft <- tempfile(".source-", tmpdir = directory)
    on.exit(unlink(draft), add = TRUE)
    if (!file.copy(path, draft) ||
        !identical(digest::digest(path, file = TRUE, algo = "sha256"),
                   digest::digest(draft, file = TRUE, algo = "sha256"))) {
      stop("An authored input changed or could not be read during preparation.", call. = FALSE)
    }
    hash <- digest::digest(draft, file = TRUE, algo = "sha256")
    target <- file.path(directory, paste0(hash, ".", tools::file_ext(path)))
    if (!file.exists(target) && !retain) return(target)
    if (!file.exists(target) && !file.rename(draft, target)) {
      stop("Could not retain the authored input in the private run.", call. = FALSE)
    }
    if (!identical(digest::digest(target, file = TRUE, algo = "sha256"), hash)) {
      stop("The saved private input is unavailable. Check the original run.", call. = FALSE)
    }
    target
  }
  for (name in c("input", "rubric", "exemplars")) {
    value <- wire[[name]]
    if (result_string(value)) wire[[name]] <- copy_source(value)
    else if (is.list(value) && result_string(value$path)) wire[[name]]$path <- copy_source(value$path)
  }
  if (result_string(wire$prompt$file)) wire$prompt$file <- copy_source(wire$prompt$file)
  wire
}

scoring_project_rows <- function(path, backend) {
  selected <- if (is.list(backend)) backend$executable else backend
  selected <- tryCatch(discover_scoring_backend(selected, managed = TRUE), error = function(e) NULL)
  empty <- saved_run_row()[FALSE, ]
  if (is.null(selected) || !scoring_progress_capability(selected, "private-project-storage-v1")) return(empty)
  args <- c("runs", "project-list", if (!is.null(path)) c("--store", path), "--json")
  items <- list()
  cursor <- NULL
  repeat {
    result <- run_backend_process(selected$executable, c(args, if (!is.null(cursor)) c("--cursor", cursor)), timeout = 30)
    report <- tryCatch(jsonlite::parse_json(result$stdout), error = function(e) NULL)
    if (!identical(result$status, 0L) || !identical(report$schema_version, 1L) ||
        !identical(report$command, "runs project-list") || !identical(report$status, "ok")) {
      return(saved_run_row(path %||% NA_character_, "unavailable", "Private run storage is unavailable."))
    }
    items <- c(items, report$data$runs)
    cursor <- report$data$next_cursor
    if (is.null(cursor)) break
  }
  items <- Filter(function(item) identical(item$slot, "rubric"), items)
  if (!length(items)) return(empty)
  verified_backend <- tryCatch(saved_run_backend(selected), error = identity)
  rows <- lapply(items, function(item) {
    row <- saved_run_row(item$project, item$state)
    if (result_string(item$run_id)) row$run_id <- item$run_id
    row$saved_original <- item$original
    row$recovery_path <- item$recovery_path %||% NA_character_
    row$authority_bytes <- item$authority_bytes %||% NA_real_
    if (item$state %in% c("retired", "unavailable", "conflicting") || !file.exists(file.path(item$workspace, "run-handle.json"))) {
      return(row)
    }
    verified <- tryCatch(
      saved_run_status_row(read_scoring_run(item$workspace, selected), verified_backend, item$workspace),
      error = function(e) NULL
    )
    if (is.null(verified)) return(row)
    verified$location <- item$project
    verified$saved_original <- row$saved_original
    verified$recovery_path <- row$recovery_path
    verified$authority_bytes <- row$authority_bytes
    if (!result_string(verified$run_id)) verified$run_id <- row$run_id
    if (identical(item$state, "missing_reference")) {
      verified$verification <- "missing_reference"
      verified$detail <- "The project reference is missing. Reopen using recovery_path."
    }
    verified
  })
  do.call(rbind, rows)
}


scoring_verify_staged_configuration <- function(run) {
  proof <- file.path(run$store, "scoring-study.json")
  config <- file.path(run$store, "scoring.json")
  for (path in c(proof, config)) {
    if (!isTRUE(fs::file_info(path, follow = FALSE, fail = FALSE)$type == "file")) {
      original_scoring_error(run)
    }
  }
  identity <- result_json(rubric_read_text(proof, "Saved preparation"), "Saved preparation")
  if (!identical(identity$configuration_sha256,
                 digest::digest(config, algo = "sha256", file = TRUE))) {
    original_scoring_error(run)
  }
  config
}

scoring_recover_unstarted_stage <- function(workspace, backend, fingerprint, deadline = NULL) {
  if (!dir.exists(workspace) || file.exists(file.path(workspace, "run-handle.json"))) return(FALSE)
  proof <- file.path(workspace, "scoring-study.json")
  if (file.exists(proof)) {
    identity <- result_json(rubric_read_text(proof, "Saved preparation"), "Saved preparation")
    if (!identical(identity$fingerprint, fingerprint)) {
      stop("This location belongs to a different original preparation.", call. = FALSE)
    }
  }
  entries <- list.files(workspace, all.files = TRUE, no.. = TRUE)
  stage_files <- c("scoring.json", "scoring-study.json", "scoring-responses.jsonl",
                   "responses.jsonl", "scoring-input.jsonl")
  interrupted <- tempfile(".retained-unsealed-stage-", tmpdir = dirname(workspace))
  if (all(entries %in% stage_files)) {
    if (file.rename(workspace, interrupted)) return(FALSE)
  } else {
    authority <- c("authority.sqlite3", "authority.sqlite3-wal", "authority.sqlite3-shm",
                   "authority-v1.json", "authority.lock", "registry.sqlite3")
    if (all(entries %in% c(stage_files, authority)) && "authority-v1.json" %in% entries) {
      checked <- run_backend_process(backend$executable,
        c("runs", "list", "--store", workspace, "--limit", "1", "--json"),
        timeout = 30, deadline = deadline)
      report <- tryCatch(jsonlite::parse_json(checked$stdout), error = function(e) NULL)
      if (identical(checked$status, 0L) && identical(report$command, "runs list") &&
          identical(report$status, "ok") && is.list(report$data$runs) &&
          !length(report$data$runs) && is.null(report$data$next_cursor)) {
        retained <- intersect(stage_files, entries)
        if (!length(retained) || (dir.create(interrupted, mode = "0700") &&
              all(file.rename(file.path(workspace, retained), file.path(interrupted, retained))))) {
          return(TRUE)
        }
      }
    }
  }
  stop("Could not verify an empty original preparation. Check the saved run before continuing.", call. = FALSE)
}
