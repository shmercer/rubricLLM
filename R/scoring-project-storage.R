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
      "Project storage could not be verified. Check access to the location and the saved run."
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
  if (!prepare && file.exists(file.path(run_dir, "run-handle.json")) &&
      !dir.exists(file.path(run_dir, ".judgmentllm-project-v1"))) return(NULL)
  selected <- if (is.list(backend)) backend$executable else backend
  selected <- if (prepare || dir.exists(file.path(run_dir, ".judgmentllm-project-v1"))) {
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
  if (prepare) {
    location <- scoring_project_command(selected, "project-reserve", run_dir, deadline = deadline)
  } else {
    location <- scoring_project_command(selected, "project-find", run_dir, deadline = deadline)$location
  }
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) || !result_string(location$workspace) ||
      !result_string(location$project)) {
    stop("The saved project run location could not be verified.", call. = FALSE)
  }
  list(location = location, backend = selected)
}

scoring_publish_project <- function(project, run, deadline = NULL) {
  if (is.null(project)) return(run)
  catalog <- scoring_live_store(run)
  scoring_project_command(project$backend, "project-publish", project$location$project,
    c("--catalog", catalog, "--original-run", run$run_id), deadline)
  attr(run, "project_location") <- project$location$project
  run
}

scoring_snapshot_project_sources <- function(wire, workspace) {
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
  result <- run_backend_process(selected$executable, args, timeout = 30)
  report <- tryCatch(jsonlite::parse_json(result$stdout), error = function(e) NULL)
  if (!identical(result$status, 0L) || !identical(report$schema_version, 1L) ||
      !identical(report$command, "runs project-list") || !identical(report$status, "ok")) {
    return(saved_run_row(path %||% NA_character_, "unavailable", "Private run storage is unavailable."))
  }
  rows <- lapply(Filter(function(item) identical(item$slot, "rubric"), report$data$runs), function(item) {
    row <- saved_run_row(item$project, item$state)
    if (result_string(item$run_id)) row$run_id <- item$run_id
    if (identical(item$state, "retired") || !file.exists(file.path(item$workspace, "run-handle.json"))) {
      return(row)
    }
    verified <- tryCatch(saved_run_status_row(read_scoring_run(item$workspace), selected, item$workspace),
                         error = function(e) NULL)
    if (is.null(verified)) return(row)
    verified$location <- item$project
    if (identical(item$state, "missing_reference")) verified$detail <- "The project reference is missing."
    verified
  })
  if (length(rows)) do.call(rbind, rows) else empty
}
