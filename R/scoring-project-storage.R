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

scoring_project_location <- function(run_dir, backend = NULL, prepare = FALSE, deadline = NULL,
                                     allow_ordinary = function(backend) FALSE, batch = FALSE) {
  run_dir <- path.expand(run_dir)
  # An existing authority-bearing legacy run stays on its original reader.
  legacy <- file.path(run_dir, c("authority.sqlite3", "registry.sqlite3", "authority/authority.sqlite3"))
  marker <- !is.na(fs::file_info(file.path(run_dir, ".judgmentllm-project-v1"),
                                follow = FALSE, fail = FALSE)$type)
  if (any(file.exists(legacy) & !dir.exists(legacy)) && !marker) return(NULL)
  selected <- if (is.list(backend)) backend$executable else backend
  implicit <- implicit_backend_selection(selected)
  selected <- if (prepare || !is.null(selected) || marker) {
    ordinary_scoring_backend(selected, deadline)
  } else tryCatch(discover_scoring_backend(selected, managed = TRUE, deadline = deadline),
                  rubricllm_backend_timeout = function(e) stop(e), error = function(e) NULL)
  project_capable <- !is.null(selected) &&
    scoring_progress_capability(selected, "private-project-storage-v1", deadline)
  registry <- if (project_capable && !prepare) selected else
    scoring_project_writer(selected, deadline)
  existing_only <- FALSE
  if (prepare) {
    current <- !is.null(registry) && (implicit || identical(selected$executable, registry$executable))
    old_launcher <- current && !judgment_selected_kit(registry$executable) %in% c("current", "external")
    if (current && !old_launcher) {
      selected <- registry
      extra <- character()
      if (batch) {
        target <- scoring_project_command(registry, "project-find", run_dir,
                                          "--for-batch-preparation", deadline)
        if (is.null(target$original)) {
          if (!result_string(target$selection)) scoring_managed_upgrade()
          return(list(selection = target$selection, path = run_dir, registry = registry,
                      backend = selected, existing_only = FALSE))
        }
        if (!result_string(target$original)) scoring_managed_upgrade()
        extra <- c("--expected-original", target$original)
      }
      location <- scoring_project_command(registry, "project-reserve", run_dir, extra, deadline)
    } else {
      # A current coordinator may find an earlier original. It must never
      # allocate a new project on behalf of an explicitly selected old writer.
      location <- if (!is.null(registry)) tryCatch(
        scoring_project_command(registry, "project-reserve", run_dir, "--existing-only", deadline),
        rubricllm_project_storage_error = function(e) {
          if (!identical(e$code, "project_no_saved_original")) stop(e)
          NULL
        }
      ) else if (project_capable) {
        registry <- selected
        scoring_project_command(registry, "project-find", run_dir, deadline = deadline)$location
      } else if (marker) scoring_blocked_ordinary_project()
      if (is.null(location) && old_launcher) managed_backend_error(judgment_launcher_update())
      if (is.null(location) && allow_ordinary(selected)) return(NULL)
      if (is.null(location)) scoring_managed_upgrade()
      existing_only <- TRUE
    }
  } else {
    if (is.null(registry)) {
      if (marker) scoring_blocked_ordinary_project()
      return(NULL)
    }
    location <- scoring_project_command(registry, "project-find", run_dir, deadline = deadline)$location
  }
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) || !result_string(location$workspace) ||
      !result_string(location$project)) {
    stop("The saved project run location could not be verified.", call. = FALSE)
  }
  list(location = location, backend = selected, registry = registry, existing_only = existing_only)
}

scoring_reserve_validated_batch <- function(project, wire, run_id, options, deadline) {
  stage <- tempfile("rubric-batch-admission-")
  if (!dir.create(stage, mode = "0700")) stop("Could not stage the Batch configuration.", call. = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  wire <- stage_scoring_input(wire, stage, deadline = deadline)
  config <- file.path(stage, "scoring.json")
  write_live_document(rubric_encode_json(wire), config, NULL)
  args <- c("batch", "prepare", "--json", "--config", config, "--store", project$path,
            "--run", run_id, "--reserve-project-slot", "rubric",
            "--project-selection", project$selection, options)
  result <- run_backend_process(project$registry$executable, args, timeout = Inf, deadline = deadline)
  report <- tryCatch(jsonlite::parse_json(result$stdout), error = function(e) NULL)
  if (!identical(report$schema_version, 1L) || !identical(report$command, "batch prepare")) {
    batch_protocol_error("batch prepare", NULL)
  }
  if (!identical(result$status, 0L) || !identical(report$status, "ok")) {
    stop(errorCondition(report$error$message %||% "Could not validate the Batch preparation.",
      class = "rubricllm_backend_command_error", command = "batch prepare",
      category = report$error$category, code = report$data$project_storage$code))
  }
  location <- report$data
  if (!identical(location$project_storage_version, 1L) ||
      !identical(location$owner, "rubric") || !identical(location$slot, "rubric") ||
      !identical(location$state, "reserved") || !result_string(location$workspace) ||
      !identical(location$admitted_run_id, run_id) ||
      !result_string(location$original) || !result_string(location$project)) {
    batch_protocol_error("batch prepare", NULL)
  }
  project$location <- location
  project$selection <- NULL
  project
}

scoring_managed_upgrade <- function() {
  issue <- judgment_install_problem()
  if (!is.null(issue)) managed_backend_error(issue)
  managed_backend_error(paste(
    "New managed scoring runs require the current JudgmentLLM backend.",
    "Run rubricLLM::install_backend() and remove or update any older explicit backend selection."
  ))
}

scoring_ordinary_backend_identity <- function(backend, deadline = NULL) {
  reply <- probe_backend_identity(backend, deadline)
  # The earlier ordinary consoles predate installed-identity. Only their
  # explicit unknown-command envelope means that the probe is absent.
  if (identical(reply$status, 2L) && identical(backend$version, "0.1.0a3")) {
    response <- tryCatch(jsonlite::parse_json(reply$stdout),
                         error = function(e) NULL, warning = function(w) NULL)
    empty <- structure(list(), names = character())
    return(identical(response, list(
      schema_version = 1L, command = "unknown", status = "error",
      run_id = NULL, run_status = NULL, artifacts = empty, data = empty,
      error = list(category = "usage",
                   message = "Invalid command arguments. Use the command's --help for usage.",
                   retryable = FALSE)
    )))
  }
  identity <- parse_backend_identity(backend, reply)
  is.list(identity) && is.null(managed_backend_pin(identity)) &&
    !backend_identity_matches(identity, read_backend_pin(study_batch_backend_role))
}

scoring_project_writer <- function(producer, deadline) {
  pin <- read_backend_pin(current_managed_backend_role)
  if (backend_identity_matches(producer$managed, pin)) return(producer)
  check <- function(path) {
    backend <- verified_backend_console(path, FALSE, deadline)
    backend$managed <- verify_managed_backend(backend, pin, deadline)
    backend
  }
  if (!is.null(producer$executable)) {
    available <- tryCatch(check(producer$executable), error = function(e) NULL)
    if (!is.null(available)) return(available)
  }
  configured <- tryCatch(find_backend_executable(NULL), rubricllm_backend_not_found = function(e) NULL)
  if (!is.null(configured) && !identical(configured, producer$executable)) {
    available <- tryCatch(check(configured), error = function(e) NULL)
    if (!is.null(available)) return(available)
  }
  available <- tryCatch(find_compatible_backend(check, deadline = deadline), error = function(e) NULL)
  scoring_remaining_time(deadline)
  available
}

scoring_blocked_ordinary_project <- function() {
  stop(errorCondition(
    "The private run storage could not be checked. Use a current JudgmentLLM installation to verify the location.",
    class = "rubricllm_project_storage_error", code = "project_authority_unavailable"))
}

scoring_may_have_project_profile <- function(deadline) {
  remaining <- scoring_remaining_time(deadline)
  base <- if (.Platform$OS.type == "windows") {
    powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe")
    result <- tryCatch(processx::run(powershell,
      c("-NoLogo", "-NoProfile", "-NonInteractive", "-Command",
        "[Environment]::GetFolderPath([Environment+SpecialFolder]::LocalApplicationData)"),
      env = backend_process_env(), timeout = min(5, remaining), error_on_status = FALSE),
      error = function(e) NULL)
    if (is.null(result) || result$status != 0L) return(TRUE)
    trimws(result$stdout)
  } else {
    account <- Sys.info()[["effective_user"]]
    if (!result_string(account) || !nzchar(account)) return(TRUE)
    path.expand(paste0("~", account))
  }
  scoring_remaining_time(deadline)
  if (!result_string(base) || !fs::is_absolute_path(base) || !dir.exists(base) ||
      file.access(base, 4L) != 0L || (.Platform$OS.type == "unix" && file.access(base, 1L) != 0L)) {
    return(TRUE)
  }
  !is.na(fs::file_info(file.path(base, ".judgmentllm-projects"), follow = FALSE, fail = FALSE)$type)
}

scoring_claim_ordinary_stage <- function(run_dir, backend, deadline) {
  registry <- scoring_project_writer(backend, deadline)
  if (!is.null(registry) && scoring_progress_capability(registry, "ordinary-project-claim-v1", deadline)) {
    claim <- scoring_project_command(registry, "project-claim-ordinary", run_dir, deadline = deadline)
    if (!identical(normalizePath(claim$store, winslash = "/", mustWork = TRUE),
                   normalizePath(run_dir, winslash = "/", mustWork = TRUE))) scoring_blocked_ordinary_project()
    return(invisible(NULL))
  }
  if (scoring_may_have_project_profile(deadline)) scoring_blocked_ordinary_project()
  if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
    stop("Supply a new run directory with an existing parent.", call. = FALSE)
  }
  draft <- tempfile(".rubric-ordinary-", tmpdir = run_dir)
  on.exit(unlink(draft), add = TRUE)
  claim <- file.path(run_dir, ".judgmentllm-ordinary-claim-v1")
  if (!file.create(draft) || !suppressWarnings(file.link(draft, claim))) {
    stop(errorCondition("The selected folder could not safely claim an ordinary run.",
      class = "rubricllm_project_storage_error", code = "project_publication_failed"))
  }
  if (scoring_may_have_project_profile(deadline)) scoring_blocked_ordinary_project()
}

scoring_publish_project <- function(project, run, deadline = NULL) {
  if (is.null(project)) return(run)
  if (!isTRUE(project$existing_only)) {
    catalog <- scoring_live_store(run)
    scoring_project_command(project$registry, "project-publish", project$location$project,
      c("--catalog", catalog, "--original-run", run$run_id), deadline)
  }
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
