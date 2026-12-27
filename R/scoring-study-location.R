scoring_study_root <- function() {
  file.path(tools::R_user_dir("rubricLLM", "data"), "runs")
}

scoring_study_location <- function(run_dir) {
  if (!is.null(run_dir)) return(path.expand(scoring_value(run_dir, "path", "run_dir")))
  root <- scoring_study_root()
  dir.create(root, recursive = TRUE, mode = "0700", showWarnings = FALSE)
  if (!dir.exists(root)) stop("Choose a private writable local run directory.", call. = FALSE)
  tempfile("scoring-", tmpdir = root)
}

scoring_study_fingerprint <- function(wire, options = FALSE) {
  inputs <- list(if (is.list(wire$input)) wire$input$path else wire$input,
                 wire$prompt$file, wire$rubric, wire$exemplars)
  files <- vapply(inputs, function(path) {
    if (is.character(path) && length(path) == 1L && file.exists(path)) {
      digest::digest(path, algo = "sha256", file = TRUE)
    } else ""
  }, "")
  digest::digest(list(wire, files, options), algo = "sha256")
}

scoring_matching_study <- function(run_dir, wire, options = FALSE, backend = NULL) {
  path <- file.path(run_dir, "scoring-study.json")
  info <- fs::file_info(path, follow = FALSE, fail = FALSE)
  if (isTRUE(info$type == "file") && info$size <= 8192L) {
    saved <- tryCatch(jsonlite::fromJSON(path), error = function(e) NULL)
    if (identical(saved$fingerprint, scoring_study_fingerprint(wire, options))) {
      return(read_scoring_run(run_dir, backend))
    }
  }
  stop("That run directory is occupied. Reopen the original run or choose a new location for changed inputs.",
       call. = FALSE)
}

scoring_preparation_lock <- function(run_dir, deadline) {
  parent <- normalizePath(dirname(run_dir), winslash = "/", mustWork = TRUE)
  lock_path <- file.path(parent, paste0(".", basename(run_dir), ".rubric-prepare.lock"))
  info <- fs::file_info(lock_path, follow = FALSE, fail = FALSE)
  if (!is.na(info$type) && info$type != "file") {
    stop("Choose a local study location with a regular preparation lock.", call. = FALSE)
  }
  remaining <- scoring_remaining_time(deadline)
  lock <- filelock::lock(lock_path, timeout = if (is.null(remaining)) Inf else floor(1000 * remaining))
  if (is.null(lock)) stop("The original is still being prepared. Reopen its saved directory shortly.", call. = FALSE)
  lock
}
