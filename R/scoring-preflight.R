#' Validate, plan, and preview scoring offline
#'
#' @param spec A typed [scoring_spec()] configuration.
#' @param backend `NULL` for normal [rubricllm_backend()] discovery, an
#'   executable path, or a descriptor returned by [rubricllm_backend()].
#' @param item_id One exact character response ID, including any leading zeros.
#' @param trait One exact character trait ID. A trait selects its original
#'   complete request. Supply it to select a request when an item has several.
#' @return The versioned JudgmentLLM control envelope as a list, with
#'   `backend_version` and `exit_status` attributes. The `data` member has
#'   these command-specific fields.
#'   * `validate_scoring()` provides `valid`, counts, and structured `issues`.
#'     A rejected configuration returns `valid = FALSE` and exit status 2.
#'   * `plan_scoring()` provides logical task and physical request counts and
#'     the grouping metadata available for the configuration. Unknown estimates
#'     retain their backend `NULL` values.
#'   * `preview_scoring()` provides the backend's exact rendered generative
#'     `text` and output schema, or Decisions `shared_input` and ordered
#'     `questions`. Decisions also returns combined display text.
#' @details All three commands require the reviewed installed backend. They
#'   operate locally without credentials, provider requests, or run creation.
#'   Relative response, rubric, exemplar, template, and output paths refer to
#'   the working directory at the time of the call. The temporary configuration
#'   is removed after the call. The preview result can contain the original
#'   response and exemplar text. Use care when printing or saving it.
#'
#'   Backend command failures raise a `rubricllm_backend_command_error` with
#'   the command, process `exit_status`, `category`, and `retryable` flag.
#'   Missing or incompatible command output raises a
#'   `rubricllm_backend_protocol_error`. Consult validation issues for file,
#'   template, and capability diagnostics. Preview availability depends on the
#'   route and execution mode in the pinned backend. For multiple generative
#'   requests, the backend requires a trait. Decisions defaults to the first
#'   planned request when the trait is omitted. The local launcher bounds each
#'   command to 30 seconds and 1 MiB of output per stream.
#' @seealso [scoring_json()], [scoring_coverage()]
#' @export
validate_scoring <- function(spec, backend = NULL) {
  run_scoring_preflight(spec, backend, "validate")
}

#' @rdname validate_scoring
#' @export
plan_scoring <- function(spec, backend = NULL) {
  run_scoring_preflight(spec, backend, "plan")
}

#' @rdname validate_scoring
#' @export
preview_scoring <- function(spec, item_id, trait = NULL, backend = NULL) {
  item_id <- assessment_text(item_id, "item_id", 1L, "id")
  selectors <- paste0("--item-id=", item_id)
  if (!is.null(trait)) {
    trait <- assessment_text(trait, "trait", 1L, "id")
    selectors <- c(selectors, paste0("--trait=", trait))
  }
  run_scoring_preflight(spec, backend, c("templates", "preview"), selectors)
}

run_scoring_preflight <- function(spec, backend, command, selectors = character()) {
  wire <- scoring_wire(spec)
  if (is.list(backend) && result_string(backend[["executable"]])) {
    backend <- backend[["executable"]]
  }
  backend <- rubricllm_backend(backend)

  # JudgmentLLM resolves relative paths against the config's parent. Rebase
  # only paths while staging the typed wire object in a private directory.
  wire <- scoring_rebase_paths(wire, getwd())
  directory <- tempfile("rubricllm-preflight-")
  if (!dir.create(directory, mode = "0700", showWarnings = FALSE)) {
    stop("Could not create a temporary scoring configuration directory.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  config <- file.path(directory, "scoring.json")
  tryCatch(
    writeLines(enc2utf8(rubric_encode_json(wire)), config, useBytes = TRUE),
    error = function(e) stop("Could not write the temporary scoring configuration.", call. = FALSE)
  )
  process <- run_backend_process(
    backend$executable, c(command, "--config", config, selectors, "--json"),
    env = c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  )
  parse_scoring_preflight(process, paste(command, collapse = " "),
                          wire$schema_version, backend$version)
}

scoring_rebase_paths <- function(wire, base) {
  rebase <- function(path) {
    if (.Platform$OS.type == "windows") {
      path <- chartr("\\", "/", path)
      if (grepl("^(//|[A-Za-z]:/)", path)) return(path)
      if (startsWith(path, "/")) {
        volume <- sub("^(//[^/]+/[^/]+|[A-Za-z]:).*", "\\1", base)
        return(paste0(volume, path))
      }
      if (grepl("^[A-Za-z]:", path)) {
        drive <- substr(path, 1L, 2L)
        if (toupper(drive) != toupper(substr(base, 1L, 2L))) {
          base <- normalizePath(paste0(drive, "."), winslash = "/", mustWork = TRUE)
        }
        path <- substring(path, 3L)
      }
    } else if (startsWith(path, "/")) {
      return(path)
    }
    paste0(base, if (!endsWith(base, "/")) "/", path)
  }
  for (key in c("input", "rubric", "exemplars", "output_path")) {
    if (is.character(wire[[key]])) wire[[key]] <- rebase(wire[[key]])
  }
  if (is.list(wire$input)) wire$input$path <- rebase(wire$input$path)
  if (!is.null(wire$prompt$file)) wire$prompt$file <- rebase(wire$prompt$file)
  wire
}

parse_scoring_preflight <- function(process, command, run_spec_version, backend_version) {
  protocol_error <- function() {
    stop(errorCondition(
      sprintf("JudgmentLLM %s returned no compatible control response. Check the reviewed backend installation.",
              command),
      class = "rubricllm_backend_protocol_error", command = command, exit_status = process$status
    ))
  }
  envelope <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  fields <- c("schema_version", "command", "status", "run_id", "run_status", "artifacts", "data", "error")
  if (!result_has_fields(envelope, fields) || !identical(envelope$schema_version, 1L) ||
      !identical(envelope$command, command) || !is.null(envelope$run_id) ||
      !is.null(envelope$run_status) || !result_has_fields(envelope$artifacts, character()) ||
      !is.list(envelope$data) || is.null(names(envelope$data))) protocol_error()

  success <- isTRUE(process$status == 0L)
  if (success) {
    if (!identical(envelope$status, "ok") || !is.null(envelope$error)) protocol_error()
  } else {
    error <- envelope$error
    if (!identical(envelope$status, "error") ||
        !result_has_fields(error, c("category", "message", "retryable")) ||
        !result_string(error$category) || !result_string(error$message) ||
        (!identical(error$retryable, TRUE) && !identical(error$retryable, FALSE))) protocol_error()
    if (!(command == "validate" && isTRUE(process$status == 2L) && error$category == "validation")) {
      scoring_command_error(command, process$status, error)
    }
  }

  data <- envelope$data
  valid_data <- switch(command,
    validate = identical(data[["valid"]], success) && is.list(data[["issues"]]) &&
      result_count(data[["total_issues"]]),
    plan = {
      plan_version <- data[["plan_version"]]
      valid_version <- if (run_spec_version == 3L) {
        !any(c("plan_version", "run_spec_version") %in% names(data))
      } else {
        identical(data[["run_spec_version"]], 4L) && is.integer(plan_version) &&
          length(plan_version) == 1L && plan_version %in% c(1L, 2L, 3L)
      }
      valid_version && !anyDuplicated(names(data)) &&
        result_count(data[["logical_tasks"]]) && result_count(data[["requests"]])
    },
    `templates preview` = result_string(data[["text"]]) &&
      if (run_spec_version == 3L) {
        is.list(data[["output_schema"]])
      } else {
        identical(data[["decisions_preview_version"]], 1L) &&
          result_string(data[["shared_input"]]) && is.list(data[["questions"]])
      }
  )
  if (!valid_data) protocol_error()
  attr(envelope, "backend_version") <- backend_version
  attr(envelope, "exit_status") <- process$status
  envelope
}

scoring_command_error <- function(command, exit_status, error) {
  hint <- switch(command,
    validate = " Check that the local configuration sources are readable.",
    plan = " Check local source paths and run validate_scoring() for configuration diagnostics.",
    `templates preview` = paste0(" Check the item and trait IDs and the route's preview support.",
                                 " Use plan_scoring() to inspect the planned requests."),
    ""
  )
  stop(errorCondition(
    sprintf("JudgmentLLM %s failed (exit %s). %s%s", command, exit_status, error$message, hint),
    class = "rubricllm_backend_command_error", command = command, exit_status = exit_status,
    category = error$category, retryable = error$retryable
  ))
}
