#' Validate, plan, and preview scoring offline
#'
#' @param spec A typed [scoring_spec()] configuration.
#' @param backend `NULL` for normal [rubricllm_backend()] discovery, an
#'   executable path, or a descriptor returned by [rubricllm_backend()].
#' @param exhaustive_rendering Logical. Use `TRUE` to ask JudgmentLLM to
#'   render every actual request during validation, including grouped requests.
#'   The backend's default is standard validation (`FALSE`).
#' @param item_id One exact character response ID, including any leading zeros.
#'   Omit only to request the redacted report for an explicit-cache configuration.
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
#'     `text`, `output_schema` and `output_commitment`, or Decisions
#'     `shared_input` and ordered `questions` with their keys and instructions.
#'     Decisions also returns combined display text. With explicit caching,
#'     the selector-free report contains redacted marker and pricing diagnostics.
#' @details All three commands require the reviewed installed backend. They
#'   operate locally without credentials, provider requests, or run creation.
#'   Relative response, rubric, exemplar, template, and output paths refer to
#'   the working directory or, for [read_scoring_spec()], the source file's
#'   directory. The temporary configuration is removed after the call. The
#'   preview result can contain the original response and exemplar text.
#'   Use care when printing or saving it.
#'
#'   The selector-free explicit-cache preview passes `TIKTOKEN_CACHE_DIR`
#'   from the R session to JudgmentLLM, which uses an already provisioned
#'   local encoding for advisory token estimates. Unavailable estimates are
#'   returned as `NULL`.
#'
#'   Backend command failures raise a `rubricllm_backend_command_error` with
#'   the command, process `exit_status`, `category`, and `retryable` flag.
#'   Missing or incompatible command output raises a
#'   `rubricllm_backend_protocol_error`. Consult validation issues for file,
#'   template, and capability diagnostics. Preview availability depends on the
#'   route and execution mode in the pinned backend. Supply a member trait ID
#'   to select a whole group. For multiple generative
#'   requests, the backend requires a trait. Decisions defaults to the first
#'   planned request when the trait is omitted. The local launcher bounds each
#'   command to 30 seconds and 1 MiB of output per stream. The preview carries
#'   the installed CLI's rendering and available metadata. Provider roles and
#'   a complete prepared provider payload are outside this CLI preview contract.
#' @seealso [scoring_json()], [scoring_coverage()]
#' @export
validate_scoring <- function(spec, backend = NULL, exhaustive_rendering = FALSE) {
  options <- if (!missing(exhaustive_rendering)) {
    if (scoring_value(exhaustive_rendering, "bool", "exhaustive_rendering")) {
      "--exhaustive-rendering"
    } else {
      "--no-exhaustive-rendering"
    }
  }
  run_scoring_preflight(spec, backend, "validate", options = options)
}

#' @rdname validate_scoring
#' @export
plan_scoring <- function(spec, backend = NULL) {
  run_scoring_preflight(spec, backend, "plan")
}

#' @rdname validate_scoring
#' @export
preview_scoring <- function(spec, item_id = NULL, trait = NULL, backend = NULL) {
  if (!is.null(item_id)) item_id <- assessment_text(item_id, "item_id", 1L, "id")
  if (!is.null(trait)) trait <- assessment_text(trait, "trait", 1L, "id")
  run_scoring_preflight(spec, backend, c("templates", "preview"), item_id, trait)
}

run_scoring_preflight <- function(spec, backend, command, item_id = NULL, trait = NULL,
                                  options = character()) {
  wire <- scoring_wire(spec, rebase = TRUE)
  command_name <- paste(command, collapse = " ")
  cache_report <- command_name == "templates preview" && is.null(item_id)
  if (cache_report && (!is.null(trait) || !identical(wire$execution$cache_policy, "explicit"))) {
    stop("Supply `item_id` for a prompt preview. Omit both selectors only for the explicit-cache report.",
         call. = FALSE)
  }
  selectors <- c(if (!is.null(item_id)) paste0("--item-id=", item_id),
                 if (!is.null(trait)) paste0("--trait=", trait))
  if (is.list(backend) && result_string(backend[["executable"]])) {
    backend <- backend[["executable"]]
  }
  backend <- rubricllm_backend(backend)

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
  env <- c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  if (cache_report) {
    cache_dir <- Sys.getenv("TIKTOKEN_CACHE_DIR")
    if (nzchar(cache_dir)) env <- c(env, TIKTOKEN_CACHE_DIR = cache_dir)
  }
  process <- run_backend_process(
    backend$executable, c(command, "--config", config, selectors, options, "--json"), env = env
  )
  parse_scoring_preflight(process, command_name, wire$schema_version, backend$version,
                          cache_report, trait)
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

parse_scoring_preflight <- function(process, command, run_spec_version, backend_version,
                                    cache_report = FALSE, trait = NULL) {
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
    `templates preview` = if (cache_report) {
      valid_cache_preview(data)
    } else {
      valid_scoring_preview(data, run_spec_version, trait)
    }
  )
  if (!valid_data) protocol_error()
  attr(envelope, "backend_version") <- backend_version
  attr(envelope, "exit_status") <- process$status
  envelope
}

preview_array <- function(x, valid_element) {
  is.list(x) && is.null(names(x)) && all(vapply(x, valid_element, logical(1)))
}

valid_scoring_preview <- function(data, run_spec_version, trait) {
  if (!result_string(data[["text"]]) ||
      !preview_array(data[["exemplar_ids"]], result_string)) return(FALSE)

  if (identical(run_spec_version, 4L)) {
    fields <- c("decisions_preview_version", "text", "shared_input", "exemplar_ids", "questions")
    questions <- data[["questions"]]
    if (!result_has_fields(data, fields) ||
        !identical(data[["decisions_preview_version"]], 1L) ||
        !result_string(data[["shared_input"]]) || !length(questions) ||
        !preview_array(questions, function(question) {
          result_has_fields(question, c("key", "task_id", "trait_id", "instructions")) &&
            all(vapply(question, result_string, logical(1)))
        })) return(FALSE)
    traits <- vapply(questions, `[[`, character(1), "trait_id")
    return(!anyDuplicated(vapply(questions, `[[`, character(1), "key")) &&
           !anyDuplicated(traits) && (is.null(trait) || trait %in% traits))
  }

  fields <- c("renderer_version", "text", "exemplar_ids", "output_schema", "output_commitment")
  if (!identical(run_spec_version, 3L) || !result_has_fields(data, fields)) return(FALSE)
  commitment <- data[["output_commitment"]]
  if (!is.list(commitment) || is.null(names(commitment)) || anyDuplicated(names(commitment))) return(FALSE)
  selection <- commitment[["selection"]]
  if (!identical(commitment[["schema_version"]], 1L) ||
      !result_count(data[["renderer_version"]]) ||
      !identical(commitment[["renderer_version"]], data[["renderer_version"]]) ||
      !is.list(selection) || !result_string(selection[["mechanism"]]) ||
      !result_string(commitment[["schema_text"]]) ||
      !result_sha256(commitment[["schema_sha256"]])) return(FALSE)
  schema_text <- commitment[["schema_text"]]
  schema <- data[["output_schema"]]
  if (!is.list(schema) || is.null(names(schema)) ||
      !identical(tryCatch(jsonlite::parse_json(schema_text), error = function(e) NULL), schema) ||
      !identical(digest::digest(charToRaw(enc2utf8(schema_text)), algo = "sha256", serialize = FALSE),
                 commitment[["schema_sha256"]])) return(FALSE)
  contract <- commitment[["contract"]]
  if (!is.list(contract) || !identical(contract[["task_kind"]], "rubric")) return(FALSE)
  traits <- contract[["traits"]]
  length(traits) > 0L && preview_array(traits, function(entry) {
    is.list(entry) && result_string(entry[["trait_id"]])
  }) && (is.null(trait) || trait %in% vapply(traits, `[[`, character(1), "trait_id"))
}

valid_cache_preview <- function(data) {
  # Only the pinned redacted shape may pass through without an item selector.
  nullable_count <- function(x) is.null(x) || result_count(x)
  marker <- function(x) {
    counts <- c("prefix_bytes", "marker_ordinal")
    estimates <- c("joined_estimate", "block_estimate")
    result_has_fields(x, c("schema_version", "anchor", "prefix_sha256", counts, estimates, "warnings")) &&
      identical(x$schema_version, 1L) && result_string(x$anchor) && result_sha256(x$prefix_sha256) &&
      all(vapply(x[counts], result_count, logical(1))) &&
      all(vapply(x[estimates], nullable_count, logical(1))) && preview_array(x$warnings, result_string)
  }
  request <- function(x) {
    counts <- c("estimator_version", "cohort_ordinal", "request_ordinal", "attempt_number")
    labels <- c("tokenizer_version", "encoding", "asset_status")
    result_has_fields(x, c("schema_version", "encoding_sha256", counts, labels, "markers")) &&
      identical(x$schema_version, 1L) && result_sha256(x$encoding_sha256) &&
      all(vapply(x[counts], result_count, logical(1))) &&
      all(vapply(x[labels], result_string, logical(1))) && preview_array(x$markers, marker)
  }
  fields <- c("qualification", "provider_reference_tokens", "physical_requests", "truncated",
              "requests", "pricing_guidance")
  result_has_fields(data, fields) && identical(data$qualification, "offline_candidate") &&
    result_count(data$provider_reference_tokens) && result_count(data$physical_requests) &&
    (identical(data$truncated, TRUE) || identical(data$truncated, FALSE)) &&
    result_string(data$pricing_guidance) && preview_array(data$requests, request)
}

scoring_command_error <- function(command, exit_status, error) {
  hint <- switch(command,
    validate = " Check that the local configuration sources are readable.",
    plan = " Check local source paths and run validate_scoring() for configuration diagnostics.",
    `templates preview` = paste0(" Check the item and trait IDs and the route's preview support.",
                                 " For explicit-cache diagnostics, omit both selectors.",
                                 " Use plan_scoring() to inspect the planned requests."),
    ""
  )
  stop(errorCondition(
    sprintf("JudgmentLLM %s failed (exit %s). %s%s", command, exit_status, error$message, hint),
    class = "rubricllm_backend_command_error", command = command, exit_status = exit_status,
    category = error$category, retryable = error$retryable
  ))
}
