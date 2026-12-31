#' Validate, plan, and preview scoring offline
#'
#' @param spec A typed [scoring_spec()] configuration. With `prepared = TRUE`, the preview also accepts the saved managed Batch reference returned by preparation.
#' @param backend `NULL` for normal [rubricllm_backend()] discovery, an
#'   executable path, or a descriptor returned by [rubricllm_backend()].
#' @param progress Logical scalar or `NULL` for interactive progress. Set
#'   `TRUE` for phase and elapsed-time messages in scripts, or `FALSE` for quiet operation.
#' @param timeout Seconds for offline inspection, including discovery and staging.
#' @param exhaustive_rendering Logical. Use `TRUE` to ask JudgmentLLM to
#'   render every actual request during validation, including grouped requests.
#'   The backend's default is standard validation (`FALSE`).
#' @param item_id One exact character response ID, including any leading zeros.
#'   Omit only to request the redacted report for an explicit-cache configuration.
#' @param trait One exact character trait ID. A trait selects its original
#'   complete request. Supply it to select a request when an item has several.
#' @param prepared Logical. Use `TRUE` for the exact initial prepared requests
#'   of a V4 rubric item on OpenAI Decisions, Gemini Decisions, or TypeSafe
#'   Jev in live or managed bulk-live mode. Use the reviewed
#'   `consolidated_native_batch_backend` wheel for Decisions with retained
#'   prompt text or `prepared_preview_backend` for the earlier Decisions view.
#'   Use the current managed wheel to inspect exact V3 native Batch requests
#'   on the supported Responses, Messages and Gemini Developer study models.
#'   Responses and Messages also support offline explicit-cache previews.
#'   For a scoped historical installation, use the
#'   `terra_batch_preview_backend` wheel for `gpt-6.1-terra` or the
#'   `luna_batch_preview_backend` wheel for `gpt-6-luna`. Supply `item_id`.
#'   The ordinary setup can discover a reviewed compatible console. For a
#'   historical installation, supply its console as `backend`. Verify the
#'   wheel SHA-256 in `compatibility.json` at installation because the wheels
#'   report the same version. Gemini Developer native Batch supports the rendered preview
#'   (`prepared = FALSE`).
#' @return The versioned JudgmentLLM control envelope as a list, with
#'   `backend_version` and `exit_status` attributes. A plan also has a
#'   `scoring_route` attribute with the requested model and execution mode.
#'   The `data` member has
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
#'   * For V3 Gemini Developer native Batch, supply a `backend` from the same
#'     scoped `prepared_preview_backend` wheel. The rendered view returns
#'     `gemini_batch_preview_version` (1), `availability`, and `text`.
#'     With `"exact"`, `text` is the local Batch prompt. With `"withheld"`,
#'     it is the backend's redaction marker. The view contains only these
#'     fields.
#'   * With `prepared = TRUE`, `data$availability` is `"exact"`,
#'     `"minimal_capture"`, or `"withheld"`. An exact view has route and wire
#'     protocol metadata and ordered `requests`. Each entry has ordered tasks,
#'     exemplar IDs, and prompt and payload commitments. Use `payload_text`
#'     for byte comparisons and `body` for the decoded native request.
#'     Decisions entries include shared input and question commitments with
#'     category labels and numeric mappings. On Decisions backends that supply
#'     `prompt_text`, it is the retained display for the whole physical request.
#'     Its UTF-8 bytes are checked against `prompt`. The exact provider JSON in
#'     `payload_text` has a separate `payload` commitment. Older Decisions views
#'     can omit `prompt_text` or return it as `NULL` when the display is
#'     unavailable. Responses Batch entries
#'     include `prompt_text`, the native schema at `body$text$format$schema`, and
#'     `batch_member` with the commitment to the LF-terminated Batch row.
#'     Messages Batch entries expose the native schema at
#'     `body$output_config$format$schema` and a commitment to the framed member.
#'     Gemini Developer Batch entries expose their schema at
#'     `body$generationConfig$responseJsonSchema`. Exact Batch previews
#'     verify the selected essay's complete physical grouping and its native
#'     score and explanation fields against the requested rubric. Selecting
#'     one trait in a grouped run verifies the entire containing request.
#'     The current OpenAI managed backend uses explicit-only mode with zero
#'     breakpoints when cache is off. Historical Responses previews can omit
#'     that newer wire option.
#'     In explicit-cache previews, `cache` records marked byte commitments,
#'     cohort counts, effective lifetime and available estimates for the
#'     bounded inspection. The preview makes no provider requests.
#'     The other availability states have empty requests and null route and
#'     preparation metadata.
#'   * `print_scoring_preflight()` prints a compact view and invisibly returns
#'     the original envelope.
#'
#'   Supported plans and exact prepared previews report an advisory storage
#'   estimate in `data$storage_estimate`. Values describe additional retained
#'   and peak bytes and available space at the named location. A forecast
#'   shortage is informational and requires no storage settings.
#' @details All three commands require the reviewed installed backend. They
#'   operate locally without credentials, provider requests, or durable runs.
#'   Relative response, rubric, exemplar, template, and output paths refer to
#'   the working directory or, for [read_scoring_spec()], the source file's
#'   directory. The temporary configuration is removed after the call. The
#'   temporary JSONL snapshot of a [rubric_responses()] input is removed with it.
#'   The original R data and source files are untouched. The
#'   preview result can contain the original response and exemplar text.
#'   Use care when printing or saving it.
#'
#'   Pass a validation or plan result to `print_scoring_preflight()` to review it
#'   without another backend call. Validation shows the issue count and up to
#'   three distinct diagnostics using recognized codes and package-written
#'   guidance. Plans show logical tasks and initial physical requests. Fewer
#'   requests than tasks indicates that some tasks share a request. Independent
#'   requests carry one task each. Backend estimates for input tokens, output
#'   tokens and cost are shown where available. The envelope supplies no currency or
#'   invoice information. The compact view omits backend messages and
#'   assessment text. The original envelope remains available for scripted use.
#'
#'   Responses Batch prepared preview requires native Responses JSON Schema, a
#'   built-in or simple template, and no requested service tier. Use cache off
#'   with the historical Responses wheels.
#'   Its limits include 1 MiB of source files, 64 physical requests, and 768
#'   logical tasks for the whole plan, even when a trait selects one request.
#'   Exactness describes local initial preparation.
#'
#'   For explicit caching, validation and planning can return redacted marker
#'   diagnostics in `data$cache_advisory`. These commands and the selector-free
#'   preview pass `TIKTOKEN_CACHE_DIR` from the R session to JudgmentLLM, which
#'   uses an already provisioned local encoding for advisory token estimates.
#'   Unavailable estimates are returned as `NULL`.
#'
#'   Backend command failures raise a `rubricllm_backend_command_error` with
#'   the command, process `exit_status`, `category`, and `retryable` flag.
#'   Missing or incompatible command output raises a
#'   `rubricllm_backend_protocol_error`. Consult validation issues for file,
#'   template, and capability diagnostics. Preview availability depends on the
#'   route and execution mode in the pinned backend. Supply a member trait ID
#'   to select a whole group. For multiple generative requests, the backend
#'   requires a trait. In rendered mode Decisions defaults to the first
#'   planned request when the trait is omitted. The local launcher bounds ordinary preflight output at 1 MiB per stream.
#'   The rendered preview carries
#'   the installed CLI's rendering and available metadata. Provider roles and
#'   a complete prepared provider payload are outside the rendered preview.
#'   Prepared preview uses a disposable local preparation. Omit `trait` to
#'   see all initial partitions for the item in preparation order. A member
#'   trait selects its whole partition. Prepared preview has a 16 MiB output
#'   limit per stream and a separate backend report budget. Narrow the
#'   selection by trait if needed. The local body may contain assessment text.
#'   Runtime headers, credentials, SDK and remote envelopes, and cache
#'   activation or usage are outside this view. Backend error text is omitted
#'   in prepared mode. Use [plan_scoring()] for the available plan diagnostics.
#' @seealso [scoring_json()], [scoring_coverage()]
#' @export
validate_scoring <- function(spec, backend = NULL, exhaustive_rendering = FALSE, progress = NULL,
                             timeout = 3600) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  options <- if (!missing(exhaustive_rendering)) {
    if (scoring_value(exhaustive_rendering, "bool", "exhaustive_rendering")) {
      "--exhaustive-rendering"
    } else {
      "--no-exhaustive-rendering"
    }
  }
  run_scoring_preflight(spec, backend, "validate", options = options,
                        progress = progress, timeout = timeout)
}

#' @rdname validate_scoring
#' @export
plan_scoring <- function(spec, backend = NULL, progress = NULL, timeout = 3600) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  plan <- run_scoring_preflight(spec, backend, "plan", progress = progress, timeout = timeout)
  attr(plan, "scoring_route") <- c(
    spec[c("provider", "endpoint", "model")],
    list(mode = spec$execution$mode)
  )
  plan
}

#' @rdname validate_scoring
#' @details For a saved preparation, pass up to 16 item IDs to obtain one
#'   preview per item in input order. An optional trait can apply to all
#'   items or supply one trait per item. A selection that exceeds the combined
#'   request bounds is inspected one request at a time.
#' @export
preview_scoring <- function(spec, item_id = NULL, trait = NULL, backend = NULL,
                            prepared = FALSE, progress = NULL, timeout = 3600) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  multiple <- length(item_id) > 1L
  if (multiple && (!is.character(item_id) || length(item_id) > 16L ||
                   (!is.null(trait) && !length(trait) %in% c(1L, length(item_id))))) {
    stop("Select at most 16 saved items and one corresponding trait per item.", call. = FALSE)
  }
  ids <- function(values, field) {
    vapply(values, function(value) assessment_text(value, field, 1L, "id"), "", USE.NAMES = FALSE)
  }
  if (!is.null(item_id)) item_id <- if (multiple) ids(item_id, "item_id") else
    assessment_text(item_id, "item_id", 1L, "id")
  if (!is.null(trait)) trait <- if (multiple) ids(trait, "trait") else
    assessment_text(trait, "trait", 1L, "id")
  prepared <- scoring_value(prepared, "bool", "prepared")
  if (prepared && is.null(item_id)) {
    stop("Supply `item_id` for a prepared request preview.", call. = FALSE)
  }
  saved <- inherits(spec, "rubricllm_run") || result_string(spec)
  if (multiple && (!prepared || !saved)) {
    stop("Use a saved preparation to inspect several requests.", call. = FALSE)
  }
  if (prepared && saved) {
    deadline <- scoring_deadline(timeout)
    run <- scoring_saved_handle(spec)
    if (!identical(run$mode, "batch_native") || !result_sha256(run$batch$manifest_sha256)) {
      stop("Supply a sealed Batch run from prepare_scoring_batch().", call. = FALSE)
    }
    target <- list(run = run, backend = scoring_run_backend(run, backend, deadline))
    report_progress <- scoring_work_progress(progress, "Batch preview")
    traits <- if (is.null(trait)) rep(list(NULL), length(item_id)) else rep_len(as.list(trait), length(item_id))
    selection <- NULL
    if (multiple && judgment_has_inspection_protocol(target$backend$managed) &&
        all(nchar(c(item_id, trait), type = "chars") <= 256L)) {
      selection <- enc2utf8(jsonlite::toJSON(list(
        selectors = unname(Map(function(id, selected_trait) list(item_id = id, trait_id = selected_trait),
                               item_id, traits))), auto_unbox = TRUE, null = "null"))
    }
    query <- function(selectors) {
      original_scoring_query(target, c("runs", "preview"),
        c("--expected-seal", run$batch$manifest_sha256, selectors), max_bytes = 16L * 1024L^2 + 4096L,
        timeout = timeout, on_poll = report_progress, deadline = deadline)
    }
    if (is.null(selection) || nchar(selection, type = "bytes") > 16384L) {
      scalar <- function(id, selected_trait) {
        response <- query(c("--item-id", id, if (!is.null(selected_trait)) c("--trait", selected_trait)))
        response$data <- verify_scoring_batch_preview_report(response$data, run, id, selected_trait)
        response
      }
      if (multiple) return(Map(scalar, item_id, traits))
      return(scalar(item_id, trait))
    }
    response <- query(c("--selectors-json", selection))
    reports <- response$data$reports
    if (!identical(response$data$prepared_preview_selection_version, 1L) ||
        !preview_array(reports, is.list) || length(reports) != length(item_id)) {
      original_scoring_error(run)
    }
    return(unname(Map(function(report, id, selected_trait) {
      item <- response
      item$data <- verify_scoring_batch_preview_report(report, run, id, selected_trait)
      item
    }, reports, item_id, traits)))
  }
  run_scoring_preflight(spec, backend, c("templates", "preview"), item_id, trait,
                        prepared = prepared, progress = progress, timeout = timeout)
}

verify_scoring_batch_preview_report <- function(report, run, item_id, trait) {
  if (!identical(report$prepared_request_preview_version, 1L) ||
      !credential_choice(report$availability, c("exact", "minimal_capture", "withheld"))) {
    original_scoring_error(run)
  }
  if (identical(report$availability, "exact")) {
    if (!identical(report$preparation_run_id, run$run_id) ||
        !all(vapply(c("provider", "endpoint", "model", "mode"), function(key) {
          identical(report[[key]], run[[key]])
        }, logical(1))) || !length(report$requests)) original_scoring_error(run)
    report$requests <- lapply(report$requests, function(entry) {
      if (is.null(entry$batch_member) ||
          !any(vapply(entry$tasks, function(task) {
            identical(task$item_id, item_id) && (is.null(trait) || identical(task$trait_id, trait))
          }, logical(1L))) || !prepared_bytes_match(entry$payload_text, entry$payload) ||
          !prepared_bytes_match(entry$prompt_text, entry$prompt)) original_scoring_error(run)
      entry$body <- jsonlite::parse_json(entry$payload_text)
      entry
    })
  }
  report
}

run_scoring_preflight <- function(spec, backend, command, item_id = NULL, trait = NULL,
                                  options = character(), prepared = FALSE, progress = NULL,
                                  timeout = 3600) {
  deadline <- scoring_deadline(timeout)
  report_progress <- scoring_work_progress(progress, "Scoring preflight")
  if (!is.null(report_progress)) report_progress("Validating scoring inputs")
  wire <- if (prepared) {
    invalid_spec <- function(e) {
      stop("Prepared preview requires a valid scoring_spec configuration.", call. = FALSE)
    }
    tryCatch(scoring_wire(spec, rebase = TRUE), warning = invalid_spec, error = invalid_spec)
  } else {
    scoring_wire(spec, rebase = TRUE)
  }
  command_name <- paste(command, collapse = " ")
  if (command_name == "validate" && identical(wire$schema_version, 3L) &&
      identical(wire$provider, "gemini") && identical(wire$endpoint, "models.generate_content") &&
      credential_choice(wire$execution$mode, live_modes) && identical(wire$execution$cache_policy, "explicit")) {
    wire <- scoring_original_live_wire(wire)
  }
  batch_candidate <- prepared && identical(wire$execution$mode, "batch_native") &&
    original_scoring_route(wire)
  selection <- if (prepared) prepared_preview_selection(wire, item_id, trait, ordinary = batch_candidate)
  cache_report <- command_name == "templates preview" && is.null(item_id)
  if (cache_report && (!is.null(trait) || !identical(wire$execution$cache_policy, "explicit"))) {
    stop("Supply `item_id` for a prompt preview. Omit both selectors only for the explicit-cache report.",
         call. = FALSE)
  }
  gemini_batch_preview <- command_name == "templates preview" && !cache_report && !prepared &&
    identical(wire$schema_version, 3L) && identical(wire$provider, "gemini") &&
    identical(wire$endpoint, "models.generate_content") &&
    identical(wire$execution$mode, "batch_native")
  selectors <- c(if (!is.null(item_id)) paste0("--item-id=", item_id),
                 if (!is.null(trait)) paste0("--trait=", trait))
  automatic <- is.null(backend)
  if (is.list(backend) && result_string(backend[["executable"]])) {
    backend <- backend[["executable"]]
  }
  backend <- tryCatch({
    if (original_scoring_route(wire) || grouped_decisions_route(wire)) {
      ordinary_scoring_backend(backend, deadline)
    } else discover_scoring_backend(backend, deadline = deadline)
  }, rubricllm_backend_not_found = function(e) {
    if (prepared && automatic) prepared_preview_backend_required(selection$pin)
    stop(e)
  })
  if (prepared) {
    features <- if (batch_candidate) backend_ordinary_capabilities(backend, deadline)
    ordinary <- "ordinary-native-batch" %in% features
    if (batch_candidate && !ordinary) selection <- prepared_preview_selection(wire, item_id, trait)
    if (isTRUE(selection$gemini_named_cache) && !"gemini-explicit-cache-batch" %in% features) {
      prepared_preview_unsupported("The reviewed backend does not advertise explicit Gemini Batch caching.")
    }
    if (ordinary && is.null(backend$managed)) verify_managed_backend(backend, deadline = deadline)
    openai_batch <- identical(selection$wire_format, "openai-native-batch-v1")
    identity <- check_prepared_preview_backend(backend, selection$pin,
      verify_identity = !ordinary && (automatic || length(selection$cache_breakpoints) > 0L),
      observe_identity = openai_batch, deadline = deadline)
    selection$current_openai <- openai_batch && (ordinary ||
      backend_identity_matches(identity, read_backend_pin(managed_study_backend_role)))
    options <- c(options, "--prepared")
  }

  directory <- tempfile("rubricllm-preflight-")
  if (!dir.create(directory, mode = "0700", showWarnings = FALSE)) {
    stop("Could not create a temporary scoring configuration directory.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  config <- file.path(directory, "scoring.json")
  write_failed <- function(e) {
    stop("Could not write the temporary scoring configuration.", call. = FALSE)
  }
  tryCatch(
    {
      wire <- stage_scoring_input(wire, directory, progress = report_progress, deadline = deadline)
      writeLines(enc2utf8(rubric_encode_json(wire)), config, useBytes = TRUE)
    },
    warning = write_failed, rubricllm_backend_timeout = function(e) stop(e), error = write_failed
  )
  env <- c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  if (identical(wire$execution$cache_policy, "explicit") &&
      (prepared || cache_report || command_name %in% c("validate", "plan"))) {
    cache_dir <- Sys.getenv("TIKTOKEN_CACHE_DIR")
    if (nzchar(cache_dir)) env <- c(env, TIKTOKEN_CACHE_DIR = cache_dir)
  }
  args <- c(command, "--config", config, selectors, options, "--json")
  if (!is.null(report_progress)) report_progress("Checking the local scoring contract")
  remaining <- scoring_remaining_time(deadline)
  process <- if (prepared) {
    run_backend_process(backend$executable, args, env = env, timeout = remaining,
                        on_poll = report_progress, max_output_bytes = 16L * 1024L^2, deadline = deadline)
  } else {
    run_backend_process(backend$executable, args, env = env, timeout = remaining,
                        on_poll = report_progress, deadline = deadline)
  }
  report <- parse_scoring_preflight(process, command_name, wire$schema_version, backend$version,
                                    cache_report, trait, selection, gemini_batch_preview)
  if (!is.null(wire$output_path)) scoring_storage_advisory(report$data$storage_estimate)
  if (!is.null(report_progress)) report_progress("Local check finished")
  report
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
  if (is.list(wire$input) && !inherits(wire$input, "rubric_responses")) {
    wire$input$path <- rebase(wire$input$path)
  }
  if (!is.null(wire$prompt$file)) wire$prompt$file <- rebase(wire$prompt$file)
  wire
}

parse_scoring_preflight <- function(process, command, run_spec_version, backend_version,
                                    cache_report = FALSE, trait = NULL, selection = NULL,
                                    gemini_batch_preview = FALSE) {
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
  if (!is.null(selection) &&
      (!result_has_fields(envelope, fields) || length(envelope$artifacts))) protocol_error()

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
      if (!is.null(selection)) prepared_preview_error(command, process$status, error, selection)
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
    `templates preview` = if (!is.null(selection)) {
      envelope$data <- read_prepared_preview(data, selection)
      !is.null(envelope$data)
    } else if (cache_report) {
      valid_cache_preview(data)
    } else if (gemini_batch_preview) {
      valid_gemini_batch_preview(data)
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

valid_gemini_batch_preview <- function(data) {
  result_has_fields(data, c("gemini_batch_preview_version", "availability", "text")) &&
    identical(data[["gemini_batch_preview_version"]], 1L) &&
    ((identical(data[["availability"]], "exact") && result_string(data[["text"]])) ||
       (identical(data[["availability"]], "withheld") && identical(data[["text"]], "[withheld]")))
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
