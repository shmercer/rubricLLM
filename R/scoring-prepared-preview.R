prepared_preview_selection <- function(wire, item_id, trait, backend) {
  protocol <- switch(paste(wire$provider, wire$endpoint, sep = "/"),
    "openai/decisions" = "openai-decisions-production-v1",
    "typesafe/systemone" = "typesafe-systemone-production-v1",
    "gemini/decisions" = "gemini-decisions-production-v1"
  )
  mode <- wire$execution$mode %||% "live"
  batch_pin <- switch(wire$model,
    "gpt-6.1-terra" = "terra_batch_preview_backend",
    "gpt-6-luna" = "luna_batch_preview_backend"
  )
  responses_batch <- wire$schema_version == 3L && identical(wire$provider, "openai") &&
    identical(wire$endpoint, "responses") && !is.null(batch_pin) &&
    identical(mode, "batch_native")
  if (responses_batch) {
    if (!identical(wire$prompt$structured_output, "native") ||
        !identical(wire$prompt$native_mechanism, "openai.responses.text.format") ||
        isTRUE(wire$prompt$advanced) || !is.null(wire$prompt$cache_breakpoints) ||
        !identical(wire$execution$cache_policy %||% "off", "off") ||
        !is.null(wire$execution$tier)) {
      prepared_preview_unsupported(paste(
        "Responses Batch prepared preview requires native Responses JSON Schema,",
        "cache off, no requested tier, and a built-in or simple template."
      ))
    }
    protocol <- "openai-native-batch-v1"
  } else if (wire$schema_version != 4L || is.null(protocol) || !mode %in% c("live", "bulk_live")) {
    prepared_preview_unsupported(paste(
      "Prepared preview requires V4 rubric scoring on OpenAI Decisions, Gemini Decisions,",
      "or TypeSafe Jev in live or bulk-live mode, or V3 Responses native Batch on GPT-6.1 Terra or GPT-6 Luna."
    ))
  }
  pin <- if (responses_batch) batch_pin else "prepared_preview_backend"
  if (is.null(backend)) prepared_preview_backend_required(pin)
  list(item_id = unname(item_id), trait = trait, provider = wire$provider, endpoint = wire$endpoint,
       model = wire$model, mode = mode, wire_format = protocol, capture = wire$capture, pin = pin)
}

prepared_preview_unsupported <- function(message) {
  stop(errorCondition(message, class = "rubricllm_backend_command_error",
                      command = "templates preview", category = "unsupported_capability",
                      retryable = FALSE))
}

prepared_preview_backend_required <- function(pin) {
  prepared_preview_unsupported(paste0(
    "Set `backend` explicitly to the JudgmentLLM console from the `", pin, "` ",
    "wheel in `compatibility.json`. Its `templates preview --help` must list `--prepared`."
  ))
}

check_prepared_preview_backend <- function(backend, pin) {
  help <- run_backend_process(
    backend$executable, c("templates", "preview", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "160"), timeout = 5
  )
  if (!identical(help$status, 0L) ||
      !grepl("(^|[[:space:]])--prepared([[:space:]]|$)", help$stdout)) {
    prepared_preview_backend_required(pin)
  }
}

prepared_preview_error <- function(command, status, error, selection) {
  hints <- c(
    not_found = "Check the item and trait IDs.",
    unsupported_capability = "Check the route and the reviewed prepared-preview installation.",
    validation = "Check the scoring configuration and protected template blocks. Try selecting one trait to narrow the report."
  )
  if (identical(selection$wire_format, "openai-native-batch-v1")) {
    hints["validation"] <- paste(
      "Check the scoring configuration and protected template blocks.",
      "Use a smaller review configuration if the whole-plan bounds are exceeded."
    )
    hints["unsupported_capability"] <- sprintf(
      "Check the route and the reviewed %s installation.", selection$pin
    )
  }
  categories <- c(names(hints), "usage", "execution", "partial_completion", "interrupted", "internal")
  category <- if (error$category %in% categories) error$category else "internal"
  hint <- unname(hints[category])
  if (is.na(hint)) hint <- "Check the scoring configuration and the reviewed backend installation."
  stop(errorCondition(
    sprintf("JudgmentLLM prepared preview failed (exit %s). %s", status, hint),
    class = "rubricllm_backend_command_error", command = command, exit_status = status,
    category = category, retryable = error$retryable
  ))
}

read_prepared_preview <- function(data, selection) {
  route <- c("provider", "endpoint", "model", "mode", "wire_format")
  identity <- c(route, "task_kind", "preparation_run_id")
  if (!result_has_fields(data, c("prepared_request_preview_version", "availability", "requests", identity)) ||
      !identical(data$prepared_request_preview_version, 1L) ||
      !result_string(data$availability) || !preview_array(data$requests, is.list)) return(NULL)
  if (data$availability %in% c("minimal_capture", "withheld")) {
    if (!length(data$requests) && all(vapply(data[identity], is.null, logical(1)))) return(data)
    return(NULL)
  }
  if (!identical(data$availability, "exact") || identical(selection$capture, "minimal") ||
      !identical(data$task_kind, "rubric") ||
      !identical(data$preparation_run_id, "preview") || !identical(data[route], selection[route]) ||
      !length(data$requests) || (!is.null(selection$trait) && length(data$requests) != 1L)) return(NULL)

  data$requests <- lapply(data$requests, read_prepared_entry, selection = selection)
  if (any(vapply(data$requests, is.null, logical(1))) ||
      anyDuplicated(vapply(data$requests, `[[`, "", "request_uid")) ||
      anyDuplicated(vapply(data$requests, `[[`, "", "attempt_id"))) return(NULL)
  data
}

prepared_byte_commitment <- function(x) {
  result_has_fields(x, c("sha256", "byte_length")) && result_sha256(x$sha256) &&
    result_count(x$byte_length)
}

prepared_bytes_match <- function(text, commitment) {
  if (!result_string(text)) return(FALSE)
  bytes <- charToRaw(enc2utf8(text))
  length(bytes) == commitment$byte_length &&
    identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), commitment$sha256)
}

read_prepared_entry <- function(entry, selection) {
  hashes <- c("dependency_sha256", "membership_sha256", "response_sha256")
  responses_batch <- identical(selection$wire_format, "openai-native-batch-v1")
  fields <- c("request_uid", "attempt_id", "tasks", "exemplar_ids", "prompt", "payload", "payload_text",
              "output_format", "decisions", "batch_member", "left_response_sha256", "right_response_sha256",
              if (responses_batch) "prompt_text")
  if (!result_has_fields(entry, c(fields, hashes)) ||
      !all(vapply(entry[hashes], result_sha256, logical(1))) ||
      !result_string(entry$request_uid) || !result_string(entry$attempt_id) ||
      !is.null(entry$left_response_sha256) || !is.null(entry$right_response_sha256) ||
      !preview_array(entry$exemplar_ids, result_string) ||
      !prepared_byte_commitment(entry$prompt) || !prepared_byte_commitment(entry$payload) ||
      !prepared_bytes_match(entry$payload_text, entry$payload)) return(NULL)
  if (!length(entry$tasks) || !preview_array(entry$tasks, function(task) {
    result_has_fields(task, c("schema_version", "task_id", "trait_id", "item_id", "pair_uid", "pair_id")) &&
      identical(task$schema_version, 1L) && identical(task$item_id, selection$item_id) &&
      result_string(task$task_id) && result_string(task$trait_id) &&
      is.null(task$pair_uid) && is.null(task$pair_id)
  })) return(NULL)
  traits <- vapply(entry$tasks, `[[`, "", "trait_id")
  if (anyDuplicated(traits) || (!is.null(selection$trait) && !selection$trait %in% traits)) return(NULL)
  if (responses_batch) return(read_prepared_responses_batch_entry(entry, selection$model))
  if (!identical(entry$output_format, "native_questions") || !is.null(entry$batch_member)) return(NULL)
  partition <- entry$decisions
  fields <- c("commitment_version", "commitment_sha256", "shared_input", "questions",
              "choice_aliases", "source_presentation_id", "presentation_id")
  version <- match(selection$provider, c("openai", "typesafe", "gemini")) + 1L
  if (!result_has_fields(partition, fields) || !identical(partition$commitment_version, version) ||
      !result_sha256(partition$commitment_sha256) || !prepared_byte_commitment(partition$shared_input) ||
      !is.null(partition$choice_aliases) || !is.null(partition$source_presentation_id) ||
      !is.null(partition$presentation_id) || length(partition$questions) != length(entry$tasks) ||
      !preview_array(partition$questions, valid_prepared_question)) return(NULL)

  entry$body <- tryCatch(jsonlite::parse_json(entry$payload_text), error = function(e) NULL)
  body <- entry$body
  input_field <- if (selection$provider == "typesafe") "state" else "input"
  if (!is.list(body) || is.null(names(body)) || anyDuplicated(names(body)) ||
      !identical(body[["model"]], selection$model) ||
      !prepared_bytes_match(body[[input_field]], partition$shared_input) ||
      !valid_prepared_questions(entry$tasks, partition$questions, body[["questions"]],
                                selection$provider)) return(NULL)
  # The prepared prompt artifact joins these already rendered strings with two LFs.
  instructions <- vapply(body[["questions"]], `[[`, "", "instructions")
  prompt <- paste(c(body[[input_field]], instructions), collapse = "\n\n")
  if (!prepared_bytes_match(prompt, entry$prompt)) return(NULL)
  entry
}

read_prepared_responses_batch_entry <- function(entry, model) {
  member <- entry$batch_member
  if (!identical(entry$output_format, "native_json_schema") || !is.null(entry$decisions) ||
      !result_has_fields(member, c("shard_id", "member_key", "position", "row_sha256", "row_bytes")) ||
      !result_string(member$shard_id) || !nzchar(member$shard_id) ||
      !result_sha256(member$member_key) || !result_count(member$position) ||
      !result_sha256(member$row_sha256) || !result_count(member$row_bytes) ||
      member$row_bytes <= entry$payload$byte_length ||
      !prepared_bytes_match(entry$prompt_text, entry$prompt)) return(NULL)

  body <- tryCatch(jsonlite::parse_json(entry$payload_text), error = function(e) NULL)
  object <- function(x) is.list(x) && !is.null(names(x)) && !anyDuplicated(names(x))
  if (!object(body) || !identical(body[["model"]], model) ||
      !preview_array(body[["input"]], object) || length(body[["input"]]) != 1L) return(NULL)
  message <- body[["input"]][[1L]]
  content <- message[["content"]]
  if (!identical(message[["role"]], "user") ||
      !preview_array(content, object) || length(content) != 1L ||
      !identical(content[[1L]][["type"]], "input_text")) return(NULL)
  input_text <- content[[1L]][["text"]]
  if (!result_string(input_text) ||
      !identical(enc2utf8(entry$prompt_text), enc2utf8(input_text))) return(NULL)
  text <- body[["text"]]
  if (!object(text)) return(NULL)
  format <- text[["format"]]
  if (!object(format) || !identical(format[["type"]], "json_schema") ||
      !identical(format[["strict"]], TRUE) || !object(format[["schema"]]) ||
      !identical(format[["schema"]][["type"]], "object")) return(NULL)
  entry$body <- body
  entry
}

valid_prepared_question <- function(question) {
  fields <- c("schema_version", "task_id", "trait_id", "key", "ordinal", "kind",
              "question_sha256", "question_byte_length", "semantics_sha256",
              "exemplar_ids", "scale_mapping", "pair")
  result_has_fields(question, fields) && identical(question$schema_version, 1L) &&
    identical(question$kind, "score") && is.null(question$pair) &&
    result_string(question$key) && result_sha256(question$question_sha256) &&
    result_count(question$question_byte_length) && result_sha256(question$semantics_sha256) &&
    preview_array(question$exemplar_ids, result_string) &&
    length(question$scale_mapping) > 0L && preview_array(question$scale_mapping, function(level) {
      result_has_fields(level, c("label", "numeric_value")) &&
        result_string(level$label) && result_number(level$numeric_value)
    })
}

valid_prepared_questions <- function(tasks, commitments, native, provider) {
  keys <- vapply(commitments, `[[`, "", "key")
  if (anyDuplicated(keys)) return(FALSE)
  if (provider == "openai") {
    if (!preview_array(native, is.list) || length(native) != length(keys)) return(FALSE)
  } else {
    if (!is.list(native) || !identical(names(native), keys)) return(FALSE)
  }
  for (i in seq_along(tasks)) {
    task <- tasks[[i]]
    question <- commitments[[i]]
    value <- native[[i]]
    if (!is.list(value) || is.null(names(value)) || anyDuplicated(names(value)) ||
        !identical(question$task_id, task$task_id) || !identical(question$trait_id, task$trait_id) ||
        !identical(question$ordinal, i - 1L) || !identical(value[["type"]], "score") ||
        (provider == "openai" && !identical(value[["name"]], question$key)) ||
        !prepared_bytes_match(value[["instructions"]], list(sha256 = question$question_sha256,
                                                          byte_length = question$question_byte_length))) return(FALSE)
    levels <- if (provider == "openai") value[["levels"]] else value[["criteria"]]
    if (provider == "gemini") {
      # Gemini criteria are strings that may also contain the level description.
      if (length(levels) != length(question$scale_mapping) ||
          !preview_array(levels, result_string)) return(FALSE)
    } else {
      if (!preview_array(levels, function(level) is.list(level) && result_string(level[["label"]])) ||
          !identical(lapply(levels, `[[`, "label"), lapply(question$scale_mapping, `[[`, "label"))) return(FALSE)
    }
  }
  TRUE
}
