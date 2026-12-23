prepared_preview_selection <- function(wire, item_id, trait, ordinary = FALSE) {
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
  batch <- wire$schema_version == 3L && identical(mode, "batch_native")
  openai_batch <- batch && identical(wire$provider, "openai") &&
    identical(wire$endpoint, "responses") && (ordinary || !is.null(batch_pin))
  anthropic_batch <- batch && identical(wire$provider, "anthropic") &&
    identical(wire$endpoint, "messages") &&
    (ordinary || wire$model %in% c("claude-haiku-5-5", "claude-sonnet-5-5"))
  gemini_batch <- batch && identical(wire$provider, "gemini") &&
    identical(wire$endpoint, "models.generate_content") &&
    (ordinary || wire$model %in% c("gemini-3.5-flash-lite", "gemini-3.8-flash"))
  policy <- wire$execution$cache_policy %||% "off"
  explicit <- identical(policy, "explicit")
  if (openai_batch || anthropic_batch || gemini_batch) {
    mechanism <- if (gemini_batch) "gemini.generate_content.response_json_schema" else
      if (openai_batch) "openai.responses.text.format" else "anthropic.messages.output_config.format"
    breakpoints <- wire$prompt$cache_breakpoints
    if (!identical(wire$prompt$structured_output, "native") ||
        !identical(wire$prompt$native_mechanism, mechanism) ||
        (!ordinary && (isTRUE(wire$prompt$advanced) || !is.null(wire$execution$tier) ||
                       !is.null(wire$execution$bulk_limits))) ||
        !(explicit && (if (gemini_batch) ordinary && length(breakpoints) == 1L else length(breakpoints) > 0L) ||
          identical(policy, "off") && is.null(breakpoints))) {
      prepared_preview_unsupported(paste(
        "Batch prepared preview requires native JSON Schema, no requested tier or bulk limits,",
        "and a built-in or simple template. Supply cache breakpoints only with explicit caching."
      ))
    }
    protocol <- if (gemini_batch) "gemini-developer-batch-preparation-v1" else
      if (openai_batch) "openai-native-batch-v1" else "anthropic-native-batch-v1"
    pin <- if (explicit || !openai_batch || is.null(batch_pin)) study_batch_backend_role else batch_pin
    ttl <- if (explicit && !gemini_batch) {
      if (openai_batch) "30m" else wire$prompt$anthropic_cache_ttl %||% "5m"
    }
  } else if (wire$schema_version != 4L || is.null(protocol) || !mode %in% c("live", "bulk_live")) {
    prepared_preview_unsupported(paste(
      "Prepared preview requires V4 rubric scoring on OpenAI Decisions, Gemini Decisions,",
      "or TypeSafe Jev in live or bulk-live mode, or a supported V3 native Batch route."
    ))
  } else {
    pin <- "prepared_preview_backend"
    breakpoints <- ttl <- NULL
  }
  list(item_id = unname(item_id), trait = trait, provider = wire$provider, endpoint = wire$endpoint,
       model = wire$model, mode = mode, wire_format = protocol, capture = wire$capture, pin = pin,
       cache_breakpoints = breakpoints, cache_ttl = ttl, rubric = wire$rubric,
       gemini_named_cache = gemini_batch && explicit,
       gemini_cache_ttl_seconds = wire$prompt$gemini_cache_ttl_seconds,
       grouping = wire$execution$grouping %||% "independent", groups = wire$execution$groups,
       max_traits = wire$execution$max_traits_per_request,
       question_grouping = wire$execution$request_grouping,
       explanations = isTRUE(wire$execution$explanations),
       output_order = wire$prompt$output_order %||% "together")
}

prepared_preview_unsupported <- function(message) {
  stop(errorCondition(message, class = "rubricllm_backend_command_error",
                      command = "templates preview", category = "unsupported_capability",
                      retryable = FALSE))
}

prepared_preview_backend_required <- function(pin) {
  prepared_preview_unsupported(paste0(
    "Use a reviewed JudgmentLLM console that supports prepared preview. See the `", pin,
    "` entry in `compatibility.json` or select a compatible console with `backend`."
  ))
}

check_prepared_preview_backend <- function(backend, pin, verify_identity = FALSE,
                                           observe_identity = FALSE, deadline = NULL) {
  identity <- NULL
  if (verify_identity) {
    identity <- installed_backend_identity(backend, deadline = deadline)
    pins <- unique(c(pin, study_batch_backend_role, managed_study_backend_roles))
    if (!any(vapply(pins, function(role) backend_identity_matches(identity, read_backend_pin(role)),
                    logical(1)))) prepared_preview_backend_required(pin)
  }
  help <- run_backend_process(
    backend$executable, c("templates", "preview", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "160"), timeout = 5, deadline = deadline
  )
  if (!identical(help$status, 0L) ||
      !grepl("(^|[[:space:]])--prepared([[:space:]]|$)", help$stdout)) {
    prepared_preview_backend_required(pin)
  }
  if (!verify_identity && observe_identity) identity <- installed_backend_identity(backend, deadline = deadline)
  invisible(identity)
}

prepared_preview_error <- function(command, status, error, selection) {
  hints <- c(
    not_found = "Check the item and trait IDs.",
    unsupported_capability = "Check the route and the reviewed prepared-preview installation.",
    validation = "Check the scoring configuration and protected template blocks. Try selecting one trait to narrow the report."
  )
  if (identical(selection$mode, "batch_native")) {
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
  optional <- intersect(names(data), "storage_estimate")
  if (!result_has_fields(data, c("prepared_request_preview_version", "availability", "requests", identity, optional)) ||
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

  # Read the rubric only for an exact response. Unavailable reports intentionally
  # do not disclose source or request membership.
  traits <- tryCatch({
    rubric <- if (is.character(selection$rubric)) {
      read_rubric(selection$rubric)
    } else rubric_from_wire(selection$rubric)
    stats::setNames(rubric$traits, vapply(rubric$traits, `[[`, "", "trait_id"))
  }, error = function(e) NULL)
  if (!length(traits)) return(NULL)
  selection$traits <- traits
  data$requests <- lapply(data$requests, read_prepared_entry, selection = selection)
  if (any(vapply(data$requests, is.null, logical(1))) ||
      anyDuplicated(vapply(data$requests, `[[`, "", "request_uid")) ||
      anyDuplicated(vapply(data$requests, `[[`, "", "attempt_id")) ||
      !valid_prepared_membership(data$requests, selection)) return(NULL)
  data
}

valid_prepared_membership <- function(requests, selection) {
  collect <- function(field) lapply(requests, function(request) vapply(request$tasks, `[[`, "", field))
  members <- collect("trait_id")
  traits <- unlist(members, use.names = FALSE)
  if (anyDuplicated(unlist(collect("task_id"), use.names = FALSE)) ||
      anyDuplicated(traits) || !all(traits %in% names(selection$traits))) return(FALSE)
  ids <- names(selection$traits)
  if (!identical(selection$mode, "batch_native")) {
    grouping <- selection$question_grouping
    if (is.null(grouping) || identical(grouping$mode, "single")) {
      if (any(lengths(members) != 1L)) return(FALSE)
    } else if (!is.null(grouping$max_questions_per_request) &&
               any(lengths(members) > as.numeric(grouping$max_questions_per_request))) return(FALSE)
    if (is.null(selection$trait)) return(setequal(traits, ids))
    return(selection$trait %in% traits)
  }
  groups <- switch(selection$grouping,
    independent = as.list(ids),
    grouped = if (is.null(selection$groups)) list(ids) else lapply(selection$groups, unlist),
    auto = {
      if (is.null(selection$max_traits)) return(FALSE)
      limit <- as.numeric(selection$max_traits)
      unname(split(ids, (seq_along(ids) - 1L) %/% limit))
    })
  if (!is.null(selection$trait)) {
    groups <- Filter(function(group) selection$trait %in% group, groups)
  }
  length(groups) == length(members) &&
    all(vapply(members, function(member) any(vapply(groups, identical, logical(1), member)), logical(1)))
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
  batch <- identical(selection$mode, "batch_native")
  explicit <- length(selection$cache_breakpoints) > 0L
  gemini_cache <- isTRUE(selection$gemini_named_cache)
  has_prompt_text <- "prompt_text" %in% names(entry)
  fields <- c("request_uid", "attempt_id", "tasks", "exemplar_ids", "prompt", "payload", "payload_text",
              "output_format", "decisions", "batch_member", "left_response_sha256", "right_response_sha256",
              if (batch || has_prompt_text) "prompt_text",
              if (gemini_cache) "gemini_named_cache" else if (explicit) "cache")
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
  if (batch) return(read_prepared_batch_entry(entry, selection))
  if (!identical(entry$output_format, "native_questions") || !is.null(entry$batch_member)) return(NULL)
  if (!is.null(entry[["prompt_text"]]) &&
      !prepared_bytes_match(entry[["prompt_text"]], entry$prompt)) return(NULL)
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
                                selection$provider) ||
      !all(vapply(partition$questions, function(question) {
        trait <- selection$traits[[question$trait_id]]
        if (is.null(trait)) return(FALSE)
        scale <- trait_coding(trait)
        identical(vapply(question$scale_mapping, `[[`, "", "label"), scale$label) &&
          all(vapply(question$scale_mapping, `[[`, numeric(1), "numeric_value") == scale$numeric_value)
      }, logical(1)))) return(NULL)
  # The prepared prompt artifact joins these already rendered strings with two LFs.
  instructions <- vapply(body[["questions"]], `[[`, "", "instructions")
  prompt <- paste(c(body[[input_field]], instructions), collapse = "\n\n")
  if (!prepared_bytes_match(prompt, entry$prompt)) return(NULL)
  entry
}

read_prepared_batch_entry <- function(entry, selection) {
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
  if (!object(body)) return(NULL)
  if (identical(selection$wire_format, "gemini-developer-batch-preparation-v1")) {
    if (isTRUE(selection$gemini_named_cache) &&
        !valid_gemini_cache_preview(entry$gemini_named_cache, selection, entry$prompt_text,
                                    selection$gemini_cache_ttl_seconds)) return(NULL)
    if ("cachedContent" %in% names(body)) return(NULL)
    messages <- body[["contents"]]
    if (!preview_array(messages, object) || length(messages) != 1L ||
        !setequal(names(messages[[1L]]), c("role", "parts")) ||
        !identical(messages[[1L]][["role"]], "user") ||
        !identical(messages[[1L]][["parts"]], list(list(text = entry$prompt_text)))) return(NULL)
    generation <- body[["generationConfig"]]
    if (!object(generation) ||
        !identical(generation[["responseMimeType"]], "application/json") ||
        !object(generation[["responseJsonSchema"]]) ||
        !valid_prepared_rubric_schema(generation[["responseJsonSchema"]], entry$tasks, selection) ||
        !prepared_batch_row_matches(entry, selection$wire_format)) return(NULL)
    entry$body <- body
    return(entry)
  }
  if (!identical(body[["model"]], selection$model)) return(NULL)
  anthropic <- identical(selection$wire_format, "anthropic-native-batch-v1")
  input <- body[[if (anthropic) "messages" else "input"]]
  if (!preview_array(input, object) || length(input) != 1L) return(NULL)
  message <- input[[1L]]
  content <- message[["content"]]
  explicit <- length(selection$cache_breakpoints) > 0L
  if (anthropic && !explicit && result_string(content)) {
    content <- list(list(type = "text", text = content))
  }
  block_type <- if (anthropic) "text" else "input_text"
  if (!identical(message[["role"]], "user") ||
      length(content) != 1L + length(selection$cache_breakpoints) ||
      !preview_array(content, function(block) {
        object(block) && identical(block[["type"]], block_type) && result_string(block[["text"]])
      })) return(NULL)
  input_text <- vapply(content, `[[`, "", "text")
  if (!identical(enc2utf8(entry$prompt_text), enc2utf8(paste0(input_text, collapse = "")))) return(NULL)
  output <- body[[if (anthropic) "output_config" else "text"]]
  if (!object(output)) return(NULL)
  format <- output[["format"]]
  if (!object(format) || !identical(format[["type"]], "json_schema") ||
      (!anthropic && !identical(format[["strict"]], TRUE)) || !object(format[["schema"]]) ||
      !valid_prepared_rubric_schema(format[["schema"]], entry$tasks, selection)) return(NULL)
  marker <- if (anthropic) "cache_control" else "prompt_cache_breakpoint"
  if (!anthropic && (explicit || isTRUE(selection$current_openai) || "prompt_cache_options" %in% names(body)) &&
      !identical(body[["prompt_cache_options"]], list(mode = "explicit"))) return(NULL)
  if (any(c("cache_control", marker) %in% names(body)) ||
      marker %in% names(content[[length(content)]])) return(NULL)
  if (explicit && !valid_prepared_cache(entry$cache, content, input_text, selection, anthropic)) return(NULL)
  if ((explicit || anthropic || isTRUE(selection$current_openai)) &&
      !prepared_batch_row_matches(entry, selection$wire_format)) return(NULL)
  entry$body <- body
  entry
}

prepared_batch_row_matches <- function(entry, protocol) {
  member <- entry$batch_member
  if (!result_sha256(member$member_key)) return(FALSE)
  row <- switch(protocol,
    "anthropic-native-batch-v1" = paste0(
      '{"custom_id":"', member$member_key, '","params":', entry$payload_text, '}'
    ),
    "openai-native-batch-v1" = paste0(
      '{"custom_id":"', member$member_key, '","method":"POST","url":"/v1/responses","body":',
      entry$payload_text, "}\n"
    ),
    "gemini-developer-batch-preparation-v1" = paste0(
      '{"key":"', member$member_key, '","request":', entry$payload_text, "}\n"
    )
  )
  prepared_bytes_match(row, list(sha256 = member$row_sha256, byte_length = member$row_bytes))
}

valid_prepared_cache <- function(cache, blocks, text, selection, anthropic) {
  fields <- c("version", "policy", "qualification", "effective_ttl", "provider_reference_tokens", "prefixes")
  minimum <- if (anthropic) 512L else 1024L
  if (!result_has_fields(cache, fields) || !identical(cache$version, 1L) ||
      !identical(cache$policy, "explicit") || !identical(cache$qualification, "offline_candidate") ||
      !identical(cache$effective_ttl, selection$cache_ttl) ||
      !identical(cache$provider_reference_tokens, minimum) ||
      length(cache$prefixes) != length(selection$cache_breakpoints) ||
      !preview_array(cache$prefixes, is.list)) return(FALSE)
  marker <- if (anthropic) "cache_control" else "prompt_cache_breakpoint"
  control <- if (anthropic) list(type = "ephemeral", ttl = selection$cache_ttl) else list(mode = "explicit")
  warnings <- c("unknown_tokens", "below_minimum", "near_minimum", "disagreement", "multiple_cohorts")
  for (i in seq_along(cache$prefixes)) {
    prefix <- cache$prefixes[[i]]
    selector <- selection$cache_breakpoints[[i]]
    expected <- c("marker", "prefix", "cohort_sha256", "matching_requests", "estimated_tokens", "warnings",
                  if ("wire_block_estimated_tokens" %in% names(prefix)) "wire_block_estimated_tokens")
    if (!result_has_fields(prefix, expected) ||
        !result_has_fields(prefix$marker, names(selector)) ||
        !identical(prefix$marker[names(selector)], selector) ||
        !result_sha256(prefix$cohort_sha256) ||
        !result_count(prefix$matching_requests) || !prefix$matching_requests %in% seq_len(64L) ||
        !(is.null(prefix$estimated_tokens) || result_count(prefix$estimated_tokens)) ||
        !(is.null(prefix$wire_block_estimated_tokens) || result_count(prefix$wire_block_estimated_tokens)) ||
        !preview_array(prefix$warnings, function(value) credential_choice(value, warnings)) ||
        !prepared_byte_commitment(prefix$prefix) ||
        !prepared_bytes_match(paste0(text[seq_len(i)], collapse = ""), prefix$prefix) ||
        !result_has_fields(blocks[[i]][[marker]], names(control)) ||
        !identical(blocks[[i]][[marker]][names(control)], control)) return(FALSE)
  }
  TRUE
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
