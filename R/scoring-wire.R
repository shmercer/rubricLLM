# Schema checks shared by constructors and serialization of edited objects.
scoring_invalid <- function(field, message) {
  stop(sprintf("`%s` %s.", field, message), call. = FALSE)
}

scoring_map <- function(x) {
  if (!length(x)) names(x) <- character()
  x
}

scoring_number <- function(x) {
  (is.vector(x, "integer") || is.vector(x, "double")) && length(x) == 1L && is.finite(x)
}

scoring_value <- function(x, rule, field) {
  nullable <- startsWith(rule[[1L]], "?")
  if (nullable && is.null(x)) return(NULL)
  if (nullable) rule[[1L]] <- substring(rule[[1L]], 2L)
  rule <- rule[nzchar(rule)]
  if (length(rule) > 1L) {
    value <- assessment_text(x, field, 1L)
    if (!value %in% rule) scoring_invalid(field, paste("must be one of", paste(rule, collapse = ", ")))
    return(unname(value))
  }
  switch(rule,
    id = unname(assessment_text(x, field, 1L, "id")),
    text = unname(assessment_text(x, field, 1L)),
    path = , nonblank = {
      value <- unname(assessment_text(x, field, 1L))
      if (grepl(paste0("\\A", assessment_whitespace, "*\\z"), value, perl = TRUE)) {
        scoring_invalid(field, "must be nonblank")
      }
      value
    },
    bool = {
      if (!is.vector(x, "logical") || length(x) != 1L || is.na(x)) {
        scoring_invalid(field, "must be TRUE or FALSE")
      }
      unname(x)
    },
    positive = {
      if (inherits(x, "rubric_number_token")) {
        token <- scoring_number_token(x, field)
        if (!grepl("^[0-9]+$", token)) scoring_invalid(field, "must be a positive integer")
        x <- as.numeric(token)
      }
      if (!scoring_number(x) || x < 1 || x != trunc(x) || x > 2^53 - 1) {
        scoring_invalid(field, "must be a positive whole number within R's exact integer range")
      }
      rubric_token(sprintf("%.0f", x))
    },
    temperature = , top_p = , tolerance = {
      token <- if (inherits(x, "rubric_number_token")) scoring_number_token(x, field)
      if (!is.null(token)) x <- as.numeric(token)
      if (!scoring_number(x) || x < 0 || (rule == "top_p" && x > 1) ||
          (rule == "tolerance" && x >= 1)) {
        bound <- switch(rule, temperature = "nonnegative", top_p = "in [0, 1]", tolerance = "in [0, 1)")
        scoring_invalid(field, paste("must be a finite number", bound))
      }
      if (!is.null(token)) return(rubric_token(token))
      scoring_number_wire(x)
    },
    stop("Unknown scoring field rule.", call. = FALSE)
  )
}

scoring_number_wire <- function(x) {
  if (is.integer(x)) return(rubric_token(as.character(x)))
  if (x == 0 && 1 / x < 0) return(rubric_token("-0.0"))
  rubric_token(rubric_number_text(x))
}

scoring_number_token <- function(x, field) {
  token <- assessment_text(unclass(x), field, 1L)
  if (!grepl(rubric_decimal_pattern, token, perl = TRUE)) {
    scoring_invalid(field, "must be a JSON number")
  }
  token
}

scoring_keys <- function(x, field, allowed, required = character()) {
  if (!is.vector(x, "list")) scoring_invalid(field, "must be a named list")
  x <- scoring_map(x)
  rubric_fields(x, required, setdiff(allowed, required), field)
  x
}

scoring_fields <- function(x, field, rules, required = character(), sparse = character(),
                           nested = list()) {
  x <- scoring_keys(x, field, c(names(rules), names(nested)), required)
  for (key in names(x)) {
    path <- if (nzchar(field)) paste(field, key, sep = ".") else key
    parse <- nested[[key]]
    value <- if (is.null(parse)) scoring_value(x[[key]], rules[[key]], path) else parse(x[[key]])
    if (is.null(value) && key %in% sparse) x[[key]] <- NULL else x[key] <- list(value)
  }
  x
}

generation_wire <- function(x) {
  reasoning <- function(value) {
    if (is.null(value)) return(NULL)
    fields <- scoring_fields(value, "generation.reasoning",
                             list(effort = c("?", "none", "minimal", "low", "medium", "high", "xhigh", "max"),
                                  mode = c("?", "standard", "pro", "adaptive", "disabled", "between_tools")),
                             sparse = c("effort", "mode"))
    if (length(fields)) fields
  }
  scoring_fields(x, "generation", list(temperature = "?temperature", top_p = "?top_p",
                                        max_output_tokens = "?positive"),
                 sparse = c("temperature", "top_p", "max_output_tokens", "reasoning"),
                 nested = list(reasoning = reasoning))
}

execution_wire <- function(x) {
  groups <- function(value) {
    if (is.null(value)) return(NULL)
    rubric_sequence(value, "execution.groups")
    parsed <- lapply(value, scoring_ids, field = "execution.groups", minimum = 1L)
    if (!length(parsed)) scoring_invalid("execution.groups", "must contain at least one group")
    assessment_unique(unlist(parsed, use.names = FALSE), "execution.groups trait IDs")
    parsed
  }
  bulk_limits <- function(value) {
    if (is.null(value)) return(NULL)
    scoring_fields(value, "execution.bulk_limits",
                   list(requests_per_minute = "?positive", tokens_per_minute = "?positive"),
                   sparse = c("requests_per_minute", "tokens_per_minute"))
  }
  wire <- scoring_fields(x, "execution", list(mode = c("live", "bulk_live", "batch_native"),
                         grouping = c("independent", "grouped", "auto"), max_traits_per_request = "?positive",
                         explanations = "bool", cache_policy = c("?", "off", "explicit"),
                         tier = "?text", concurrency = "positive"), sparse = "bulk_limits",
                         nested = list(groups = groups, bulk_limits = bulk_limits,
                                       request_grouping = scoring_request_grouping))
  if (!is.null(wire$groups) && !identical(wire$grouping, "grouped")) {
    scoring_invalid("execution.groups", "requires grouping = 'grouped'")
  }
  if (!is.null(wire$bulk_limits) && !identical(wire$mode, "bulk_live")) {
    scoring_invalid("execution.bulk_limits", "requires mode = 'bulk_live'")
  }
  wire
}

scoring_request_grouping <- function(x) {
  field <- "execution.request_grouping"
  wire <- scoring_fields(x, field,
                         list(mode = c("single", "auto"), grouping_version = "positive",
                              max_questions_per_request = "positive"), required = "mode")
  if (!is.null(wire$grouping_version) && !identical(wire$grouping_version, rubric_token("1"))) {
    scoring_invalid(paste0(field, ".grouping_version"), "must be 1")
  }
  max_questions <- wire$max_questions_per_request
  if (wire$mode == "auto" && is.null(max_questions)) {
    scoring_invalid(paste0(field, ".max_questions_per_request"), "is required for auto")
  }
  if (wire$mode == "single" && !is.null(max_questions) && !identical(max_questions, rubric_token("1"))) {
    scoring_invalid(paste0(field, ".max_questions_per_request"), "must be 1 for single")
  }
  wire
}

prompt_wire <- function(x) {
  mechanisms <- c("?", "openai.responses.text.format", "openai.chat.response_format",
                  "anthropic.messages.output_config.format", "gemini.generate_content.response_schema",
                  "gemini.generate_content.response_json_schema", "vertex.generate_content.response_schema",
                  "vertex.generate_content.response_json_schema", "together.chat.response_format",
                  "ollama.chat.format")
  limits <- function(value) {
    scoring_fields(value, "prompt.limits", list(max_source_bytes = "positive", max_ast_nodes = "positive",
                   max_ast_depth = "positive", max_loop_iterations = "positive", max_output_bytes = "positive"))
  }
  wire <- scoring_fields(x, "prompt", list(preset = "?id",
                         file = "?path", advanced = "bool",
                         output_order = c("together", "scores_first", "explanations_first"),
                         structured_output = c("auto", "native", "text"), native_mechanism = mechanisms,
                         output_instructions = "?nonblank", anthropic_cache_ttl = c("?", "5m", "1h"),
                         gemini_cache_ttl_seconds = "?positive", gemini_cache_max_creates = "?positive",
                         exemplar_projection = "?id"),
                         sparse = c("output_instructions", "cache_breakpoints", "anthropic_cache_ttl",
                                    "gemini_cache_ttl_seconds", "gemini_cache_max_creates",
                                    "exemplar_projection"),
                         nested = list(limits = limits, cache_breakpoints = scoring_breakpoints,
                                       exemplar_ids_by_trait = scoring_selection))
  if (!is.null(wire$preset) && !is.null(wire$file)) {
    scoring_invalid("prompt", "requires at most one preset or file")
  }
  if (isTRUE(wire$advanced) && is.null(wire$file)) scoring_invalid("prompt.advanced", "requires prompt.file")
  if (!is.null(wire$exemplar_projection) && !identical(wire$exemplar_projection, "request_traits")) {
    scoring_invalid("prompt.exemplar_projection", "must be request_traits")
  }
  wire
}

scoring_breakpoints <- function(x) {
  if (is.null(x)) return(NULL)
  rubric_sequence(x, "prompt.cache_breakpoints")
  if (!length(x) || length(x) > 4L) scoring_invalid("prompt.cache_breakpoints", "requires one to four selectors")
  points <- lapply(x, function(point) {
    wire <- scoring_fields(point, "prompt.cache_breakpoints", list(after = c("assessment", "exemplar",
                         "output_instructions"), exemplar_id = "?id"), required = "after", sparse = "exemplar_id")
    if ((wire$after == "exemplar") != !is.null(wire$exemplar_id)) {
      scoring_invalid("prompt.cache_breakpoints", "requires exemplar_id only for an exemplar selector")
    }
    wire
  })
  keys <- vapply(points, function(point) paste(point$after, point$exemplar_id), character(1))
  assessment_unique(keys, "prompt.cache_breakpoints selectors")
  points
}

scoring_selection <- function(x) {
  if (!is.vector(x, "list")) scoring_invalid("prompt.exemplar_ids_by_trait", "must be a named list")
  keys <- assessment_keys(x, "prompt.exemplar_ids_by_trait")
  result <- lapply(x, scoring_ids, field = "prompt.exemplar_ids_by_trait", minimum = 0L)
  names(result) <- keys
  result
}

scoring_ids <- function(x, field, minimum) {
  ids <- assessment_text(x, field, kind = "id")
  if (length(ids) < minimum) scoring_invalid(field, "requires at least one ID per entry")
  assessment_unique(ids, field)
  as.list(unname(ids))
}
