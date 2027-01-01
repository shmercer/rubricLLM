#' Construct an offline rubric-scoring configuration
#'
#' @param provider,endpoint,model Exact JudgmentLLM identifiers. Model IDs are
#'   open strings. JudgmentLLM validates the requested route and controls.
#' @param input A response CSV/JSONL path, or a named list with `path` and
#'   optional `format` (`"csv"` or `"jsonl"`) and `allow_empty_text` (logical).
#'   For supported live, managed or native Batch routes, pass a [rubric_responses()] object
#'   directly. Use that constructor to map the ID and text columns of a data frame.
#' @param rubric A [rubric_spec()] object or a JudgmentLLM rubric YAML/JSON path.
#' @param schema_version `3` for generative scoring, `4` for Decisions, or
#'   `2` for the synthetic native Batch fixture.
#' @param generation,execution,prompt Optional objects from the corresponding
#'   constructors. V3 requires `prompt`; V4 supplies a default question prompt.
#' @param exemplars An optional [rubric_exemplars()] object, an ordered list of
#'   [rubric_exemplar()] records, or a JudgmentLLM exemplar YAML/JSON path.
#' @param account_scope Optional nonsecret account label.
#' @param capture Optional `"full"` or `"minimal"` local evidence capture policy.
#' @param output_path Optional backend output path.
#' @param strict_capabilities Optional logical capability strictness.
#' @param probability_sum_tolerance Optional finite number in `[0, 1)`.
#' @param spec A `scoring_spec` object.
#' @return `scoring_spec()` and `read_scoring_spec()` return typed S3
#'   configurations. `scoring_json()` revalidates the configuration and
#'   returns one UTF-8 JSON document as a character string.
#' @details Write the JSON next to its relative source paths. JudgmentLLM
#'   resolves them relative to the configuration file. These functions perform
#'   offline shape checks. File contents, template semantics and route/feature
#'   admission are checked by JudgmentLLM. Optional arguments are omitted when
#'   unsupplied. Explicit `NULL` is allowed only for nullable wire fields and
#'   is omitted where the backend uses sparse serialization.
#'   `read_scoring_spec()` reads an explicitly versioned V3 or V4 rubric
#'   configuration without opening referenced files. Numeric inline exemplar
#'   scores become JudgmentLLM category strings. Rationales require strings.
#'   JSON syntax diagnostics omit source excerpts. Relative paths from an
#'   imported spec resolve against the source file's directory in R backend
#'   operations. JSON export keeps the path strings for use in that directory.
#'   With `rubric_responses` input, validation, planning and preview use a
#'   temporary JSONL snapshot. [prepare_scoring_batch()] keeps the snapshot in
#'   the new run directory. Only the ID and text columns enter either snapshot.
#'   For JSON export or to opt in to empty response text, use file input.
#' @seealso [generation_spec()], [scoring_coverage()]
#' @examples
#' spec <- scoring_spec("openai", "responses", "gpt-6-luna",
#'   input = "responses.jsonl", rubric = "rubric.json",
#'   generation = generation_spec(temperature = 0L, effort = "none"),
#'   prompt = prompt_spec(structured_output = "text"))
#' cat(scoring_json(spec))
#' @export
scoring_spec <- function(provider, endpoint, model, input, rubric, schema_version = 3L,
                         generation = NULL, execution = NULL, prompt = NULL,
                         exemplars = NULL, account_scope = NULL, capture = NULL,
                         output_path = NULL, strict_capabilities = NULL,
                         probability_sum_tolerance = NULL) {
  required <- list(schema_version = schema_version, provider = provider, endpoint = endpoint,
                   model = model, input = input, rubric = rubric)
  optional <- scoring_arguments(match.call(), environment())
  spec <- structure(c(required, optional[setdiff(names(optional), names(required))]),
                    class = "scoring_spec")
  scoring_wire(spec)
  spec
}

#' @rdname scoring_spec
#' @export
scoring_json <- function(spec) {
  wire <- scoring_wire(spec)
  if (inherits(wire$input, "rubric_responses")) {
    scoring_invalid("input", "requires a response file for scoring_json()")
  }
  rubric_encode_json(wire)
}

#' @rdname scoring_spec
#' @param path Path to a UTF-8 JudgmentLLM V3 or V4 rubric-scoring JSON file.
#' @export
read_scoring_spec <- function(path) {
  path <- normalizePath(scoring_value(path, "path", "path"), winslash = "/", mustWork = TRUE)
  document <- rubric_json_read(rubric_read_text(path, "Scoring configuration"), redact_errors = TRUE)
  spec <- scoring_from_document(document)
  attr(spec, "config_dir") <- dirname(path)
  spec
}

#' Construct typed scoring controls
#'
#' @param temperature,top_p Optional finite sampling controls. Temperature is
#'   nonnegative and top-p is in `[0, 1]`. Use `0L` for JSON integer zero and
#'   `0` for JSON floating-point zero. `NULL` leaves the control unset.
#' @param max_output_tokens Optional positive whole-number output cap.
#' @param effort,mode For `generation_spec()`, the optional reasoning effort
#'   and mode. `"none"` is an explicit effort where supported. `NULL` leaves
#'   effort unset. For Gemini Developer native Batch on the reviewed build,
#'   Flash-Lite accepts `"minimal"`, `"low"`, `"medium"` and `"high"`.
#'   Flash accepts `"low"`, `"medium"` and `"high"`. Leave `mode` unset for
#'   these Gemini settings. For `execution_spec()`, `mode` is `"live"`,
#'   `"bulk_live"` or, for V2 mock and V3, `"batch_native"`.
#' @param grouping,groups,max_traits_per_request V3 grouping (`"independent"`,
#'   `"grouped"`, or `"auto"`), optional ordered list of character vectors of
#'   trait IDs, and optional positive whole-number trait limit. Fixed groups
#'   require `grouping = "grouped"`.
#' @param request_grouping V4 named list with `mode` (`"single"` or `"auto"`),
#'   optional `grouping_version = 1`, and `max_questions_per_request` (required
#'   for auto; fixed at 1 for single).
#' @param explanations Optional logical. V4 permits only `FALSE`.
#' @param tier Optional requested service tier string. JudgmentLLM checks scope.
#' @param concurrency Optional positive whole-number concurrency.
#'   For managed Anthropic Messages Batch, this limits outstanding original
#'   jobs in the saved run. Omitting it uses one outstanding job.
#' @param bulk_limits Optional named list with `requests_per_minute` and
#'   `tokens_per_minute` (positive whole numbers or `NULL`). Supply the block
#'   only in `"bulk_live"` mode. JudgmentLLM checks route-specific limits.
#' @param cache_policy Optional `"off"` or V3 `"explicit"` where the installed
#'   JudgmentLLM route supports it. New runs use `"off"` by default.
#' @param preset,file Optional V3 preset name from [list_prompt_presets()]
#'   or a custom template file path. JudgmentLLM checks preset applicability.
#'   Supply at most one source. In V4, `file` supplies the question template.
#' @param advanced Optional logical. `TRUE` requires a custom template file.
#' @param limits Optional named list of positive whole-number limits for
#'   `max_source_bytes`, `max_ast_nodes`, `max_ast_depth`, `max_loop_iterations`,
#'   and `max_output_bytes`.
#' @param structured_output,native_mechanism V3 output (`"auto"`, `"text"`,
#'   or `"native"`) and optional mechanism ID. Explicit native output uses
#'   the route default where the current manifest defines one. Pass a
#'   compatible mechanism explicitly for an auto or native route without a
#'   default. See [scoring_coverage()] for route and format constraints.
#' @param output_order V3 `"together"`, `"scores_first"`, or
#'   `"explanations_first"`. The latter two require explanations.
#' @param cache_breakpoints V3 ordered list of one to four named lists with an
#'   `after` selector (`"assessment"`, `"exemplar"`, `"output_instructions"`).
#'   Only `"exemplar"` needs an `exemplar_id`.
#' @param gemini_cache_ttl_seconds Optional positive whole seconds for explicit
#'   Gemini Developer GenerateContent caching on a supported route.
#' @param gemini_cache_max_creates Optional positive integer limit on named
#'   cache creation attempts in one saved Gemini Developer GenerateContent run.
#'   Counts all prefix cohorts and resource generations, including unresolved
#'   and rejected attempts.
#' @param anthropic_cache_ttl Optional V3 lifetime, `"5m"` or `"1h"`, for
#'   explicit-cache Anthropic Messages on supported execution routes. Omit to use
#'   JudgmentLLM's default. Previewing sends no requests.
#' @param output_instructions Optional V4 nonblank replacement text, preserved
#'   verbatim. `NULL` uses the backend default.
#' @param exemplar_ids_by_trait V4 named list of ordered exemplar ID vectors.
#'   Use `character()` for an explicit empty selection on a trait. Supply the
#'   selection here or in [rubric_exemplars()].
#' @param exemplar_projection Optional V3 `"request_traits"` for cache-off
#'   native rubric Batch. Keeps the authored examples and exposes only scores
#'   and rationales for the traits scored by each physical request.
#' @return Typed S3 lists for [scoring_spec()].
#' @export
generation_spec <- function(temperature = NULL, top_p = NULL, max_output_tokens = NULL,
                            effort = NULL, mode = NULL) {
  fields <- scoring_arguments(match.call(), environment())
  reasoning <- intersect(c("effort", "mode"), names(fields))
  controls <- fields[setdiff(names(fields), reasoning)]
  if (length(reasoning)) {
    controls$reasoning <- fields[reasoning]
  }
  scoring_section(controls, "generation", generation_wire)
}

#' @rdname generation_spec
#' @export
execution_spec <- function(mode = NULL, grouping = NULL, groups = NULL,
                           max_traits_per_request = NULL, explanations = NULL,
                           cache_policy = NULL, tier = NULL, concurrency = NULL,
                           bulk_limits = NULL, request_grouping = NULL) {
  scoring_section(scoring_arguments(match.call(), environment()), "execution", execution_wire)
}

#' @rdname generation_spec
#' @export
prompt_spec <- function(preset = NULL, file = NULL, advanced = NULL, limits = NULL,
                        output_order = NULL, structured_output = NULL, native_mechanism = NULL,
                        cache_breakpoints = NULL, exemplar_ids_by_trait = NULL,
                        output_instructions = NULL, anthropic_cache_ttl = NULL,
                        gemini_cache_ttl_seconds = NULL, gemini_cache_max_creates = NULL,
                        exemplar_projection = NULL) {
  scoring_section(scoring_arguments(match.call(), environment()), "prompt", prompt_wire)
}

# Only arguments supplied by the caller enter the configuration.
scoring_arguments <- function(call, frame) {
  mget(as.character(names(as.list(call)[-1L])), envir = frame, inherits = FALSE)
}

scoring_section <- function(fields, name, validate) {
  validate(fields)
  structure(fields, class = paste0("rubricllm_", name, "_spec"))
}

scoring_wire <- function(spec, rebase = FALSE) {
  if (!inherits(spec, "scoring_spec")) {
    stop("`spec` must be a scoring_spec object.", call. = FALSE)
  }
  config_dir <- attr(spec, "config_dir", exact = TRUE)
  spec <- unclass(spec)
  rubric_fields(spec, c("schema_version", "provider", "endpoint", "model", "input", "rubric"),
                c("generation", "execution", "prompt", "exemplars", "account_scope", "capture",
                  "output_path", "strict_capabilities", "probability_sum_tolerance"), "Scoring spec")
  version <- spec[["schema_version"]]
  if (!scoring_number(version) || !version %in% c(2, 3, 4)) {
    scoring_invalid("schema_version", "must be 2, 3 or 4")
  }
  section <- function(name, validate) {
    if (!name %in% names(spec)) return(NULL)
    value <- spec[[name]]
    if (is.null(value) && name == "generation") return(NULL)
    if (!inherits(value, paste0("rubricllm_", name, "_spec"))) {
      scoring_invalid(name, sprintf("must come from %s_spec()", name))
    }
    validate(unclass(value))
  }
  generation <- section("generation", generation_wire)
  execution <- section("execution", execution_wire)
  prompt <- section("prompt", prompt_wire)
  if (version == 3L && identical(prompt$structured_output, "native") &&
      is.null(prompt$native_mechanism)) {
    prompt$native_mechanism <- judgment_native_output_default(spec$provider, spec$endpoint, execution$mode)
  }
  if (version == 2 && (!identical(spec$provider, "mock") ||
                       !identical(spec$endpoint, "synthetic") ||
                       any(c("prompt", "generation", "account_scope") %in% names(spec)))) {
    batch_unsupported("V2 scoring is limited to mock/synthetic native Batch with its built-in prompt and generation settings.")
  }
  scoring_version_rules(version, generation, execution, prompt, names(spec[["prompt"]]))

  rubric <- spec[["rubric"]]
  rubric <- if (inherits(rubric, "rubric_spec")) {
    rubric_to_wire(validate_rubric_object(rubric))
  } else scoring_value(rubric, "path", "rubric")
  route <- scoring_fields(spec[c("provider", "endpoint", "model")], "",
                          list(provider = "id", endpoint = "id", model = "id"))
  if (!is.null(prompt$anthropic_cache_ttl) &&
      !(identical(route$provider, "anthropic") && identical(route$endpoint, "messages") &&
        credential_choice(execution$mode, c("live", "bulk_live", "batch_native")) &&
        identical(execution$cache_policy, "explicit") &&
        identical(prompt$native_mechanism, "anthropic.messages.output_config.format") &&
        length(prompt$cache_breakpoints))) {
    scoring_invalid("prompt.anthropic_cache_ttl", "requires explicit Anthropic Messages with cache breakpoints")
  }
  gemini_cache_fields <- Filter(function(field) !is.null(prompt[[field]]),
                                c("gemini_cache_ttl_seconds", "gemini_cache_max_creates"))
  if (length(gemini_cache_fields) &&
      !(identical(route$provider, "gemini") && identical(route$endpoint, "models.generate_content") &&
        identical(execution$cache_policy, "explicit"))) {
    scoring_invalid(paste0("prompt.", gemini_cache_fields[[1L]]),
                    "requires explicit Gemini Developer GenerateContent caching")
  }
  input <- scoring_input(spec[["input"]], route, execution$mode)
  wire <- c(list(schema_version = as.integer(version), task_kind = "rubric",
                 input = input, rubric = rubric), route)

  if ("exemplars" %in% names(spec)) {
    examples <- spec[["exemplars"]]
    if (inherits(examples, "rubric_exemplars")) {
      rubric_fields(examples, c("exemplars", "exemplar_ids_by_trait"), character(), "Exemplars")
      selection <- examples[["exemplar_ids_by_trait"]]
      if (!is.list(selection)) scoring_invalid("exemplar_ids_by_trait", "must be a named list")
      if (length(selection)) {
        if (version != 4 || "exemplar_ids_by_trait" %in% names(prompt)) {
          scoring_invalid("exemplar_ids_by_trait", "must have one source and requires Decisions")
        }
        prompt$exemplar_ids_by_trait <- scoring_selection(selection)
      }
      examples <- examples[["exemplars"]]
    }
    wire$exemplars <- scoring_exemplars(examples)
  }
  wire$generation <- if (length(generation)) generation
  wire$execution <- execution
  wire$prompt <- prompt
  if ("probability_sum_tolerance" %in% names(spec)) {
    wire$normalization <- scoring_fields(spec["probability_sum_tolerance"], "normalization",
                                          list(probability_sum_tolerance = "tolerance"))
  }
  controls <- list(account_scope = "?id", capture = c("full", "minimal"), output_path = "path",
                   strict_capabilities = "bool")
  wire <- c(wire, scoring_fields(spec[intersect(names(controls), names(spec))], "", controls,
                                  sparse = "account_scope"))
  if (rebase) scoring_rebase_paths(wire, if (is.null(config_dir)) getwd() else config_dir) else wire
}

scoring_version_rules <- function(version, generation, execution, prompt, prompt_fields) {
  if (!is.null(prompt$exemplar_projection) && (
      version != 3 || !identical(execution$mode, "batch_native") ||
      !identical(prompt$structured_output, "native") ||
      ("cache_policy" %in% names(execution) && !identical(execution$cache_policy, "off")))) {
    scoring_invalid("prompt.exemplar_projection", "requires cache-off V3 native rubric Batch")
  }
  if (version == 2) {
    if (!identical(execution$mode, "batch_native") ||
        !all(names(execution) %in% c("mode", "grouping", "explanations", "cache_policy")) ||
        ("cache_policy" %in% names(execution) && !identical(execution$cache_policy, "off"))) {
      batch_unsupported("V2 mock Batch supports grouping, explanations and cache off.")
    }
  } else if (version == 3) {
    if (is.null(prompt)) scoring_invalid("prompt", "is required for V3 generative scoring")
    if ("request_grouping" %in% names(execution) ||
        any(c("exemplar_ids_by_trait", "output_instructions") %in% prompt_fields)) {
      scoring_invalid("spec", "V4 question controls require schema_version = 4")
    }
    if (!identical(prompt$structured_output, "text") && is.null(prompt$native_mechanism)) {
      scoring_invalid("prompt.native_mechanism", "is required for auto or native output")
    }
    if (!is.null(prompt$output_order) && prompt$output_order != "together" &&
        !isTRUE(execution$explanations)) {
      scoring_invalid("prompt.output_order", "requires explanations for a nondefault order")
    }
  } else {
    if (length(generation) || any(c("grouping", "groups", "max_traits_per_request") %in% names(execution)) ||
        any(c("preset", "output_order", "structured_output", "native_mechanism", "cache_breakpoints",
              "anthropic_cache_ttl", "gemini_cache_ttl_seconds", "gemini_cache_max_creates") %in% prompt_fields)) {
      scoring_invalid("spec", "generative controls require schema_version = 3")
    }
    if (identical(execution$mode, "batch_native") || isTRUE(execution$explanations) ||
        ("cache_policy" %in% names(execution) && !identical(execution$cache_policy, "off"))) {
      scoring_invalid("execution", "Decisions requires live or bulk_live, explanations FALSE and cache off")
    }
    if (!is.null(execution$tier)) scoring_value(execution$tier, "id", "execution.tier")
  }
}

scoring_exemplars <- function(x) {
  if (is.character(x)) return(scoring_value(x, "path", "exemplars"))
  assessment_objects(x, "rubric_exemplar", "exemplars")
  lapply(unname(x), function(example) {
    rubric_fields(example, c("exemplar_id", "text", "scores", "rationales"), "metadata", "Exemplar")
    record <- do.call(rubric_exemplar, unclass(example))
    wire <- list(schema_version = 1L, exemplar_id = record$exemplar_id, text = record$text,
                 scores = scoring_map(as.list(record$scores)), rationales = scoring_map(as.list(record$rationales)))
    if ("metadata" %in% names(record)) {
      wire$metadata <- exemplar_json_value(record$metadata, "exemplar.metadata", encode = TRUE)
    }
    wire
  })
}
