generative_spec <- function(...) {
  scoring_spec("openai", "responses", "gpt-6-luna", "responses.jsonl", "rubric.json", ...)
}

decisions_spec <- function(...) {
  scoring_spec("mock", "synthetic", "offline", "responses.jsonl", "rubric.json", 4, ...)
}

scoring_document <- function(spec) jsonlite::parse_json(scoring_json(spec))

test_that("generative JSON preserves requested shape and numeric representations", {
  prompt <- prompt_spec(structured_output = "text", file = NULL, native_mechanism = NULL)
  result <- generative_spec(generation = generation_spec(temperature = 0L, top_p = 0,
                              max_output_tokens = 256, effort = "none", mode = "standard"),
                            execution = execution_spec(explanations = FALSE, tier = NULL),
                            prompt = prompt, strict_capabilities = FALSE)
  wire <- scoring_document(result)
  expect_identical(wire$schema_version, 3L)
  expect_identical(wire$task_kind, "rubric")
  expect_identical(wire$generation$temperature, 0L)
  expect_type(wire$generation$top_p, "double")
  expect_identical(wire$generation$top_p, 0)
  expect_identical(wire$generation$max_output_tokens, 256L)
  expect_identical(wire$generation$reasoning, list(effort = "none", mode = "standard"))
  expect_identical(wire$execution, list(explanations = FALSE, tier = NULL))
  expect_identical(wire$prompt, list(file = NULL, structured_output = "text", native_mechanism = NULL))
  expect_false(wire$strict_capabilities)
  expect_false(any(c("capture", "account_scope") %in% names(wire)))

  precision <- generative_spec(prompt = prompt, generation = generation_spec(top_p = 0.12345678901234567))
  expect_identical(scoring_document(precision)$generation$top_p, 0.12345678901234567)
})

test_that("sparse generation equivalence and explicit default intent are field specific", {
  prompt <- prompt_spec(structured_output = "text")
  omitted <- scoring_json(generative_spec(prompt = prompt))
  for (generation in list(NULL, generation_spec(), generation_spec(temperature = NULL,
                            top_p = NULL, max_output_tokens = NULL, effort = NULL, mode = NULL))) {
    expect_identical(scoring_json(generative_spec(prompt = prompt, generation = generation,
                                                   account_scope = NULL)), omitted)
  }
  expect_false("mode" %in% names(scoring_document(generative_spec(prompt = prompt))$execution))
  explicit <- generative_spec(prompt = prompt, execution = execution_spec(
                              mode = "live", grouping = "independent", cache_policy = NULL,
                              groups = NULL, bulk_limits = NULL))
  expect_identical(scoring_document(explicit)$execution,
                   list(mode = "live", grouping = "independent", groups = NULL, cache_policy = NULL))
  bulk <- generative_spec(prompt = prompt, execution = execution_spec(
    mode = "bulk_live", bulk_limits = list(requests_per_minute = 60, tokens_per_minute = NULL)))
  expect_identical(scoring_document(bulk)$execution$bulk_limits, list(requests_per_minute = 60L))
})

test_that("Decisions retain named arrays, explicit false and literal instructions", {
  rubric <- rubric_spec("001", "Writing", list(
    rubric_trait("02", "Organization", "", c(Low = 0, High = 3)),
    rubric_trait("01", "Evidence", "", c(Low = 0, High = 5))
  ))
  first <- rubric_exemplar("007", "Example A", scores = c("02" = "High"))
  second <- rubric_exemplar("002", "Example B", rationales = c("02" = "A comment."))
  examples <- rubric_exemplars(list(first, second), rubric,
                              exemplar_ids_by_trait = list("02" = c("002", "007"), "01" = character()))
  instructions <- "  Read this.\nScore caf\u00e9. {{ literal }}\n"
  spec <- scoring_spec("mock", "synthetic", "offline", "responses.jsonl", rubric, 4,
    exemplars = examples, generation = generation_spec(effort = NULL),
    execution = execution_spec(explanations = FALSE,
                               request_grouping = list(mode = "auto", max_questions_per_request = 1)),
    prompt = prompt_spec(output_instructions = instructions), probability_sum_tolerance = 0)
  json <- scoring_json(spec)
  wire <- scoring_document(spec)
  expect_identical(wire$schema_version, 4L)
  expect_false("generation" %in% names(wire))
  expect_identical(wire$execution,
                   list(explanations = FALSE, request_grouping = list(mode = "auto", max_questions_per_request = 1L)))
  expect_identical(wire$prompt$output_instructions, instructions)
  expect_identical(wire$prompt$exemplar_ids_by_trait, list("02" = list("002", "007"), "01" = list()))
  expect_match(json, '"01": []', fixed = TRUE)
  expect_match(json, '"rationales": {}', fixed = TRUE)
  expect_identical(vapply(wire$exemplars, "[[", "", "exemplar_id"), c("007", "002"))
  expect_identical(wire$normalization$probability_sum_tolerance, 0)
  expect_false("prompt" %in% names(scoring_document(decisions_spec())))
  expect_false("output_instructions" %in% names(scoring_document(
    decisions_spec(prompt = prompt_spec(output_instructions = NULL)))$prompt))
  expect_error(scoring_spec("mock", "synthetic", "offline", "responses.jsonl", rubric, 4,
    exemplars = examples, prompt = prompt_spec(exemplar_ids_by_trait = list("02" = "007"))),
    "must have one source")
})

test_that("group and breakpoint arrays retain order and singleton arrays", {
  spec <- generative_spec(
    execution = execution_spec(grouping = "grouped", groups = list(c("03", "01"), "02")),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format",
                         cache_breakpoints = list(list(after = "assessment"),
                                                   list(after = "exemplar", exemplar_id = "001"))))
  wire <- scoring_document(spec)
  expect_identical(wire$execution$groups, list(list("03", "01"), list("02")))
  expect_identical(wire$prompt$cache_breakpoints,
                   list(list(after = "assessment"), list(after = "exemplar", exemplar_id = "001")))
})

test_that("malformed or mixed-version settings fail before serialization", {
  for (bad in list(TRUE, "0", NA_real_, Inf, c(0, 1))) {
    expect_error(generation_spec(temperature = bad), "temperature")
  }
  expect_error(generation_spec(top_p = 1.1), "top_p")
  expect_error(generation_spec(max_output_tokens = 0), "max_output_tokens")
  expect_error(generation_spec(max_output_tokens = 1.2), "max_output_tokens")
  expect_error(generation_spec(effort = "medium-ish"), "reasoning.effort")
  expect_error(execution_spec(bulk_limits = list()), "requires mode")
  expect_error(execution_spec(groups = list("01")), "requires grouping")
  expect_error(execution_spec(grouping = "grouped", groups = list("01", "01")), "unique")
  expect_error(execution_spec(cache_policy = "auto"), "cache_policy")
  expect_error(execution_spec(request_grouping = list(mode = "auto")), "required for auto")
  expect_error(execution_spec(request_grouping = list(mode = "single", max_questions_per_request = 2)),
               "must be 1 for single")
  expect_error(execution_spec(request_grouping = list(mode = "single", grouping_version = 2)), "must be 1")
  expect_error(prompt_spec(output_instructions = "\u00a0"), "nonblank")
  expect_error(prompt_spec(advanced = TRUE), "requires prompt.file")
  expect_error(prompt_spec(file = "template.txt", preset = "rubric_scores_only"), "at most one")
  expect_error(prompt_spec(cache_breakpoints = list(list(after = "exemplar"))), "requires exemplar_id")
  expect_error(generative_spec(prompt = prompt_spec()), "native_mechanism")
  expect_error(generative_spec(prompt = prompt_spec(structured_output = "text", output_instructions = NULL)),
               "V4 question controls")
  expect_error(generative_spec(prompt = prompt_spec(structured_output = "text", output_order = "scores_first")),
               "requires explanations")
  expect_error(decisions_spec(generation = generation_spec(temperature = 0)), "generative controls")
  expect_error(decisions_spec(execution = execution_spec(grouping = "independent")), "generative controls")
  expect_error(decisions_spec(prompt = prompt_spec(cache_breakpoints = NULL)), "generative controls")
  expect_error(decisions_spec(execution = execution_spec(mode = "batch_native")), "Decisions requires")
  expect_error(decisions_spec(execution = execution_spec(cache_policy = NULL)), "Decisions requires")
  expect_error(decisions_spec(execution = execution_spec(explanations = TRUE)), "Decisions requires")
  expect_error(decisions_spec(prompt = list(raw = "value")), "must come from prompt_spec")
  changed <- generative_spec(prompt = prompt_spec(structured_output = "text"))
  changed$prompt$provider_json <- list(foo = "bar")
  expect_error(scoring_json(changed), "Unknown fields: provider_json")
  changed$prompt$provider_json <- NULL
  changed$prompt$advanced <- 0
  expect_error(scoring_json(changed), "prompt.advanced")
})

test_that("coverage marks mapped wire paths for both schemas and keeps evidence separate", {
  limits <- list(max_source_bytes = 1000L, max_ast_nodes = 50L, max_ast_depth = 8L,
                 max_loop_iterations = 100L, max_output_bytes = 10000L)
  input <- list(path = "responses.jsonl", format = "jsonl", allow_empty_text = FALSE)
  v3 <- scoring_document(scoring_spec("openai", "responses", "gpt-6-luna", input, "rubric.json",
    generation = generation_spec(0L, 0, 512L, "none", "standard"),
    execution = execution_spec(mode = "bulk_live", grouping = "grouped", groups = list("01"),
      max_traits_per_request = 1, explanations = TRUE, tier = "default", concurrency = 1L,
      cache_policy = "explicit", bulk_limits = list(requests_per_minute = 1L, tokens_per_minute = 2L)),
    prompt = prompt_spec(file = "p.txt", advanced = FALSE, limits = limits, output_order = "explanations_first",
      structured_output = "native", native_mechanism = "openai.responses.text.format",
      cache_breakpoints = list(list(after = "exemplar", exemplar_id = "a"))),
    exemplars = "examples.json", account_scope = "scope", capture = "minimal",
    output_path = "out", strict_capabilities = FALSE, probability_sum_tolerance = 0))
  preset <- scoring_document(generative_spec(prompt = prompt_spec(preset = "rubric_scores_only",
                                                                    structured_output = "text")))$prompt
  v3$prompt["preset"] <- preset["preset"]
  v4 <- scoring_document(scoring_spec("mock", "synthetic", "offline", input, "rubric.json", 4,
    execution = execution_spec("bulk_live", explanations = FALSE, tier = NULL, concurrency = 1,
      cache_policy = "off", request_grouping = list(mode = "auto", grouping_version = 1, max_questions_per_request = 1),
      bulk_limits = list(requests_per_minute = 1, tokens_per_minute = 2)),
    prompt = prompt_spec(file = "p.txt", advanced = FALSE, limits = limits, output_instructions = "Score.",
                         exemplar_ids_by_trait = list("01" = character())),
    exemplars = "examples.json", account_scope = "scope", capture = "minimal",
    output_path = "out", strict_capabilities = FALSE, probability_sum_tolerance = 0))
  paths <- function(wire, prefix = "") {
    fields <- paste0(prefix, names(wire))
    children <- Map(function(value, field) {
      if (field == "prompt.exemplar_ids_by_trait") return(character())
      if (field == "prompt.cache_breakpoints") return(paths(value[[1L]], paste0(field, "[].")))
      if (length(names(value))) paths(value, paste0(field, "."))
    }, wire, fields)
    c(fields, unlist(children, use.names = FALSE))
  }
  inventory <- scoring_coverage()
  for (wire in list(v3, v4)) {
    rows <- inventory[grepl(as.character(wire$schema_version), inventory$schema) &
                      inventory$status == "supported", ]
    expect_setequal(paths(wire), rows$field)
    expect_false(anyDuplicated(rows$field) > 0L)
  }
  expect_true(all(c("deferred", "unverified", "upstream_unavailable", "inapplicable") %in% inventory$status))
  expect_identical(attr(inventory, "inventory_version"), 1L)
  expect_identical(attr(inventory, "backend")$version, "0.1.0a3")
})
