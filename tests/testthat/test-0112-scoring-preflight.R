generative_preview <- function() {
  schema_text <- '{"type":"object"}'
  list(renderer_version = 3L, text = " Caf\u00e9.\r\nTwo lines. \n", exemplar_ids = list("008"),
       output_schema = jsonlite::parse_json(schema_text),
       output_commitment = list(schema_version = 1L, renderer_version = 3L,
         schema_text = schema_text,
         schema_sha256 = digest::digest(charToRaw(schema_text), algo = "sha256", serialize = FALSE),
         selection = list(mechanism = "text"),
         contract = list(task_kind = "rubric", traits = list(list(trait_id = "02")))))
}

test_that("Gemini named live validation checks the same original-only preparation as execution", {
  mode <- "live"
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      config <- jsonlite::read_json(args[[match("--config", args) + 1L]])
      expect_identical(config$execution$original_only, if (mode != "batch_native") TRUE)
      expect_identical(config$prompt$gemini_cache_ttl_seconds, 93600L)
      expect_false(any(c("GOOGLE_API_KEY", "GEMINI_API_KEY") %in% names(env)))
      preflight_process(preflight_envelope("validate", list(valid = TRUE, issues = list(), total_issues = 0L)))
    }
  )
  for (mode in c("live", "bulk_live", "batch_native")) {
    spec <- scoring_spec("gemini", "models.generate_content", "fixture", "items.jsonl", "rubric.json",
      execution = execution_spec(mode, cache_policy = "explicit"),
      prompt = prompt_spec(structured_output = "native",
        native_mechanism = "gemini.generate_content.response_json_schema",
        cache_breakpoints = list(list(after = "assessment")), gemini_cache_ttl_seconds = 93600L))
    expect_true(validate_scoring(spec, progress = FALSE)$data$valid)
    expect_null(spec$execution$original_only)
  }
})

test_that("native Batch preflight stages only the ordered response records and cleans up", {
  responses <- rubric_responses(data.frame(
    essay = c("007", "\u96ea", "7"),
    answer = c("  Caf\u00e9\r\nsecond line\n ", "\t\"quoted\"  ", "last"),
    local = I(list("local only", 2L, NULL))
  ), id = "essay", text = "answer")
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", responses, "rubric.json",
    execution = execution_spec("batch_native"), prompt = prompt_spec(structured_output = "text"))
  paths <- character()
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      config <- args[[match("--config", args) + 1L]]
      input <- jsonlite::read_json(config)$input
      paths <<- c(paths, input$path)
      expected_path <- file.path(dirname(config), "responses.jsonl")
      expect_identical(names(input), c("path", "format"))
      expect_identical(input$format, "jsonl")
      expect_identical(
        normalizePath(input$path, winslash = "/", mustWork = TRUE),
        normalizePath(expected_path, winslash = "/", mustWork = TRUE)
      )
      rows <- lapply(readLines(input$path, encoding = "UTF-8"), jsonlite::parse_json)
      expect_identical(rows, unname(Map(function(id, text) list(item_id = id, text = text),
                                        responses$ID, responses$text)))
      if (identical(args[[1L]], "plan")) {
        return(preflight_process(preflight_envelope("plan", list(logical_tasks = 3L, requests = 3L))))
      }
      expect_true("--item-id=007" %in% args)
      preflight_process(preflight_envelope("templates preview", generative_preview()))
    }
  )
  original <- spec
  plan <- plan_scoring(spec)
  expect_identical(plan$data$logical_tasks, 3L)
  expect_identical(attr(plan, "scoring_route")$model, spec$model)
  expect_identical(attr(plan, "scoring_route")$mode, "batch_native")
  expect_true(any(grepl(spec$model, capture.output(print_scoring_preflight(plan)), fixed = TRUE)))
  expect_false(file.exists(paths[[1L]]))
  expect_identical(preview_scoring(spec, "007")$data$text, generative_preview()$text)
  expect_false(file.exists(paths[[2L]]))
  expect_identical(spec, original)
  expect_error(scoring_json(spec), "requires a response file")
  live <- spec
  live$execution <- execution_spec("live")
  expect_identical(plan_scoring(live)$data$logical_tasks, 3L)
  expect_false(file.exists(paths[[3L]]))
  modified <- spec
  modified$input$ID[2L] <- "007"
  expect_error(plan_scoring(modified), "must be unique")
  modified$input <- responses[FALSE, ]
  expect_error(plan_scoring(modified), "at least one response")
  modified$input <- responses
  modified$input$text[2L] <- ""
  expect_error(plan_scoring(modified), "allow_empty_text")
  modified$input <- as.data.frame(responses)
  expect_error(plan_scoring(modified), "mapped with rubric_responses")
  expect_length(paths, 3L)
})

test_that("prepared preview requires explicit selectors and a capable reviewed console", {
  spec <- scoring_spec("gemini", "decisions", "gemini-decision-1", "items.jsonl", "rubric.json", 4L)
  console <- "fixture-console"
  local_mocked_bindings(
    discover_scoring_backend = function(executable, ...) {
      expect_true(is.null(executable) || identical(executable, console))
      list(executable = console, version = "0.1.0a3")
    },
    installed_backend_identity = function(backend, ...) NULL,
    run_backend_process = function(executable, args, env, timeout, ...) {
      expect_identical(args, c("templates", "preview", "--help"))
      list(status = 0L, stdout = " --prepared-other  Private diagnostic")
    }
  )
  expect_error(preview_scoring(spec, prepared = TRUE), "Supply `item_id`")
  expect_error(preview_scoring(spec, "007", prepared = NA), "prepared")
  expect_error(preview_scoring(spec, "007", prepared = TRUE), "reviewed JudgmentLLM console")
  error <- expect_error(preview_scoring(spec, "007", backend = console, prepared = TRUE),
                        "prepared_preview_backend", class = "rubricllm_backend_command_error")
  expect_identical(error$category, "unsupported_capability")
  expect_false(grepl("Private diagnostic", conditionMessage(error), fixed = TRUE))
  spec$provider <- "mock"
  spec$endpoint <- "synthetic"
  expect_error(preview_scoring(spec, "007", backend = console, prepared = TRUE),
               "requires V4 rubric scoring", class = "rubricllm_backend_command_error")
})

test_that("prepared preview stages exact arguments and keeps failures and unavailable views private", {
  spec <- scoring_spec("gemini", "decisions", "gemini-decision-1", "items.jsonl", "rubric.json", 4L)
  marker <- "private fixture marker"
  withr::local_envvar(GEMINI_API_KEY = marker, TIKTOKEN_CACHE_DIR = marker)
  data <- list(prepared_request_preview_version = 1L, availability = "minimal_capture",
               preparation_run_id = NULL, provider = NULL, endpoint = NULL, model = NULL,
               mode = NULL, task_kind = NULL, wire_format = NULL, requests = list())
  envelope <- preflight_envelope("templates preview", data)
  status <- 0L
  config <- NULL
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    installed_backend_identity = function(backend, ...) {
      pin <- read_backend_pin("consolidated_native_batch_backend")
      list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
    },
    run_backend_process = function(executable, args, env, ...) {
      expect_false(any(c("GEMINI_API_KEY", "TIKTOKEN_CACHE_DIR") %in% names(env)))
      if (identical(args, c("templates", "preview", "--help"))) {
        return(list(status = 0L, stdout = "  --prepared  Inspect offline."))
      }
      config <<- args[[4L]]
      expect_true(file.exists(config))
      expect_identical(args, c("templates", "preview", "--config", config,
                               "--item-id=-007", "--trait=02", "--prepared", "--json"))
      expect_false("prepared" %in% names(jsonlite::read_json(config)))
      preflight_process(envelope, status)
    }
  )
  preview <- function() preview_scoring(spec, "-007", "02", backend = "fixture", prepared = TRUE)
  expect_identical(preview()$data, data)
  expect_identical(preview_scoring(spec, "-007", "02", prepared = TRUE)$data, data)
  expect_false(dir.exists(dirname(config)))
  envelope$data$availability <- "withheld"
  expect_identical(preview()$data$availability, "withheld")
  envelope$data$requests <- list(list(payload_text = marker))
  expect_error(preview(), class = "rubricllm_backend_protocol_error")
  envelope$data <- data
  envelope$data$prepared_request_preview_version <- 2L
  expect_error(preview(), class = "rubricllm_backend_protocol_error")
  envelope <- preflight_envelope("templates preview", setNames(list(), character()),
    list(category = "not_found", message = marker, retryable = FALSE))
  status <- 2L
  error <- expect_error(preview(), class = "rubricllm_backend_command_error")
  expect_identical(error$category, "not_found")
  expect_identical(error$exit_status, 2L)
  expect_false(grepl(marker, paste(capture.output(str(error)), collapse = "\n"), fixed = TRUE))
  expect_false(dir.exists(dirname(config)))

  spec[[marker]] <- TRUE
  error <- expect_error(preview(), "requires a valid scoring_spec")
  expect_false(grepl(marker, conditionMessage(error), fixed = TRUE))
})

test_that("prepared preview verifies the combined prompt and the original native key order", {
  spec <- scoring_spec("gemini", "decisions", "gemini-decision-1", "items.jsonl",
    prepared_fixture_rubric(c("01", "02")), 4L,
    execution = execution_spec(request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  commitment <- function(text) {
    bytes <- charToRaw(enc2utf8(text))
    list(sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE), byte_length = length(bytes))
  }
  input <- "  Synthetic caf\u00e9.\r\nSecond line. "
  instructions <- c("First instruction.\n ", "Second instruction with \u96ea.")
  keys <- paste0("q_", strrep(c("b", "a"), 60L))
  levels <- list(list(label = "00", numeric_value = 1L), list(label = "01", numeric_value = 7L))
  tasks <- lapply(c("01", "02"), function(trait) {
    list(schema_version = 1L, task_id = paste0("task-", trait), trait_id = trait,
         item_id = "007", pair_uid = NULL, pair_id = NULL)
  })
  shared <- commitment(input)
  questions <- lapply(seq_along(tasks), function(i) {
    text <- commitment(instructions[[i]])
    list(schema_version = 1L, task_id = tasks[[i]]$task_id, trait_id = tasks[[i]]$trait_id,
         key = keys[[i]], ordinal = i - 1L, kind = "score", question_sha256 = text$sha256,
         question_byte_length = text$byte_length, semantics_sha256 = text$sha256,
         exemplar_ids = list(), scale_mapping = levels, pair = NULL)
  })
  body <- list(input = input, model = spec$model, questions = setNames(lapply(instructions, function(text) {
    list(type = "score", instructions = text, criteria = list("00: Basic", "01: Strong"))
  }), keys))
  payload_text <- rubric_encode_json(body)
  entry <- list(request_uid = "request", attempt_id = "attempt", dependency_sha256 = shared$sha256,
    membership_sha256 = shared$sha256, response_sha256 = shared$sha256, left_response_sha256 = NULL,
    right_response_sha256 = NULL, tasks = tasks, exemplar_ids = list(),
    prompt = commitment(paste(c(input, instructions), collapse = "\n\n")),
    payload = commitment(payload_text), payload_text = payload_text, output_format = "native_questions",
    batch_member = NULL, decisions = list(commitment_version = 4L, commitment_sha256 = shared$sha256,
      shared_input = shared, questions = questions, choice_aliases = NULL,
      source_presentation_id = NULL, presentation_id = NULL))
  data <- list(prepared_request_preview_version = 1L, availability = "exact",
               preparation_run_id = "preview", provider = spec$provider, endpoint = spec$endpoint,
               model = spec$model, mode = "live", task_kind = "rubric",
               wire_format = "gemini-decisions-production-v1", requests = list(entry))
  envelope <- preflight_envelope("templates preview", data)
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, ...) {
      if (identical(args, c("templates", "preview", "--help"))) {
        return(list(status = 0L, stdout = "  --prepared  Inspect offline."))
      }
      expect_true("--item-id=007" %in% args)
      preflight_process(envelope)
    }
  )
  preview <- function(item_id = "007") {
    preview_scoring(spec, item_id, backend = "fixture", prepared = TRUE)$data
  }
  expect_identical(names(preview()$requests[[1L]]$body$questions), keys)
  expect_identical(preview(c(selected = "007")), preview())
  expect_false("prompt_text" %in% names(preview()$requests[[1L]]))

  retained <- paste(c(input, instructions), collapse = "\n\n")
  entry$prompt_text <- retained
  envelope$data$requests[[1L]] <- entry
  expect_identical(preview()$requests[[1L]][["prompt_text"]], retained)
  expect_identical(preview()$requests[[1L]]$payload_text, payload_text)

  # Older Decisions envelopes can report an unavailable retained display.
  envelope$data$requests[[1L]]["prompt_text"] <- list(NULL)
  request <- preview()$requests[[1L]]
  expect_true("prompt_text" %in% names(request))
  expect_null(request[["prompt_text"]])
  expect_identical(request$payload_text, payload_text)

  # Same byte length with different content, then a different byte length.
  for (invalid in list(sub("First", "Wrong", retained), paste0(retained, " "))) {
    envelope$data$requests[[1L]]["prompt_text"] <- list(invalid)
    error <- expect_error(preview(), class = "rubricllm_backend_protocol_error")
    expect_false(grepl(input, conditionMessage(error), fixed = TRUE))
  }
  envelope$data$requests[[1L]] <- entry
  envelope$data$requests[[1L]]$payload_text <- sub("First", "Wrong", payload_text)
  expect_error(preview(), class = "rubricllm_backend_protocol_error")

  envelope$data$requests[[1L]] <- entry
  envelope$data$requests[[1L]]$prompt$sha256 <- strrep("0", 64L)
  error <- expect_error(preview(), class = "rubricllm_backend_protocol_error")
  expect_false(grepl(input, conditionMessage(error), fixed = TRUE))
  envelope$data$requests[[1L]] <- entry
  envelope$data$requests[[1L]]$prompt$byte_length <- entry$prompt$byte_length - 1L
  expect_error(preview(), class = "rubricllm_backend_protocol_error")

  body$questions <- rev(body$questions)
  expect_false(valid_prepared_questions(tasks, questions, body$questions, spec$provider))
  swapped <- rubric_encode_json(body)
  envelope$data$requests[[1L]] <- entry
  envelope$data$requests[[1L]]$payload_text <- swapped
  envelope$data$requests[[1L]]$payload <- commitment(swapped)
  expect_error(preview(), class = "rubricllm_backend_protocol_error")
})

test_that("Responses Batch prepared preview requires a scoped console and exact route", {
  spec <- scoring_spec("openai", "responses", "gpt-6.1-terra", "missing-items.csv", "missing-rubric.yaml",
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format"),
    execution = execution_spec(mode = "batch_native"))
  with_mocked_bindings({
    expect_error(preview_scoring(spec, "007", prepared = TRUE), "terra_batch_preview_backend",
                 class = "rubricllm_backend_command_error")
    spec$model <- "gpt-6-luna"
    expect_error(preview_scoring(spec, "007", prepared = TRUE), "luna_batch_preview_backend",
                 class = "rubricllm_backend_command_error")
  }, discover_scoring_backend = function(...) stop(errorCondition(
    "No test console.", class = "rubricllm_backend_not_found"
  )))
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture"),
    backend_ordinary_capabilities = function(...) character()
  )
  variants <- list(
    list(model = "gpt-6-luna-latest"),
    list(endpoint = "chat.completions"),
    list(execution = execution_spec(mode = "live")),
    list(execution = execution_spec(mode = "batch_native", tier = "default")),
    list(execution = execution_spec(mode = "batch_native", cache_policy = "explicit")),
    list(prompt = prompt_spec(structured_output = "text")),
    list(prompt = prompt_spec(file = "missing-prompt.txt", advanced = TRUE,
                              structured_output = "native", native_mechanism = "openai.responses.text.format"))
  )
  for (variant in variants) {
    altered <- spec
    altered[names(variant)] <- variant
    error <- expect_error(preview_scoring(altered, "007", backend = "fixture", prepared = TRUE),
                          class = "rubricllm_backend_command_error")
    expect_identical(error$category, "unsupported_capability")
  }
})

test_that("Terra prepared preview validates the exact UTF-8 text and typed Batch evidence", {
  spec <- scoring_spec("openai", "responses", "gpt-6.1-terra", "items.csv", prepared_fixture_rubric("02"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format"),
    execution = execution_spec(mode = "batch_native"), capture = "full")
  prompt <- "  Synthetic caf\u00e9.\r\nQuote: \"\u96ea\"\n "
  commitment <- function(text) {
    bytes <- charToRaw(enc2utf8(text))
    list(sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE), byte_length = length(bytes))
  }
  body <- list(model = spec$model, input = list(list(role = "user",
    content = list(list(type = "input_text", text = prompt)))),
    text = list(format = list(type = "json_schema", strict = TRUE, schema = prepared_fixture_schema("02"))))
  # Preserve whitespace in the body string to exercise byte hashing before decoding.
  payload <- paste0("  ", rubric_encode_json(body), "\n")
  hash <- commitment(prompt)$sha256
  entry <- list(request_uid = "request", attempt_id = "attempt", dependency_sha256 = hash,
    membership_sha256 = hash, response_sha256 = hash, left_response_sha256 = NULL,
    right_response_sha256 = NULL, exemplar_ids = list("008"),
    tasks = list(list(schema_version = 1L, task_id = "task", trait_id = "02",
                      item_id = "007", pair_uid = NULL, pair_id = NULL)),
    prompt = commitment(prompt), prompt_text = prompt, payload = commitment(payload),
    payload_text = payload, output_format = "native_json_schema", decisions = NULL,
    batch_member = list(shard_id = "shard", member_key = hash, position = 0L,
                        row_sha256 = hash, row_bytes = commitment(payload)$byte_length + 100L))
  data <- list(prepared_request_preview_version = 1L, availability = "exact",
               preparation_run_id = "preview", provider = "openai", endpoint = "responses",
               model = spec$model, mode = "batch_native", task_kind = "rubric",
               wire_format = "openai-native-batch-v1", requests = list(entry))
  envelope <- preflight_envelope("templates preview", data)
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    installed_backend_identity = function(...) NULL,
    run_backend_process = function(executable, args, ...) {
      if (identical(args, c("templates", "preview", "--help"))) {
        return(list(status = 0L, stdout = "  --prepared  Inspect offline."))
      }
      expect_true(all(c("--item-id=007", "--trait=02", "--prepared") %in% args))
      preflight_process(envelope)
    }
  )
  preview <- function() preview_scoring(spec, "007", "02", backend = "fixture", prepared = TRUE)
  expect_identical(preview()$data$requests[[1L]], c(entry, list(body = body)))
  reject <- function(altered) {
    envelope$data$requests[[1L]] <<- altered
    error <- expect_error(preview(), class = "rubricllm_backend_protocol_error")
    expect_false(grepl("Synthetic", conditionMessage(error), fixed = TRUE))
  }
  reject(utils::modifyList(entry, list(prompt_text = paste0(prompt, " "))))
  reject(utils::modifyList(entry, list(prompt = list(byte_length = nchar(prompt)))))
  reject(utils::modifyList(entry, list(payload_text = trimws(payload))))
  reject(utils::modifyList(entry, list(batch_member = list(position = -1L))))
  reject(utils::modifyList(entry, list(batch_member = list(member_key = "invalid"))))
  reject(utils::modifyList(entry, list(batch_member = list(row_bytes = entry$payload$byte_length))))
  different_prompt <- body
  different_prompt$input[[1L]]$content[[1L]]$text <- "Different text"
  for (altered_body in list(
    utils::modifyList(body, list(text = list(format = list(strict = FALSE)))),
    utils::modifyList(body, list(model = "gpt-6-luna")),
    different_prompt
  )) {
    altered <- rubric_encode_json(altered_body)
    reject(utils::modifyList(entry, list(payload_text = altered, payload = commitment(altered))))
  }
})

test_that("preflight stages only the typed config and preserves paths and selectors", {
  directory <- withr::local_tempdir(pattern = "preflight caf\u00e9 & ")
  withr::local_dir(directory)
  withr::local_envvar(OPENAI_API_KEY = "inert-fixture-value", TIKTOKEN_CACHE_DIR = "unused cache")
  spec <- scoring_spec("openai", "responses", "gpt-6-luna",
    input = list(path = "source files/items.jsonl", format = NULL, allow_empty_text = FALSE),
    rubric = "rubric.json", exemplars = "examples.json", output_path = "planned output",
    generation = generation_spec(temperature = 0L, effort = "none", top_p = NULL),
    execution = execution_spec(grouping = "grouped", groups = list(c("02", "01")), tier = NULL),
    prompt = prompt_spec(file = "prompt.txt", structured_output = "text"))
  original <- scoring_json(spec)
  backend <- list(executable = "placeholder", version = "unchecked")
  config <- NULL
  local_mocked_bindings(
    discover_scoring_backend = function(executable, ...) {
      expect_identical(executable, backend$executable)
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env, ...) {
      config <<- args[[4L]]
      expect_false(any(c("OPENAI_API_KEY", "HOME", "PYTHONPATH", "TIKTOKEN_CACHE_DIR") %in% names(env)))
      expect_identical(args, c("templates", "preview", "--config", config,
                               "--item-id=-007", "--trait=02", "--json"))
      expect_false(identical(dirname(config), getwd()))
      wire <- jsonlite::read_json(config)
      expect_identical(wire$input$path, file.path(getwd(), "source files/items.jsonl"))
      for (key in c("rubric", "exemplars", "output_path")) {
        expect_identical(wire[[key]], file.path(getwd(), spec[[key]]))
      }
      expect_identical(wire$prompt$file, file.path(getwd(), "prompt.txt"))
      wire$input$path <- spec$input$path
      wire$rubric <- spec$rubric
      wire$exemplars <- spec$exemplars
      wire$output_path <- spec$output_path
      wire$prompt$file <- spec$prompt$file
      expect_identical(wire, jsonlite::parse_json(original))
      preflight_process(preflight_envelope("templates preview", generative_preview()))
    }
  )
  result <- preview_scoring(spec, "-007", "02", backend)
  expect_identical(result$data$text, " Caf\u00e9.\r\nTwo lines. \n")
  expect_identical(attr(result, "backend_version"), "0.1.0a3")
  expect_identical(attr(result, "exit_status"), 0L)
  expect_false(dir.exists(dirname(config)))
  expect_identical(scoring_json(spec), original)
  expect_identical(Sys.getenv("OPENAI_API_KEY"), "inert-fixture-value")
  expect_error(preview_scoring(spec, 7, backend = backend), "item_id")
  expect_error(preview_scoring(spec, "007", NA_character_, backend), "trait")
  expect_error(preview_scoring(spec, backend = backend), "Supply `item_id`")
})

test_that("exhaustive rendering is an explicit CLI option outside the RunSpec", {
  spec <- scoring_spec("openai", "responses", "gpt-6-luna",
    list(path = "items.jsonl", format = NULL, allow_empty_text = FALSE), "rubric.json",
    generation = generation_spec(temperature = 0L),
    execution = execution_spec(grouping = "grouped", groups = list(c("02", "01")),
                               explanations = FALSE, tier = NULL),
    prompt = prompt_spec(structured_output = "text"))
  expected <- scoring_json(spec)
  options <- list()
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(args[1:2], c("validate", "--config"))
      options[length(options) + 1L] <<- list(args[-c(1:3, length(args))])
      wire <- jsonlite::read_json(args[[3L]])
      wire$input$path <- spec$input$path
      wire$rubric <- spec$rubric
      expect_identical(wire, jsonlite::parse_json(expected))
      preflight_process(preflight_envelope("validate", list(valid = TRUE, issues = list(),
                                                           total_issues = 0L)))
    }
  )
  result <- validate_scoring(spec)
  expect_true(result$data$valid)
  expect_identical(capture.output(returned <- withVisible(print_scoring_preflight(result))),
                   c("Scoring validation passed.", "Validation issues: 0"))
  expect_identical(returned, list(value = result, visible = FALSE))
  expect_true(validate_scoring(spec, exhaustive_rendering = TRUE)$data$valid)
  expect_true(validate_scoring(spec, exhaustive_rendering = FALSE)$data$valid)
  expect_error(validate_scoring(spec, exhaustive_rendering = NULL), "exhaustive_rendering")
  expect_error(validate_scoring(spec, exhaustive_rendering = NA), "exhaustive_rendering")
  expect_identical(options, list(character(), "--exhaustive-rendering", "--no-exhaustive-rendering"))
})

test_that("generative preview checks the schema commitment and selected trait", {
  data <- generative_preview()
  parse <- function(data, trait = "02") {
    process <- preflight_process(preflight_envelope("templates preview", data))
    parse_scoring_preflight(process, "templates preview", 3L, "0.1.0a3", trait = trait)$data
  }
  expect_identical(parse(data), data)
  expect_error(parse(data, "01"), class = "rubricllm_backend_protocol_error")
  data$output_schema$type <- "array"
  expect_error(parse(data), class = "rubricllm_backend_protocol_error")
  data <- generative_preview()
  data$output_commitment$schema_text <- paste0(data$output_commitment$schema_text, " ")
  expect_error(parse(data), class = "rubricllm_backend_protocol_error")
  data <- generative_preview()
  data$output_commitment$selection <- "text"
  expect_error(parse(data), class = "rubricllm_backend_protocol_error")
})

test_that("Gemini Developer native Batch preview preserves only the versioned rendered view", {
  spec <- scoring_spec("gemini", "models.generate_content", "gemini-3.8-flash",
    "items.jsonl", "rubric.json", prompt = prompt_spec(structured_output = "text"),
    execution = execution_spec(mode = "batch_native"))
  text <- "  Synthetic caf\u00e9.\r\nSecond line. \n"
  exact <- list(gemini_batch_preview_version = 1L, availability = "exact", text = text)
  data <- exact
  calls <- 0L
  local_mocked_bindings(
    discover_scoring_backend = function(executable, ...) list(executable = executable, version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      calls <<- calls + 1L
      expect_identical(args, c("templates", "preview", "--config", args[[4L]],
                               "--item-id=007", "--trait=02", "--json"))
      preflight_process(preflight_envelope("templates preview", data))
    }
  )
  preview <- function() preview_scoring(spec, "007", "02", backend = "fixture")$data
  expect_identical(preview(), exact)
  data <- list(gemini_batch_preview_version = 1L, availability = "withheld", text = "[withheld]")
  expect_identical(preview(), data)
  for (invalid in list(
    generative_preview(),
    utils::modifyList(exact, list(gemini_batch_preview_version = 2L)),
    utils::modifyList(exact, list(availability = "unknown")),
    utils::modifyList(exact, list(availability = "withheld")),
    utils::modifyList(exact, list(text = NULL)),
    utils::modifyList(exact, list(output_schema = list(type = "object")))
  )) {
    data <- invalid
    error <- expect_error(preview(), class = "rubricllm_backend_protocol_error")
    expect_false(grepl("Synthetic", conditionMessage(error), fixed = TRUE))
  }
  before <- calls
  error <- expect_error(preview_scoring(spec, "007", backend = "fixture", prepared = TRUE),
                        class = "rubricllm_backend_command_error")
  expect_identical(error$category, "unsupported_capability")
  expect_identical(calls, before)

  spec$execution$mode <- "live"
  data <- exact
  expect_error(preview(), class = "rubricllm_backend_protocol_error")
  data <- generative_preview()
  expect_identical(preview(), data)
})

test_that("Decisions preview preserves question order and requires the selected trait", {
  data <- list(decisions_preview_version = 1L, text = "Display fixture", shared_input = " caf\u00e9\n ",
               exemplar_ids = list(), questions = list(
                 list(key = "q_1", task_id = "task-1", trait_id = "02", instructions = " First.\n"),
                 list(key = "q_2", task_id = "task-2", trait_id = "01", instructions = "Second. ")))
  parse <- function(data, trait = "01") {
    process <- preflight_process(preflight_envelope("templates preview", data))
    parse_scoring_preflight(process, "templates preview", 4L, "0.1.0a3", trait = trait)$data
  }
  expect_identical(parse(data), data)
  expect_error(parse(data, "03"), class = "rubricllm_backend_protocol_error")
  data$questions[[2L]]$key <- "q_1"
  expect_error(parse(data), class = "rubricllm_backend_protocol_error")
  data$questions[[2L]]$instructions <- NULL
  expect_error(parse(data), class = "rubricllm_backend_protocol_error")
})

test_that("explicit-cache preview uses the redacted selector-free CLI form", {
  cache_dir <- "local tokenizer cache & assets"
  withr::local_envvar(TIKTOKEN_CACHE_DIR = cache_dir, OPENAI_API_KEY = "inert-fixture-value",
                    DATA_GYM_CACHE_DIR = "unused alternate cache", RUBRICLLM_TEST_ENV = "unused")
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.jsonl", "rubric.json",
    execution = execution_spec(cache_policy = "explicit"), prompt = prompt_spec(
      structured_output = "native", native_mechanism = "openai.responses.text.format",
      cache_breakpoints = list(list(after = "assessment"))))
  hash <- strrep("a", 64L)
  data <- list(qualification = "offline_candidate", provider_reference_tokens = 1024L,
    physical_requests = 1L, truncated = FALSE, pricing_guidance = "Pricing fixture.",
    requests = list(list(schema_version = 1L, estimator_version = 2L, tokenizer_version = "0.14.0",
      encoding = "o200k_base", encoding_sha256 = hash, asset_status = "asset_unavailable",
      cohort_ordinal = 1L, request_ordinal = 1L, attempt_number = 1L,
      markers = list(list(schema_version = 1L, anchor = "assessment", prefix_bytes = 42L,
        prefix_sha256 = hash, marker_ordinal = 1L, joined_estimate = NULL, block_estimate = NULL,
        warnings = list("unknown"))))))
  base_env <- c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  expected_env <- c(base_env, TIKTOKEN_CACHE_DIR = cache_dir)
  selectors <- character()
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "placeholder", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(args, c("templates", "preview", "--config", args[[4L]], selectors, "--json"))
      wire <- jsonlite::read_json(args[[4L]])
      expect_identical(wire$execution$cache_policy, "explicit")
      expect_false(any(grepl(cache_dir, readLines(args[[4L]]), fixed = TRUE)))
      expect_identical(env, expected_env)
      preflight_process(preflight_envelope("templates preview", data))
    })
  expect_identical(preview_scoring(spec)$data, data)
  expect_identical(Sys.getenv("TIKTOKEN_CACHE_DIR"), cache_dir)
  withr::local_envvar(TIKTOKEN_CACHE_DIR = NA_character_)
  expected_env <- base_env
  expect_identical(preview_scoring(spec)$data, data)
  expect_error(preview_scoring(spec, trait = "01"), "Omit both selectors")
  data$requests[[1L]]$markers[[1L]]$text <- "private fixture text"
  error <- expect_error(preview_scoring(spec), class = "rubricllm_backend_protocol_error")
  expect_false(grepl("private fixture text", conditionMessage(error), fixed = TRUE))
  data <- generative_preview()
  expect_error(preview_scoring(spec), class = "rubricllm_backend_protocol_error")
  withr::local_envvar(TIKTOKEN_CACHE_DIR = cache_dir)
  selectors <- c("--item-id=007", "--trait=02")
  expect_identical(preview_scoring(spec, "007", "02")$data, data)
})

test_that("explicit-cache validation and planning forward the local tokenizer directory", {
  cache_dir <- "local tokenizer cache & assets"
  withr::local_envvar(TIKTOKEN_CACHE_DIR = cache_dir, DATA_GYM_CACHE_DIR = "unused alternate cache")
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.jsonl", "rubric.json",
    execution = execution_spec(cache_policy = "explicit"), prompt = prompt_spec(
      structured_output = "native", native_mechanism = "openai.responses.text.format",
      cache_breakpoints = list(list(after = "assessment"))))
  expected_env <- c(backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1",
                    TIKTOKEN_CACHE_DIR = cache_dir)
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "placeholder", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      expect_identical(env, expected_env)
      expect_false(any(grepl(cache_dir, readLines(args[[3L]]), fixed = TRUE)))
      data <- switch(args[[1L]],
        validate = list(valid = TRUE, issues = list(), total_issues = 0L),
        plan = list(logical_tasks = 1L, requests = 1L))
      preflight_process(preflight_envelope(args[[1L]], data))
    })
  expect_true(validate_scoring(spec)$data$valid)
  expect_identical(plan_scoring(spec)$data$requests, 1L)
  expect_identical(Sys.getenv("TIKTOKEN_CACHE_DIR"), cache_dir)
})

test_that("preflight preserves validation rejection and raises typed command failures", {
  withr::local_envvar(TIKTOKEN_CACHE_DIR = "unused cache")
  spec <- scoring_spec("mock", "synthetic", "offline", "items.jsonl", "rubric.json", 4L)
  private <- "private prompt, response and synthetic key fixture"
  rejection <- list(category = "validation", message = private, retryable = FALSE)
  issue <- list(code = "invalid_inputs", field = private, message = private, severity = "error")
  capability <- list(code = "unsupported", field = "prompt.structured_output",
                     message = private, severity = "error")
  unknown <- list(code = private, field = private, message = private, severity = "warning")
  invalid <- list(valid = FALSE, response_count = NULL, issues = list(issue, capability, unknown),
                  total_issues = 3L)
  config <- NULL
  calls <- 0L
  local_mocked_bindings(
    discover_scoring_backend = function(executable, ...) list(executable = "placeholder", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      calls <<- calls + 1L
      config <<- args[[3L]]
      expect_false("TIKTOKEN_CACHE_DIR" %in% names(env))
      expect_identical(args, c(args[[1L]], "--config", config, "--json"))
      data <- if (args[[1L]] == "validate") invalid else setNames(list(), character())
      preflight_process(preflight_envelope(args[[1L]], data, rejection), 2L)
    }
  )
  result <- validate_scoring(spec)
  expect_identical(result$data, invalid)
  expect_identical(result$error, rejection)
  expect_identical(attr(result, "exit_status"), 2L)
  expect_identical(capture.output(print_scoring_preflight(result)), c(
    "Scoring validation rejected [validation].",
    "Validation issues: 3",
    "- [invalid_inputs] Check the local response, rubric, exemplar and template sources.",
    "- [unsupported / prompt.structured_output] Check which controls the requested route and mode support.",
    "- Review the local scoring configuration and validation issues."
  ))
  expect_identical(calls, 1L)
  error <- expect_error(plan_scoring(spec), "validate_scoring", class = "rubricllm_backend_command_error")
  expect_identical(error$category, "validation")
  expect_identical(error$exit_status, 2L)
  expect_false(error$retryable)
  expect_false(grepl("private stderr fixture", conditionMessage(error), fixed = TRUE))
  expect_false(dir.exists(dirname(config)))
})

test_that("preflight guides researchers when a complete fixed partition exceeds the trait limit", {
  rubric <- rubric_spec("001", "Writing", list(
    rubric_trait("01", "Clarity", "Synthetic clarity guidance.", c(Low = 0, High = 3)),
    rubric_trait("02", "Evidence", "Synthetic evidence guidance.", c(Low = 0, High = 7))))
  groups <- list(c("02", "01"))
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.jsonl", rubric,
    generation = generation_spec(effort = "none"),
    prompt = prompt_spec(structured_output = "text"),
    execution = execution_spec(grouping = "grouped", groups = groups, max_traits_per_request = 1L))
  issue <- list(code = "invalid_grouping", field = "execution.grouping",
    message = paste("execution.groups exceed known max_traits_per_request=1;",
                    "fixed groups cannot be split. Private diagnostic fixture."),
    severity = "error")
  rejection <- list(category = "validation", message = "Input validation failed.", retryable = FALSE)
  invalid <- list(valid = FALSE, issues = list(issue), total_issues = 1L)
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env, ...) {
      wire <- jsonlite::read_json(args[[3L]])
      expect_identical(wire$execution$groups, lapply(groups, as.list))
      expect_identical(wire$execution$max_traits_per_request, 1L)
      preflight_process(preflight_envelope("validate", invalid, rejection), 2L)
    }
  )
  result <- validate_scoring(spec)
  expect_identical(result$data$issues, list(issue))
  expect_identical(capture.output(print_scoring_preflight(result)), c(
    "Scoring validation rejected [validation].",
    "Validation issues: 1",
    paste("- [invalid_grouping / execution.grouping]",
          "Use nonempty fixed groups that cover each rubric trait exactly once.",
          "Split any fixed group that exceeds the configured or backend max_traits_per_request limit.",
          "For automatic grouping, set max_traits_per_request if the backend has no known limit.")
  ))
})

test_that("preflight rejects malformed, mismatched or incompatible output", {
  data <- list(plan_version = 1L, run_spec_version = 4L, logical_tasks = 2L,
               requests = 1L, estimated_cost = NULL)
  envelope <- preflight_envelope("plan", data)
  process <- preflight_process(envelope)
  parse <- function(process) parse_scoring_preflight(process, "plan", 4L, "0.1.0a3")
  grouped <- parse(process)
  expect_identical(grouped$data, data)
  expect_identical(capture.output(print_scoring_preflight(grouped)), c(
    "Scoring plan",
    "Logical tasks: 2",
    "Physical requests: 1 (includes grouped requests)",
    "Backend token estimates: input unavailable, output unavailable",
    "Backend cost estimate: unavailable"
  ))

  data$requests <- 2L
  data$estimated_input_tokens <- 42L
  data$estimated_output_tokens <- 0L
  data$estimated_cost <- 0.0125
  data$text <- "private sample and synthetic key fixture"
  independent <- parse(preflight_process(preflight_envelope("plan", data)))
  expect_identical(independent$data, data)
  expect_identical(capture.output(print_scoring_preflight(independent)), c(
    "Scoring plan",
    "Logical tasks: 2",
    "Physical requests: 2 (independent)",
    "Backend token estimates: input 42, output 0",
    "Backend cost estimate: 0.0125"
  ))
  data$estimated_input_tokens <- data$text
  data$estimated_cost <- 0L
  zero <- parse(preflight_process(preflight_envelope("plan", data)))
  expect_identical(tail(capture.output(print_scoring_preflight(zero)), 2L), c(
    "Backend token estimates: input unavailable, output 0",
    "Backend cost estimate: 0"
  ))
  expect_error(print_scoring_preflight(preflight_envelope("templates preview", generative_preview())),
               "Supply a result from validate_scoring")

  for (bad in list(list(status = 1L, stdout = "private config fixture", stderr = ""),
                   preflight_process(envelope, 2L),
                   preflight_process(utils::modifyList(envelope, list(command = "validate"))),
                   preflight_process(utils::modifyList(envelope, list(schema_version = 2L))))) {
    error <- expect_error(parse(bad), "no compatible control response",
                          class = "rubricllm_backend_protocol_error")
    expect_false(grepl("private config fixture", conditionMessage(error), fixed = TRUE))
  }
})

test_that("known Decisions plan versions preserve counts and route-specific evidence", {
  common <- list(run_spec_version = 4L, logical_tasks = 2L, requests = 1L,
                 estimated_cost = NULL)
  jev <- c(common, list(plan_version = 2L, transport_protocol = "typesafe-systemone-production-v1",
    limits = list(limit_version = 3L, max_questions = NULL, local_body_bytes = 8388608L,
                  request_context_fit = "unverified", question_context_fit = "unverified")))
  gemini <- c(common, list(plan_version = 3L, transport_protocol = "gemini-decisions-production-v1",
    limits = list(limit_version = 4L, max_questions = 1000L, max_context_tokens = 262144L,
                  local_body_bytes = 262144L, context_fit = "unverified"),
    max_serialized_body_bytes = 876L))
  parse <- function(data, version) {
    process <- preflight_process(preflight_envelope("plan", data))
    parse_scoring_preflight(process, "plan", version, "0.1.0a3")$data
  }
  expect_identical(parse(jev, 4L), jev)
  expect_identical(parse(gemini, 4L), gemini)
  for (version in list(4L, "2", rubric_token("2.0"), list(2L), NULL)) {
    bad <- jev
    bad["plan_version"] <- list(version)
    expect_error(parse(bad, 4L), class = "rubricllm_backend_protocol_error")
  }
  expect_error(parse(c(jev, list(plan_version = 4L)), 4L),
               class = "rubricllm_backend_protocol_error")
  gemini$run_spec_version <- 3L
  expect_error(parse(gemini, 4L), class = "rubricllm_backend_protocol_error")

  v3 <- list(logical_tasks = 2L, requests = 1L, trait_groups = list(list("02", "01")))
  expect_identical(parse(v3, 3L), v3)
  expect_error(parse(jev, 3L), class = "rubricllm_backend_protocol_error")
  v3$requests <- "1"
  expect_error(parse(v3, 3L), class = "rubricllm_backend_protocol_error")
})

test_that("installed native direct previews and explicit preparation remain offline", {
  console <- Sys.getenv("RUBRICLLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study console and pinned provider SDKs.")
  withr::local_options(list(rubricllm.backend = console))
  root <- withr::local_tempdir()
  responses <- rubric_responses(data.frame(ID = c("001", "007"),
    text = c("The garden provides shade.", "The garden collects rain.")))
  rubric <- rubric_spec("garden", "Garden proposal", list(
    rubric_trait("evidence", "Evidence", "Does it name an observation?", c(No = 0, Yes = 1))
  ))
  for (provider in c("anthropic", "gemini")) {
    route <- if (provider == "anthropic") {
      c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format")
    } else c("models.generate_content", "gemini-3.5-flash-lite",
             "gemini.generate_content.response_json_schema")
    spec <- scoring_spec(provider, route[[1L]], route[[2L]], responses, rubric,
      capture = "full", generation = generation_spec(max_output_tokens = 512L),
      execution = execution_spec("batch_native", grouping = "grouped", explanations = FALSE, cache_policy = "off"),
      prompt = prompt_spec(structured_output = "native", native_mechanism = route[[3L]]))
    view <- preview_scoring(spec, item_id = "001", prepared = TRUE)
    entry <- view$data$requests[[1L]]
    expect_identical(view$data$availability, "exact")
    expect_identical(entry$tasks[[1L]]$item_id, "001")
    expect_identical(entry$tasks[[1L]]$trait_id, "evidence")
    expect_true(is.list(entry$body))
    if (provider == "anthropic") {
      spec$execution$cache_policy <- "explicit"
      spec$prompt$cache_breakpoints <- list(list(after = "output_instructions"))
      run <- prepare_scoring_batch(spec, file.path(root, provider), max_job_requests = 1L)
      expect_identical(scoring_status(run)$data$batch$accepted_jobs, 0L)
      expect_identical(scoring_status(run)$data$batch$jobs, 2L)
      # This witness only prepares and inspects. Previous exact builds mark
      # their experimental explicit cache as offline-only.
      if (isTRUE(run$batch$offline_explicit_cache)) {
        expect_error(submit_scoring_batch(run), "Provider operations require separate qualification")
      }
    }
  }
})
test_that("storage advisories summarize available capacity in decimal units", {
  estimate <- list(storage_estimate_version = 1L, forecast_shortage = TRUE,
                   estimated_peak_additional_bytes = 1.5e9, available_bytes = 2.5e8)
  expect_message(rubricLLM:::scoring_storage_advisory(estimate),
                 "1.50 GB with 250.00 MB available", fixed = TRUE)
  estimate$forecast_shortage <- FALSE
  expect_no_message(rubricLLM:::scoring_storage_advisory(estimate))
})
test_that("saved Rubric previews keep valid IDs outside the combined bounds", {
  run <- structure(list(mode = "batch_native", batch = list(manifest_sha256 = strrep("a", 64))),
                   class = "rubricllm_run")
  commands <- list()
  deadlines <- list()
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    scoring_run_backend = function(...) list(managed = list()),
    judgment_has_inspection_protocol = function(...) TRUE,
    verify_scoring_batch_preview_report = function(report, run, item_id, trait) {
      expect_identical(report$item_id, item_id)
      expect_identical(report$trait_id, trait)
      report
    },
    original_scoring_query = function(target, command, args, ..., deadline) {
      commands[[length(commands) + 1L]] <<- args
      deadlines[[length(deadlines) + 1L]] <<- deadline
      if ("--selectors-json" %in% args) {
        selectors <- jsonlite::fromJSON(args[[match("--selectors-json", args) + 1L]], simplifyVector = FALSE)
        return(list(data = list(prepared_preview_selection_version = 1L, reports = selectors$selectors)))
      }
      selected_trait <- if ("--trait" %in% args) args[[match("--trait", args) + 1L]]
      list(data = list(item_id = args[[match("--item-id", args) + 1L]], trait_id = selected_trait))
    }
  )
  preview <- function(ids, trait = NULL) {
    commands <<- list()
    deadlines <<- list()
    result <- preview_scoring(run, ids, trait, prepared = TRUE)
    expect_identical(unname(vapply(result, function(item) item$data$item_id, "")), ids)
    expect_true(all(vapply(deadlines, identical, FALSE, deadlines[[1L]])))
    commands
  }
  short <- c("first", "again", "first")
  combined <- preview(short)
  expect_length(combined, 1L)
  expect_true("--selectors-json" %in% combined[[1L]])
  long <- preview(c(strrep("x", 257L), "again"), "trait")
  expect_length(long, 2L)
  expect_true(all(vapply(long, function(args) "--item-id" %in% args, FALSE)))
  wide <- preview(rep(strrep(intToUtf8(0x1F642), 256L), 16L))
  expect_length(wide, 16L)
  expect_true(all(vapply(wide, function(args) "--item-id" %in% args, FALSE)))
})
