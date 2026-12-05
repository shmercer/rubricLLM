preflight_envelope <- function(command, data, error = NULL) {
  list(schema_version = 1L, command = command,
       status = if (is.null(error)) "ok" else "error",
       run_id = NULL, run_status = NULL, artifacts = setNames(list(), character()),
       data = data, error = error)
}

preflight_process <- function(envelope, status = 0L) {
  list(status = status, stdout = rubric_encode_json(envelope), stderr = "private stderr fixture")
}

test_that("preflight stages only the typed config and preserves paths and selectors", {
  directory <- withr::local_tempdir(pattern = "preflight caf\u00e9 & ")
  withr::local_dir(directory)
  withr::local_envvar(OPENAI_API_KEY = "inert-fixture-value")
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
    rubricllm_backend = function(executable) {
      expect_identical(executable, backend$executable)
      list(executable = executable, version = "0.1.0a3")
    },
    run_backend_process = function(executable, args, env) {
      config <<- args[[4L]]
      expect_false(any(c("OPENAI_API_KEY", "HOME", "PYTHONPATH") %in% names(env)))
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
      preflight_process(preflight_envelope("templates preview", list(
        text = " Caf\u00e9.\r\nTwo lines. \n", output_schema = list(type = "object")
      )))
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
})

test_that("preflight preserves validation rejection and raises typed command failures", {
  spec <- scoring_spec("mock", "synthetic", "offline", "items.jsonl", "rubric.json", 4L)
  rejection <- list(category = "validation", message = "Input validation failed.", retryable = FALSE)
  issue <- list(code = "invalid_inputs", field = "input", message = "Invalid source.", severity = "error")
  invalid <- list(valid = FALSE, response_count = NULL, issues = list(issue), total_issues = 1L)
  config <- NULL
  local_mocked_bindings(
    rubricllm_backend = function(executable) list(executable = "placeholder", version = "0.1.0a3"),
    run_backend_process = function(executable, args, env) {
      config <<- args[[3L]]
      expect_identical(args, c(args[[1L]], "--config", config, "--json"))
      data <- if (args[[1L]] == "validate") invalid else setNames(list(), character())
      preflight_process(preflight_envelope(args[[1L]], data, rejection), 2L)
    }
  )
  result <- validate_scoring(spec)
  expect_identical(result$data, invalid)
  expect_identical(result$error, rejection)
  expect_identical(attr(result, "exit_status"), 2L)
  error <- expect_error(plan_scoring(spec), "validate_scoring", class = "rubricllm_backend_command_error")
  expect_identical(error$category, "validation")
  expect_identical(error$exit_status, 2L)
  expect_false(error$retryable)
  expect_false(grepl("private stderr fixture", conditionMessage(error), fixed = TRUE))
  expect_false(dir.exists(dirname(config)))
})

test_that("preflight rejects malformed, mismatched or incompatible output", {
  data <- list(plan_version = 1L, run_spec_version = 4L, logical_tasks = 2L,
               requests = 1L, estimated_cost = NULL)
  envelope <- preflight_envelope("plan", data)
  process <- preflight_process(envelope)
  parse <- function(process) parse_scoring_preflight(process, "plan", 4L, "0.1.0a3")
  expect_identical(parse(process)$data, data)

  for (bad in list(list(status = 1L, stdout = "private config fixture", stderr = ""),
                   preflight_process(envelope, 2L),
                   preflight_process(utils::modifyList(envelope, list(command = "validate"))),
                   preflight_process(utils::modifyList(envelope, list(schema_version = 2L))),
                   preflight_process(utils::modifyList(envelope, list(data = list(plan_version = 2L)))))) {
    error <- expect_error(parse(bad), "no compatible control response",
                          class = "rubricllm_backend_protocol_error")
    expect_false(grepl("private config fixture", conditionMessage(error), fixed = TRUE))
  }
})
