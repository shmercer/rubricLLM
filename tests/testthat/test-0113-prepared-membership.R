test_that("prepared scoring verifies complete physical grouping and native rubric schema", {
  fixture <- prepared_fixture_rubric(c("01", "02", "03"))
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", "items.csv", fixture,
    execution = execution_spec("batch_native", grouping = "grouped", groups = list(c("03", "01"), "02"),
                               explanations = TRUE, cache_policy = "off"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format"),
    capture = "full")
  commitment <- function(text) {
    bytes <- charToRaw(enc2utf8(text))
    list(sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE), byte_length = length(bytes))
  }
  make_entry <- function(ids, ordinal, schema = prepared_fixture_schema(ids, TRUE), mode = "explicit") {
    prompt <- "Synthetic rubric and essay."
    prompt_hash <- commitment(prompt)
    body <- list(model = spec$model, input = list(list(role = "user",
      content = list(list(type = "input_text", text = prompt)))),
      text = list(format = list(type = "json_schema", strict = TRUE, schema = schema)))
    if (!is.null(mode)) body$prompt_cache_options <- list(mode = mode)
    payload <- rubric_encode_json(body)
    key <- commitment(paste("member", ordinal))$sha256
    row <- commitment(paste0('{"custom_id":"', key,
      '","method":"POST","url":"/v1/responses","body":', payload, "}\n"))
    list(request_uid = paste0("request-", ordinal), attempt_id = paste0("attempt-", ordinal),
         dependency_sha256 = prompt_hash$sha256, membership_sha256 = prompt_hash$sha256,
         response_sha256 = prompt_hash$sha256, left_response_sha256 = NULL,
         right_response_sha256 = NULL, exemplar_ids = list(),
         tasks = lapply(ids, function(id) list(schema_version = 1L, task_id = paste0("task-", id),
           item_id = "001", trait_id = id, pair_uid = NULL, pair_id = NULL)),
         prompt = prompt_hash, prompt_text = prompt, payload_text = payload,
         payload = commitment(payload), output_format = "native_json_schema", decisions = NULL,
         batch_member = list(shard_id = "shard", member_key = key, position = ordinal - 1L,
                             row_sha256 = row$sha256, row_bytes = row$byte_length))
  }
  first <- make_entry(c("03", "01"), 1L)
  second <- make_entry("02", 2L)
  data <- list(prepared_request_preview_version = 1L, availability = "exact",
    preparation_run_id = "preview", provider = "openai", endpoint = "responses",
    model = spec$model, mode = "batch_native", task_kind = "rubric",
    wire_format = "openai-native-batch-v1", requests = list(first, second))
  envelope <- preflight_envelope("templates preview", data)
  local_mocked_bindings(
    discover_scoring_backend = function(...) list(executable = "fixture", version = "0.1.0a3"),
    installed_backend_identity = function(...) {
      pin <- read_backend_pin(managed_study_backend_role)
      list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
    },
    run_backend_process = function(executable, args, ...) {
      if (identical(args, c("templates", "preview", "--help"))) {
        return(list(status = 0L, stdout = "  --prepared  Inspect offline."))
      }
      preflight_process(envelope)
    }
  )
  preview <- function(trait = NULL) preview_scoring(spec, "001", trait, backend = "fixture", prepared = TRUE)
  expect_length(preview()$data$requests, 2L)
  envelope$data$requests <- list(first)
  expect_identical(vapply(preview("01")$data$requests[[1L]]$tasks, `[[`, "", "trait_id"), c("03", "01"))
  expect_error(preview(), class = "rubricllm_backend_protocol_error")
  envelope$data$requests <- list(make_entry("01", 1L))
  expect_error(preview("01"), class = "rubricllm_backend_protocol_error")

  reject <- function(entries) {
    envelope$data$requests <<- entries
    expect_error(preview(), class = "rubricllm_backend_protocol_error")
  }
  reject(list(first, make_entry("03", 2L)))
  reject(list(first, make_entry("99", 2L)))
  reject(list(make_entry(c("03", "02"), 1L), make_entry("01", 2L)))
  repeated <- second
  repeated$tasks[[1L]]$task_id <- first$tasks[[1L]]$task_id
  reject(list(first, repeated))
  different_item <- second
  different_item$tasks[[1L]]$item_id <- "002"
  reject(list(first, different_item))
  reject(list(first, make_entry("02", 2L, prepared_fixture_schema("02"))))
  reject(list(first, make_entry("02", 2L, prepared_fixture_schema("03", TRUE))))
  invalid_label <- prepared_fixture_schema("02", TRUE)
  invalid_label$properties$scores$items$anyOf[[1L]]$properties$category_label$enum[[2L]] <- "wrong"
  reject(list(first, make_entry("02", 2L, invalid_label)))
  contradiction <- prepared_fixture_schema("02", TRUE)
  contradiction$properties$scores$items$anyOf[[1L]]$properties$category_label$const <- "wrong"
  reject(list(first, make_entry("02", 2L, contradiction)))
  too_short <- prepared_fixture_schema("02", TRUE)
  too_short$properties$scores$items$anyOf[[1L]]$properties$explanation$maxLength <- 0L
  reject(list(first, make_entry("02", 2L, too_short)))
  reject(list(first, make_entry("02", 2L, mode = NULL)))
  reject(list(first, make_entry("02", 2L, mode = "auto")))

  spec$execution$grouping <- "auto"
  spec$execution$groups <- NULL
  spec$execution$max_traits_per_request <- 2L
  envelope$data$requests <- list(make_entry(c("01", "02"), 1L), make_entry("03", 2L))
  expect_length(preview()$data$requests, 2L)
  reject(list(first, second))
})

test_that("prepared Decisions grouping applies numeric wire question limits", {
  ids <- sprintf("%02d", seq_len(12L))
  rubric <- prepared_fixture_rubric(ids)
  spec <- scoring_spec("gemini", "decisions", "gemini-decision-1", "items.csv", rubric, 4L,
    execution = execution_spec(request_grouping = list(mode = "auto", max_questions_per_request = 12L)))
  selection <- prepared_preview_selection(scoring_wire(spec), "007", "01")
  selection$traits <- setNames(rubric$traits, ids)
  request <- function(traits) list(tasks = lapply(traits, function(id) list(trait_id = id, task_id = id)))
  expect_true(valid_prepared_membership(list(request(ids[1:4])), selection))
  spec$execution$request_grouping$max_questions_per_request <- 8L
  wire <- scoring_wire(spec)
  selection$question_grouping <- wire$execution$request_grouping
  expect_false(valid_prepared_membership(list(request(ids)), selection))
})
