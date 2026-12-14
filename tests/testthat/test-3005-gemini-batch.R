test_that("configured Gemini routing recognizes both wire and saved handle forms", {
  wire <- list(provider = "gemini", endpoint = "models.generate_content",
               model = "gemini-3.5-flash-lite", execution = list(mode = "batch_native"))
  expect_true(batch_gemini_route(wire))
  handle <- list(provider = wire$provider, endpoint = wire$endpoint,
                 model = "gemini-3.8-flash", mode = "batch_native")
  expect_true(batch_gemini_route(handle))
  expect_false(batch_gemini_route(utils::modifyList(handle, list(model = "other"))))
  expect_false(batch_gemini_route(utils::modifyList(handle, list(mode = "live"))))
  expect_false(batch_gemini_route(utils::modifyList(handle, list(provider = "openai"))))
})

test_that("Gemini remote preparation is selected only by native format and exact identity", {
  wire <- list(provider = "gemini", endpoint = "models.generate_content",
               model = "gemini-3.8-flash", execution = list(mode = "batch_native"),
               prompt = list(structured_output = "native"))
  identity <- list(package_version = "0.1.0a3", package_payload_sha256 = "")
  local_mocked_bindings(installed_backend_identity = function(...) identity)
  for (role in ordinary_gemini_batch_roles) {
    identity$package_payload_sha256 <- read_backend_pin(role)$package_payload_sha256
    expect_true(batch_gemini_prepare_remote(wire, list()))
    expect_false(batch_gemini_prepare_remote(
      utils::modifyList(wire, list(prompt = list(structured_output = "text"))), list()
    ))
  }
  identity$package_payload_sha256 <- read_backend_pin("named_batch_audit_backend")$package_payload_sha256
  expect_false(batch_gemini_prepare_remote(wire, list()))
  identity$package_payload_sha256 <- paste(rep("b", 64), collapse = "")
  expect_false(batch_gemini_prepare_remote(wire, list()))
  identity <- NULL
  expect_false(batch_gemini_prepare_remote(wire, list()))
})

test_that("Gemini study settings retain explicit defaults and all typed levels", {
  levels <- list("gemini-3.5-flash-lite" = c("minimal", "low", "medium", "high"),
                 "gemini-3.8-flash" = c("medium", "low", "high"))
  for (model in names(levels)) {
    for (effort in c(list(NULL), as.list(levels[[model]]))) {
      for (order in c("together", "scores_first", "explanations_first")) {
        spec <- scoring_spec("gemini", "models.generate_content", model, "items.jsonl",
          "rubric.json", generation = generation_spec(max_output_tokens = 128L, effort = effort),
          prompt = prompt_spec(structured_output = "native", output_order = order,
                                native_mechanism = "gemini.generate_content.response_json_schema"),
          execution = execution_spec(mode = "batch_native", grouping = "grouped", explanations = TRUE))
        wire <- jsonlite::parse_json(scoring_json(spec))
        expect_identical(wire$generation, c(list(max_output_tokens = 128L),
          if (!is.null(effort)) list(reasoning = list(effort = effort))))
        expect_identical(wire$prompt$output_order, order)
      }
    }
  }
})
