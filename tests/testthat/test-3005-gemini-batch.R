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
  identity <- list(package_version = "0.1.0a3", package_payload_sha256 = paste(rep("a", 64), collapse = ""))
  pin <- list(version = "0.1.0a3", package_payload_sha256 = identity$package_payload_sha256)
  local_mocked_bindings(installed_backend_identity = function(...) identity,
                        read_backend_pin = function(...) pin)
  expect_true(batch_gemini_prepare_remote(wire, list()))
  expect_false(batch_gemini_prepare_remote(utils::modifyList(wire, list(prompt = list(structured_output = "text"))), list()))
  identity$package_payload_sha256 <- paste(rep("b", 64), collapse = "")
  expect_false(batch_gemini_prepare_remote(wire, list()))
  identity <- NULL
  expect_false(batch_gemini_prepare_remote(wire, list()))
})
