test_that("Batch retry rejects live and unsupported providers before backend selection", {
  run <- list(provider = "anthropic", endpoint = "messages",
              model = "claude-haiku-5-5", mode = "live")
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    scoring_run_backend = function(...) stop("unexpected backend selection")
  )
  expect_error(retry_scoring_batch("store"), "one ordinary direct",
               class = "rubricllm_scoring_batch_unsupported")
  run <- list(provider = "openai", endpoint = "responses",
              model = "gpt-6-luna", mode = "live")
  expect_error(retry_scoring_batch("store"), "native Batch",
               class = "rubricllm_scoring_batch_unsupported")
})

test_that("An empty verified selection leaves no Anthropic retry claim", {
  run <- list(provider = "anthropic", store = withr::local_tempdir())
  local_mocked_bindings(
    batch_retry_inspect = function(...) list(
      requests = data.frame(item_id = "007", eligible = FALSE, reason = "other_provider_outcome"),
      request_uids = "request-007"
    )
  )
  expect_error(batch_retry_selection(run, NULL, list(), NULL, list()),
               "No original requests have a verified eligible failure",
               class = "rubricllm_batch_retry_selection_error")
  expect_false(dir.exists(batch_retry_directory(run)))
})
