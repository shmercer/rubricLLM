test_that("the installed CLI version line matches the bundled pin", {
  expect_identical(check_backend_version("judgmentllm 0.1.0a3\n"), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a3\r\n"), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a3"), "0.1.0a3")
})

test_that("other versions receive an actionable compatibility error", {
  error <- expect_error(
    check_backend_version("judgmentllm 0.1.0a4\n"),
    "Unsupported JudgmentLLM version 0\\.1\\.0a4.*reviewed JudgmentLLM 0\\.1\\.0a3 wheel",
    class = "rubricllm_unsupported_backend_version"
  )
  expect_identical(error$version, "0.1.0a4")
  expect_identical(error$expected_version, "0.1.0a3")
  expect_error(
    check_backend_version("judgmentllm 0.1.0a3+local\n"),
    class = "rubricllm_unsupported_backend_version"
  )
})

test_that("invalid version output is rejected without echoing it", {
  for (stdout in list(NA_character_, character(), "", "0.1.0a3",
                      '{"version":"0.1.0a3"}',
                      "judgmentllm 0.1.0a3\nextra output\n")) {
    expect_error(
      check_backend_version(stdout),
      "^Expected one JudgmentLLM version line",
      class = "rubricllm_invalid_backend_version"
    )
  }
})
