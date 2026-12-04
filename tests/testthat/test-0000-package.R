test_that("planning package loads without a backend", {
  expect_true(isNamespaceLoaded("rubricLLM"))
  expect_s3_class(utils::packageVersion("rubricLLM"), "package_version")
})
