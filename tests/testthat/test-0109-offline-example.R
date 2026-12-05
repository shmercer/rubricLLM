test_that("the packaged example inputs agree with the synthetic export", {
  extdata <- system.file("extdata", package = "rubricLLM", mustWork = TRUE)
  responses <- rubric_responses(read.csv(
    file.path(extdata, "example-responses.csv"), colClasses = "character",
    fileEncoding = "UTF-8"
  ))
  rubric <- read_rubric(file.path(extdata, "example-rubric.csv"))
  results <- read_rubric_results(file.path(extdata, "rubric-results-r.csv"))$results
  categories <- summary(rubric)

  expect_identical(responses$ID, c("001", "002"))
  expect_match(responses$text[[1L]], "\n", fixed = TRUE)
  expect_identical(rubric, read_rubric(file.path(extdata, "example-rubric.md")))
  expect_identical(unique(results$item_id), responses$ID[1L])
  expect_identical(unique(results$trait_id), unique(categories$trait_id))
  for (i in seq_len(nrow(results))) {
    trait <- categories$trait_id == results$trait_id[[i]]
    scale <- categories[trait, c("label", "numeric_value")]
    rownames(scale) <- NULL
    expect_identical(results$resolved_levels[[i]], scale)
  }
})
