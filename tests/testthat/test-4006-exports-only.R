test_that("a fresh archive can be analyzed from the two portable files alone", {
  archive <- withr::local_tempdir()
  fixtures <- test_path("fixtures", c("batch-results-jsonl.jsonl", "batch-results-jsonl-envelope.json"))
  files <- file.path(archive, c("results.jsonl", "export.json"))
  expect_true(all(file.copy(fixtures, files)))
  expect_setequal(list.files(archive), basename(files))

  original <- file.path(archive, "absent-original")
  recorded <- jsonlite::read_json(files[[2L]])$artifacts$store
  writeLines(gsub(recorded, original, readLines(files[[2L]]), fixed = TRUE), files[[2L]])
  expect_false(file.exists(original))
  local_mocked_bindings(
    rubricllm_backend = function(...) stop("Archive analysis must run without JudgmentLLM."),
    .package = "rubricLLM"
  )
  archived <- read_rubric_results(files[[1L]], export = files[[2L]])
  expect_identical(archived$results$run_id, c("007", "007"))
  expect_identical(archived$results$item_id, c("001", "001"))
  expect_identical(archived$results$trait_id, c("evidence", "clarity"))
  scores <- as_score_table(archived, layout = "wide", value = "primary_score")
  expect_equal(scores$trait_evidence, 3.6)
  expect_equal(scores$trait_clarity, 0.6)
})
