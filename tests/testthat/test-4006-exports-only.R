test_that("a fresh archive can be analyzed from the two portable files alone", {
  archive <- withr::local_tempdir()
  fixtures <- test_path("fixtures", c("batch-results-jsonl.jsonl", "batch-results-jsonl-envelope.json"))
  files <- file.path(archive, c("results.jsonl", "export.json"))
  expect_true(all(file.copy(fixtures, files)))
  expect_setequal(list.files(archive), basename(files))

  original <- file.path(archive, "absent-original")
  expect_false(file.exists(original))
  local_mocked_bindings(
    rubricllm_backend = function(...) stop("Archive analysis must run without JudgmentLLM."),
    .package = "rubricLLM"
  )
  control <- jsonlite::read_json(files[[2L]])
  for (store in c(original, "C:\\Study archive\\absent-original")) {
    move_path <- function(path) {
      if (!is.null(path)) sub(control$artifacts$store, store, path, fixed = TRUE)
    }
    envelope <- control
    envelope$artifacts <- lapply(control$artifacts, move_path)
    envelope$data$files[[1L]]$path <- move_path(control$data$files[[1L]]$path)
    # Write a valid Windows-style control document even when the test runs on Unix.
    json <- gsub("\n", "\r\n", rubric_encode_json(envelope), fixed = TRUE)
    writeBin(charToRaw(paste0(json, "\r\n")), files[[2L]])

    archived <- read_rubric_results(files[[1L]], export = files[[2L]])
    expect_identical(archived$export$artifacts$store, store)
    expect_identical(archived$results$run_id, c("007", "007"))
    expect_identical(archived$results$item_id, c("001", "001"))
    expect_identical(archived$results$trait_id, c("evidence", "clarity"))
    expect_identical(archived$results$input_tokens, rep(NA_real_, 2L))
    scores <- as_score_table(archived, layout = "wide", value = "primary_score")
    expect_equal(scores$trait_evidence, 3.6)
    expect_equal(scores$trait_clarity, 0.6)
  }
})
