test_that("ambiguous complete attempts require exact caller choices", {
  imported <- read_rubric_results(test_path("fixtures", "rubric-results.jsonl"))
  keys <- imported$results[c("run_id", "task_id", "attempt_id")]

  expect_error(as_score_table(imported), "Multiple complete attempts")
  expect_error(as_score_table(imported, "wide", "expected_value"), "Multiple complete")
  expect_error(as_probability_table(imported), "Multiple complete")
  expect_error(as_score_table(imported, attempt_ids = keys[2:3, ]), "at most one choice")
  expect_error(as_score_table(imported, attempt_ids = "attempt-1"), "must be a data frame")
  expect_error(as_score_table(imported, attempt_ids = keys[1, ]), "Multiple complete")
  wrong_run <- keys[2, ]
  wrong_run$run_id <- "other-run"
  expect_error(as_score_table(imported, attempt_ids = wrong_run), "must match an imported")
  wrong_run$run_id <- 1L
  expect_error(as_score_table(imported, attempt_ids = wrong_run), "character vector")

  choice <- keys[2, ]
  long <- as_score_table(imported, attempt_ids = choice)
  expect_identical(long$item_id, c("001", "001"))
  expect_identical(long$trait_id, c("organization", "evidence"))
  expect_identical(long$category_label, c("Proficient", "2"))
  expect_identical(long$modal_category_label, c(NA, "3"))
  expect_identical(long$expected_value, c(NA_real_, 6.05))
  expect_identical(long$provider_expected_index, c(NA_real_, 1.55))
  expect_identical(long$primary_score_kind, c("category_code", "expected"))
  expect_identical(attr(long, "attempts")$selected_attempt, c(TRUE, TRUE, FALSE))
  expect_identical(attr(long, "attempt_counts")$n_complete, c(1L, 2L))
  expect_null(attr(long, "export"))
  other <- as_score_table(imported, attempt_ids = keys[3, ])
  expect_identical(other$attempt_id, c("attempt-1", "attempt-2"))
  expect_identical(other$primary_score, c(2, 8))

  wide <- function(value) as_score_table(imported, "wide", value, choice)
  expect_error(as_score_table(imported, "wide", attempt_ids = choice), "explicit `value`")
  expect_error(as_score_table(imported, "wide", "score", choice), "explicit `value`")
  expect_error(as_score_table(imported, value = "primary_score"), "only to wide")
  expect_named(wide("expected_value"), c("run_id", "item_id", "trait_organization", "trait_evidence"))
  expect_identical(wide("category_label")$trait_evidence, "2")
  expect_identical(wide("numeric_category_value")$trait_evidence, 3)
  expect_identical(wide("modal_category_label")$trait_evidence, "3")
  expect_identical(wide("modal_numeric_category_value")$trait_evidence, 8)
  expect_identical(wide("expected_value")$trait_evidence, 6.05)
  expect_identical(attr(wide("expected_value"), "value"), "expected_value")
  expect_identical(wide("expected_value")$trait_organization, NA_real_)
  expect_identical(wide("modal_category_label")$trait_organization, NA_character_)
  expect_identical(wide("primary_score")$item_id, "001")
  probabilities <- as_probability_table(imported, attempt_ids = choice)
  expect_identical(probabilities$probability, c(rep(NA_real_, 4L), 0.1, 0.25, 0.65))
  expect_true(all(is.na(as_probability_table(imported, keys[3, ])$probability)))
  expect_equal(nrow(imported$results), 3L)
})

test_that("grouped attempts stay scoped to their run and retain partial outcomes", {
  imported <- read_rubric_results(test_path("fixtures", "assessment-contract-r.csv"))
  rows <- imported$results
  choice <- rows[8L, c("run_id", "task_id", "attempt_id")]
  long <- as_score_table(imported, attempt_ids = choice)
  expect_identical(long$status, rows$status)
  expect_identical(long$selected_attempt, rep(TRUE, 8L))
  expect_identical(as_score_table(imported)$selected_attempt, c(rep(TRUE, 7L), FALSE))
  expect_identical(long$error_kind[8L], "missing_output")

  wide <- as_score_table(imported, "wide", "numeric_category_value", choice)
  expect_named(wide, c("run_id", "item_id", "trait_001", "trait_002"))
  expect_identical(wide$run_id, unique(rows$run_id))
  expect_identical(wide$item_id, rep("001", 4L))
  expect_identical(wide$trait_002, c(40, 40, 40, NA_real_))
  expect_identical(attr(wide, "attempt_counts")$n_failed, c(rep(0L, 7L), 1L))
  expect_identical(attr(wide, "attempts")$request_uid, rows$request_uid)
  expect_identical(attr(wide, "attempts")$attempt_id, rows$attempt_id)

  probabilities <- as_probability_table(imported, choice)
  failed <- probabilities[probabilities$status == "invalid", ]
  expect_identical(failed$trait_id, rep("002", 2L))
  expect_identical(failed$numeric_value, c(10, 40))
  expect_identical(failed$probability, rep(NA_real_, 2L))
  expect_true(all(failed$selected_attempt))
})

test_that("analysis retains alternative failures and refuses duplicate logical cells", {
  source <- readLines(test_path("fixtures", "rubric-results.jsonl"))
  failed <- jsonlite::parse_json(source[[1L]])
  failed$status <- "errored"
  failed$error_kind <- "transport_error"
  failed[c("primary_score", "primary_score_kind")] <- list(NULL, NULL)
  retry <- failed
  retry$status <- "cancelled"
  retry$attempt_id <- "001"
  retry$error_kind <- "cancelled"
  duplicate <- jsonlite::parse_json(source[[2L]])
  duplicate$task_id <- "other-evidence-task"
  duplicate$trait_id <- "run_id"
  another_item <- jsonlite::parse_json(source[[1L]])
  another_item$task_id <- "other-organization-task"
  another_item$item_id <- "000"
  another_item$trait_id <- "organization"
  record_json <- function(row) jsonlite::toJSON(row, auto_unbox = TRUE,
                                               null = "null", digits = NA)
  path <- withr::local_tempfile(fileext = ".jsonl")
  writeLines(c(record_json(duplicate), source[[2L]], record_json(retry),
               record_json(another_item), record_json(failed)), path)
  imported <- read_rubric_results(path)
  long <- as_score_table(imported)
  expect_identical(long$attempt_id, c("attempt-1", "attempt-1", "001", "attempt-1", "attempt-1"))
  expect_identical(long$selected_attempt, c(TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(attr(long, "attempt_counts")$n_failed, c(0L, 0L, 2L, 0L))
  wide <- as_score_table(imported, "wide", "primary_score")
  expect_named(wide, c("run_id", "item_id", "trait_run_id", "trait_evidence",
                       "trait_organization"))
  expect_identical(wide$item_id, c("001", "000"))
  expect_identical(wide$trait_organization, c(NA_real_, 2))
  expect_identical(wide$trait_evidence, c(6.05, NA_real_))
  expect_identical(attr(wide, "attempts")$status, long$status)

  # Explicitly choosing a failed retry excludes a successful alternative.
  failed$attempt_id <- "003"
  writeLines(c(source[[1L]], record_json(retry), record_json(failed)), path)
  imported <- read_rubric_results(path)
  expect_identical(as_score_table(imported)$selected_attempt, c(TRUE, FALSE, FALSE))
  expect_identical(as_score_table(imported, "wide", "primary_score")$trait_organization, 2)
  choice <- imported$results[2L, c("run_id", "task_id", "attempt_id")]
  long <- as_score_table(imported, attempt_ids = choice)
  expect_identical(long$status, c("cancelled", "errored"))
  expect_identical(long$selected_attempt, c(TRUE, FALSE))
  expect_identical(attr(long, "attempt_counts")$n_attempts, 3L)
  expect_identical(attr(long, "attempt_counts")$n_failed, 2L)
  expect_identical(as_score_table(imported, "wide", "category_label", choice)$trait_organization,
                   NA_character_)

  duplicate$trait_id <- "evidence"
  writeLines(c(source[[2L]], record_json(duplicate)), path)
  imported <- read_rubric_results(path)
  expect_equal(nrow(as_score_table(imported)), 2L)
  expect_error(as_score_table(imported, "wide", "expected_value"), "Duplicate wide score cell")

  duplicate$task_id <- "rubric-task-002"
  duplicate$attempt_id <- "other-attempt"
  duplicate$item_id <- "002"
  writeLines(c(source[[2L]], record_json(duplicate)), path)
  imported <- read_rubric_results(path)
  expect_error(as_score_table(imported), "A run/task must refer to one item and trait")
})

test_that("probability tables preserve reported zeros, level order and audit references", {
  fixture <- function(name) test_path("fixtures", paste0("batch-", name))
  imported <- read_rubric_results(fixture("results-jsonl.jsonl"),
                                  export = fixture("results-jsonl-envelope.json"))
  rows <- imported$results
  tables <- list(as_score_table(imported), as_score_table(imported, "wide", "expected_value"),
                 as_probability_table(imported))
  for (table in tables) {
    expect_identical(attr(table, "export"), imported$export)
    expect_identical(attr(table, "attempts")$manifest_sha256, rows$manifest_sha256)
    expect_identical(attr(table, "attempts")$task_id, rows$task_id)
    expect_identical(attr(table, "attempts")$attempt_id, rows$attempt_id)
  }
  probability <- tables[[3L]]
  expect_identical(probability$run_id, rep("007", 5L))
  expect_identical(probability$request_uid, rows$request_uid[c(1, 1, 1, 2, 2)])
  expect_identical(probability$level_order, c(1:3, 1:2))
  expect_identical(probability$label, c("Low", "Mid", "High", "Low", "High"))
  expect_identical(probability$numeric_value, c(1, 3, 8, 0, 1))
  expect_identical(probability$probability, c(0.2, 0.6, 0.2, 0.4, 0.6))

  row <- jsonlite::parse_json(readLines(fixture("results-jsonl.jsonl"))[[1L]])
  labels <- c("002", "élevé", "001")
  for (i in seq_along(labels)) {
    row$resolved_levels[[i]]$label <- labels[[i]]
    row$probabilities[[i]]$level_label <- labels[[i]]
    row$probabilities[[i]]$probability <- c(0, 0.25, 0.75)[[i]]
  }
  row$category_label <- labels[[1L]]
  row$modal_category_label <- labels[[3L]]
  row$modal_numeric_category_value <- 8
  row$expected_value <- row$primary_score <- 6.75
  row$raw_response_path <- "captures/synthetic.json"
  row$prompt_path <- "prompts/synthetic.txt"
  path <- withr::local_tempfile(fileext = ".jsonl")
  writeLines(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA), path)
  probability <- as_probability_table(read_rubric_results(path))
  expect_identical(probability$label, labels)
  expect_identical(probability$probability, c(0, 0.25, 0.75))
  expect_identical(probability$raw_response_path, rep(row$raw_response_path, 3L))
  expect_identical(probability$prompt_path, rep(row$prompt_path, 3L))
})

test_that("empty partial exports yield typed views with the original export cut", {
  fixture <- function(name) test_path("fixtures", paste0("batch-partial", name))
  imported <- read_rubric_results(fixture(".jsonl"), export = fixture("-envelope.json"))
  long <- as_score_table(imported)
  wide <- as_score_table(imported, "wide", "category_label")
  probabilities <- as_probability_table(imported)
  for (table in list(long, wide, probabilities)) {
    expect_equal(nrow(table), 0L)
    expect_identical(attr(table, "export"), imported$export)
    expect_identical(attr(table, "attempt_counts")$n_failed, integer())
    expect_identical(attr(table, "attempts")$attempt_id, character())
  }
  expect_named(wide, c("run_id", "item_id"))
  expect_identical(long$selected_attempt, logical())
  expect_identical(probabilities$label, character())
  expect_identical(probabilities$probability, numeric())
})
test_that("Batch score tables retain every planned essay and trait without adding attempts", {
  path <- system.file("extdata", "rubric-results-partial-r.csv", package = "rubricLLM")
  results <- read_rubric_results(path)$results
  fields <- c("run_id", "task_id", "item_id", "trait_id", "request_uid")
  absent <- results[rep(1L, 2L), fields]
  absent$item_id <- c("002", "001")
  absent$trait_id <- c("evidence", "reasoning")
  absent$task_id <- c("planned-002", "planned-reasoning")
  absent$request_uid[1L] <- "physical-002"
  plan <- rbind(results[fields], absent)
  plan$requested_model <- rep(results$model[[1L]], nrow(plan))
  report <- structure(list(assessments = plan, results = results,
                           cut = list(run_id = results$run_id[[1L]], bundle_id = "named-cut")),
                      class = "rubric_batch_coverage")

  long <- as_score_table(report)
  expect_identical(long$task_id, plan$task_id)
  expect_identical(tail(long$attempt_id, 2L), rep(NA_character_, 2L))
  expect_true(all(is.na(tail(long$primary_score, 2L))))
  expect_equal(nrow(attr(long, "attempts")), nrow(results))
  expect_identical(attr(long, "bundle_id"), "named-cut")
  expect_identical(attr(long, "planned_assessments"), plan)

  wide <- as_score_table(report, layout = "wide", value = "primary_score")
  expect_identical(wide$item_id, c("001", "002"))
  expect_true(all(is.na(wide$trait_reasoning)))
  expect_true(all(is.na(wide[wide$item_id == "002", startsWith(names(wide), "trait_")])))
  expect_false(any(as_probability_table(report)$item_id == "002"))

  report$results <- results[FALSE, ]
  expect_identical(as_score_table(report)$task_id, plan$task_id)
  expect_identical(nrow(attr(as_score_table(report), "attempts")), 0L)
  expect_true(all(is.na(as_score_table(report, "wide", "primary_score")$trait_evidence)))
})
