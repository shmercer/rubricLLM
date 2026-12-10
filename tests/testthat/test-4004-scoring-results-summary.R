test_that("a grouped cut summarizes logical evidence and physical usage offline", {
  rows <- read_rubric_results(test_path("fixtures", "batch-results-jsonl.jsonl"))$results
  invalid <- rows[2L, ]
  invalid$item_id <- "002"
  invalid$task_id <- "missing-score"
  invalid$request_uid <- "request-2"
  invalid$status <- "invalid"
  invalid$primary_score_kind <- NA_character_
  invalid[c("expected_value", "primary_score", "modal_numeric_category_value",
            "provider_expected_index")] <- NA_real_
  invalid$modal_category_label <- NA_character_
  invalid$probabilities <- I(list(NULL))
  other <- rows[1L, ]
  other$item_id <- "003"
  other$task_id <- "another-score"
  other$request_uid <- "request-3"
  rows <- rbind(rows, invalid, other)
  rows$provider <- "openai"
  rows$endpoint <- "decisions"
  rows$mode <- "live"
  rows$category_label <- NA_character_
  rows$numeric_category_value <- NA_real_
  rows$confidence[1L] <- 0
  rows$input_tokens <- c(120, 120, NA, 30)

  # Exercise the same physical projection used by the verified reader.
  manifest <- list(run_id = "007", source_manifest_sha256 = strrep("a", 64L),
                   bundle_id = strrep("b", 64L))
  rows$manifest_sha256 <- manifest$source_manifest_sha256
  submissions <- c("submission-1", "submission-1", "submission-2", "submission-3")
  identities <- Map(function(request, attempt, submission) {
    list(run_id = manifest$run_id, request_uid = request, attempt_id = attempt,
         submission_id = submission)
  }, rows$request_uid, rows$attempt_id, submissions)
  questions <- Map(function(identity, task_id, trait_id) {
    list(identity = identity, question = list(kind = "score", task_id = task_id,
                                              trait_id = trait_id))
  }, identities, rows$task_id, rows$trait_id)
  charge <- list(amount = "0.0000", currency = "USD", source = "provider_response")
  physical <- Map(function(identity, input, cost) {
    list(identity = identity, invocation_evidence = "known",
         selected_usage = list(input_tokens = input, output_tokens = 0, reported_cost = cost))
  }, identities[!duplicated(submissions)], list(120, NULL, 30), list(charge, NULL, charge))
  usage <- decisions_usage_rows(list(manifest = manifest, physical = physical,
                                     questions = questions))
  cut <- structure(list(results = rows, usage = usage, handoff_sha256 = strrep("c", 64L),
                        bundle_id = manifest$bundle_id), class = "rubric_scoring_results")
  local_mocked_bindings(run_backend_process = function(...) stop("Unexpected backend call"))

  overview <- summary(cut)
  expect_identical(overview$handoff_sha256, cut$handoff_sha256)
  expect_identical(overview$bundle_id, cut$bundle_id)
  expect_identical(overview$source_manifest_sha256, manifest$source_manifest_sha256)
  expect_equal(as.vector(overview$outcomes), c(3L, 1L))
  expect_identical(names(overview$outcomes), c("complete", "invalid"))
  expect_identical(overview$scores$n_scores, c(2L, 1L))
  expect_identical(overview$scores$min_score, c(3.6, 0.6))
  expect_identical(overview$evidence, c(native_probabilities = 3L, reported_confidence = 1L,
                                        reported_selection = 0L))
  expect_equal(as.vector(overview$invocations), 3L)
  expect_identical(overview$tokens$n_submissions_reporting, c(2, 3, 0, 0, 0, 0))
  expect_identical(overview$tokens$total, c(NA_real_, 0, rep(NA_real_, 4L)))
  expect_identical(overview$reported_charges$reported_cost_amount, "0.0000")
  expect_identical(overview$reported_charges$n_submissions, 2L)
  expect_identical(overview$n_submissions_without_reported_charge, 1L)
  expect_identical(overview$estimated_cost, NA_real_)
  expect_output(print(overview), "Estimated cost unavailable")

  scores <- as_score_table(cut)
  probabilities <- as_probability_table(cut)
  expect_identical(scores$confidence, c(0, NA_real_, NA_real_, NA_real_))
  expect_true(all(is.na(scores$category_label)))
  expect_identical(probabilities$numeric_value[1:3], c(1, 3, 8))
  expect_identical(probabilities$probability[1:3], c(0.2, 0.6, 0.2))
  expect_true(all(is.na(probabilities$probability[probabilities$status == "invalid"])))
  for (table in list(scores, probabilities, scoring_usage(cut))) {
    expect_identical(attr(table, "handoff_sha256"), cut$handoff_sha256)
  }
  expect_identical(scoring_usage(cut)$n_score_slots, c(2L, 1L, 1L))
  expect_identical(scoring_usage(cut)$input_tokens, c(120, NA_real_, 30))
  expect_identical(cut$results, rows)
  expect_identical(cut$usage, usage)

  # A fully reported counter is summed once per submission.
  cut$usage$input_tokens[2L] <- 0
  expect_identical(summary(cut)$tokens$total[1L], 150)
})
