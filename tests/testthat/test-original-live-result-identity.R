test_that("a changed rubric value cannot join the physical results cut by IDs alone", {
  run <- list(run_id = "witness", provider = "openai", endpoint = "responses",
              model = "gpt-6-luna", mode = "live")
  seal <- paste(rep("a", 64), collapse = "")
  manifest <- list(source_manifest_sha256 = seal, result_high_water_mark = 11L)
  row <- c(run, list(schema_version = 1L, manifest_sha256 = seal, request_uid = "request",
                     attempt_id = "attempt", task_id = "task", primary_score = 2))
  line <- jsonlite::toJSON(row, auto_unbox = TRUE)
  member <- list(task_id = "task", result_seq = 11L,
                 result_sha256 = original_scoring_result_sha(line, row, function() stop("digest")))
  physical <- list(list(attempt_id = "attempt", request_uid = "request", members = list(member)))

  row$primary_score <- 3
  raw <- charToRaw(paste0(jsonlite::toJSON(row, auto_unbox = TRUE), "\n"))
  artifact <- list(sha256 = digest::digest(raw, algo = "sha256", serialize = FALSE),
                   byte_length = length(raw))
  path <- tempfile()
  on.exit(unlink(path))
  writeBin(raw, path)

  expect_error(original_scoring_rows(path, artifact, 1L, physical, run, manifest),
               class = "rubricllm_run_identity_error")
})
