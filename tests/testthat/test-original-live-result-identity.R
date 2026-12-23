test_that("a changed rubric value cannot join the physical results cut by IDs alone", {
  run <- list(run_id = "witness", provider = "openai", endpoint = "responses",
              model = "gpt-6-luna", mode = "live")
  seal <- paste(rep("a", 64), collapse = "")
  manifest <- list(source_manifest_sha256 = seal, result_high_water_mark = 11L)
  template <- jsonlite::parse_json(readLines(test_path("fixtures", "rubric-results.jsonl"), n = 1L))
  row <- modifyList(template, c(run, list(manifest_sha256 = seal, request_uid = "request",
                                        attempt_id = "attempt", task_id = "task")), keep.null = TRUE)
  json <- function(record) jsonlite::toJSON(record, auto_unbox = TRUE, null = "null", digits = NA)
  line <- json(row)
  links <- data.frame(task_id = "task", result_seq = 11L, attempt_id = "attempt", request_uid = "request",
                      result_sha256 = original_scoring_result_sha(line, row, function() stop("digest")))
  directory <- normalizePath(withr::local_tempdir(), winslash = "/")
  work <- withr::local_tempdir()
  snapshot <- function(line, name) {
    raw <- charToRaw(paste0(line, "\n"))
    hash <- digest::digest(raw, algo = "sha256", serialize = FALSE)
    relative <- file.path("objects", substr(hash, 1L, 2L), hash)
    path <- file.path(directory, relative)
    dir.create(dirname(path), recursive = TRUE)
    writeBin(raw, path)
    original_scoring_snapshot(list(sha256 = hash, byte_length = length(raw), path = path),
      directory, work, name, function() stop("Fixture artifact verification failed."))
  }
  read_cut <- function(path) original_scoring_rows(path, 1L, links, run, manifest,
    plan = NULL, work = work, on_chunk = NULL, chunk_size = 1L)

  expect_identical(read_cut(snapshot(line, "original.jsonl"))$results$primary_score, 2)
  # Keep a valid scientific row and a valid artifact digest, but change the
  # score linked by the original physical companion.
  row$category_label <- "Advanced"
  row$numeric_category_value <- 3
  row$primary_score <- 3
  expect_identical(rubric_result_frame(list(row))$primary_score, 3)
  expect_error(read_cut(snapshot(json(row), "changed.jsonl")), class = "rubricllm_run_identity_error")
})
