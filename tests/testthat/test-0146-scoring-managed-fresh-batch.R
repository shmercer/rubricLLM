test_that("an incompatible managed Batch option leaves a fresh scoring run available", {
  skip_if(!identical(Sys.getenv("RUBRICLLM_TEST_F16_MANAGED"), "true"),
          "Use an isolated home with the verified managed kit and provider networking disabled.")
  expect_false(any(nzchar(Sys.getenv(c("RUBRICLLM_BACKEND", "OPENAI_API_KEY",
                                       "ANTHROPIC_API_KEY", "GEMINI_API_KEY")))))
  setup <- check_setup(quiet = TRUE, details = TRUE)
  expect_identical(setup$backend$kit, "current")
  expect_identical(setup$build$status, "verified")
  console <- setup$backend$executable
  folder <- withr::local_tempdir()
  responses <- rubric_responses(data.frame(ID = "001", text = "The garden provides shade."))
  rubric <- rubric_spec("garden", "Garden proposal", list(
    rubric_trait("evidence", "Evidence", "Does it name an observation?", c(No = 0, Yes = 1))
  ))
  spec <- scoring_spec("openai", "responses", "gpt-6-luna", responses, rubric,
    capture = "full", generation = generation_spec(max_output_tokens = 512L),
    execution = execution_spec("batch_native", grouping = "independent", explanations = FALSE,
                               cache_policy = "off"),
    prompt = prompt_spec(structured_output = "native", native_mechanism = "openai.responses.text.format"))

  project <- function(command, store, ...) {
    response <- processx::run(console, c("runs", command, paste0("--store=", store), ..., "--json"),
                              timeout = 60000)
    payload <- jsonlite::fromJSON(response$stdout, simplifyVector = FALSE)
    expect_identical(payload$status, "ok")
    payload$data
  }
  for (existing in c(FALSE, TRUE)) {
    label <- if (existing) "existing project" else "empty project"
    store <- file.path(folder, label)
    if (existing) project("project-reserve", store, "--run=neighbor")
    before <- project("project-list", store)$runs
    expect_identical(length(before), as.integer(existing), info = label)
    expect_error(prepare_scoring_batch(spec, store, gemini_stream_result_file = TRUE, progress = FALSE),
                 "Streamed result Files require native JSON Schema scoring on Gemini Developer Batch",
                 class = "rubricllm_scoring_batch_unsupported")
    after <- project("project-list", store)$runs
    expect_identical(file.exists(store), existing, info = label)
    expect_identical(after, before, info = label)

    corrected <- prepare_scoring_batch(spec, store, gemini_stream_result_file = FALSE, progress = FALSE)
    reopened <- read_scoring_run(store)
    saved <- project("project-list", store)$runs
    scoring <- Filter(function(claim) identical(claim$slot, "rubric"), saved)
    expect_identical(length(scoring), 1L, info = label)
    expect_identical(scoring[[1L]]$state, "published", info = label)
    expect_identical(scoring[[1L]]$run_id, corrected$run_id, info = label)
    expect_identical(setdiff(saved, scoring), before, info = label)
    expect_identical(reopened$run_id, corrected$run_id, info = label)
    batch <- scoring_status(reopened)$data$batch
    expect_identical(batch$accepted_jobs, 0L, info = label)
    expect_identical(batch$unresolved_operations, 0L, info = label)
  }
})
