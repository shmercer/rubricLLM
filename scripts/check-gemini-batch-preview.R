# Run with the installed package and hash-verified console under socket isolation.
library(rubricLLM)

check_gemini_batch_preview <- function(console) {
  directory <- tempfile("gemini-batch-preview-")
  dir.create(directory)
  before <- setwd(directory)
  on.exit({
    setwd(before)
    unlink(directory, recursive = TRUE)
  })

  essay <- "  Synthetic caf\u00e9.\nSecond line.  "
  anchor <- "Synthetic exemplar: two observations."
  write_item <- function(text) {
    writeLines(jsonlite::toJSON(list(schema_version = 1L, item_id = "007", text = text),
                               auto_unbox = TRUE), "items.jsonl", useBytes = TRUE)
  }
  write_item(essay)
  rubric <- rubric_spec("001", "Fixture", lapply(c("01", "02"), function(id) {
    rubric_trait(id, paste("Trait", id), paste("Protected trait", id),
      list(rubric_level("00", "Basic evidence.", 1), rubric_level("01", "Strong evidence.", 7)))
  }))
  writeLines(c("Assess this response.", "{{ rubric }}", "{{ exemplars }}",
               "{{ output_instructions }}", "{{ response }}"), "prompt.txt")

  cli <- function(args, status = 0L) {
    result <- rubricLLM:::run_backend_process(console, c(args, "--json"),
      env = c(rubricLLM:::backend_process_env(), PYTHONUTF8 = "1", PYTHONDONTWRITEBYTECODE = "1"))
    stopifnot(identical(result$status, status))
    jsonlite::parse_json(result$stdout)
  }
  artifact_bytes <- function(run_dir, artifact) {
    path <- file.path(run_dir, artifact$relative_path)
    bytes <- readBin(path, "raw", n = file.size(path))
    stopifnot(length(bytes) == artifact$byte_length,
              identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), artifact$sha256))
    bytes
  }
  for (model in c("gemini-3.5-flash-lite", "gemini-3.8-flash")) {
    spec <- scoring_spec("gemini", "models.generate_content", model, "items.jsonl", rubric,
      prompt = prompt_spec(file = "prompt.txt", structured_output = "native",
        output_order = "together", native_mechanism = "gemini.generate_content.response_json_schema"),
      generation = generation_spec(max_output_tokens = 128L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped",
        groups = list(c("02", "01")), cache_policy = "off", explanations = FALSE),
      exemplars = list(rubric_exemplar("008", anchor, scores = c("01" = "00", "02" = "01"))),
      capture = "full", output_path = "unused-output")
    writeLines(scoring_json(spec), "scoring.json", useBytes = TRUE)
    preview_args <- c("templates", "preview", "--config", "scoring.json", "--item-id", "007",
                      "--trait", "01")
    original_files <- list.files(all.files = TRUE)
    report <- preview_scoring(spec, "007", "01", backend = console)
    direct <- cli(preview_args)
    stopifnot(identical(attr(report, "backend_version"), "0.1.0a3"),
              identical(attr(report, "exit_status"), 0L))
    attr(report, "backend_version") <- attr(report, "exit_status") <- NULL
    view <- report$data
    stopifnot(identical(report, direct), identical(view$gemini_batch_preview_version, 1L),
              identical(view$availability, "exact"),
              all(vapply(c(essay, anchor, "Protected trait 01", "Protected trait 02"),
                         grepl, logical(1), x = view$text, fixed = TRUE)),
              identical(view, preview_scoring(spec, "007", "02", backend = console)$data))

    refusal <- cli(c(preview_args, "--prepared"), status = 2L)
    r_refusal <- tryCatch(preview_scoring(spec, "007", "01", backend = console, prepared = TRUE),
                          error = identity)
    stopifnot(identical(refusal$error$category, "unsupported_capability"), !length(refusal$data),
              inherits(r_refusal, "rubricllm_backend_command_error"),
              identical(r_refusal$category, refusal$error$category),
              identical(list.files(all.files = TRUE), original_files))

    # Seal a separate local V16 fixture and inspect its exported audit.
    store <- c("--store", model, "--run", "fixture")
    prepared <- cli(c("batch", "prepare", "--config", "scoring.json", store, "--enable-remote"))
    stopifnot(identical(prepared$data$batch$accepted_jobs, 0L))
    audit <- cli(c("results", "provenance", store))$data$manifest
    stopifnot(identical(audit$schema_version, 4L))
    members <- Filter(function(file) identical(file$name, "members.jsonl"), audit$files)
    stopifnot(length(members) == 1L, identical(members[[1L]]$rows, 1L))
    run_dir <- prepared$artifacts$run_directory
    member <- jsonlite::parse_json(rawToChar(artifact_bytes(run_dir, members[[1L]]$artifact)))
    prompt_bytes <- artifact_bytes(run_dir, member$preparation$prompt)
    stopifnot(identical(charToRaw(enc2utf8(view$text)), prompt_bytes))
    cat(sprintf("Gemini Developer Batch %s: exact CLI and sealed prompt bytes, prepared refusal.\n",
                model))
  }

  write_item("`/synthetic/private/fixture.txt`")
  withheld <- preview_scoring(spec, "007", "01", backend = console)$data
  stopifnot(identical(withheld, cli(preview_args)$data),
            identical(withheld$availability, "withheld"), identical(withheld$text, "[withheld]"))
  cat("Gemini Developer Batch preview: withholding preserves the backend redaction marker.\n")
}

check_gemini_batch_preview(commandArgs(trailingOnly = TRUE)[[1L]])
