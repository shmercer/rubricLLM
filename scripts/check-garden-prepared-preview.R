# Run in a clean directory with the installed R package and verified #272
# console selected, a credential-free environment, and network sockets blocked.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

example <- system.file("examples", "openai-batch-walkthrough.R",
                       package = "rubricLLM", mustWork = TRUE)
lines <- readLines(example)
run_section <- function(title) {
  start <- match(paste("##", title), lines)
  end <- min(which(startsWith(lines, "## ") & seq_along(lines) > start))
  section <- parse(text = lines[seq.int(start + 1L, end - 1L)])[[1L]]
  stopifnot(identical(section[[1L]], quote(`if`)), identical(section[[2L]], FALSE))
  eval(section[[3L]], envir = globalenv())
}
inspection <- "Optional: inspect one exact prepared request"
before_source <- list.files(all.files = TRUE)
source(example)
stopifnot(identical(list.files(all.files = TRUE), before_source))
run_section("Prepare and preview locally")
original_spec <- spec
stopifnot(identical(prepared$batch$summary$jobs, 1L),
          identical(prepared$batch$summary$accepted_jobs, 0L),
          is.null(preview$data$availability), is.null(preview$data$requests),
          grepl("Plant herbs near the entrance.", preview$data$text, fixed = TRUE),
          grepl("Add a water tap", preview$data$text, fixed = TRUE))

# Read the original seal from the real backend's public provenance export.
# The CLI is used only to publish the offline audit for this assertion.
backend <- rubricllm_backend()$executable
reply <- processx::run(backend, c("results", "provenance", "--run", prepared$run_id,
                                "--store", store, "--json"), timeout = 30000)
audit <- read_rubric_audit(jsonlite::parse_json(reply$stdout)$data$manifest_path)
stopifnot(length(audit$jobs) == 1L, length(audit$members) == 4L,
          !nrow(audit$results), !length(audit$operations),
          identical(audit$manifest$cut$source_manifest_sha256, prepared$batch$manifest_sha256))
run_dir <- dirname(prepared$batch$manifest)
upload <- study_artifact_bytes(run_dir, audit$jobs[[1L]]$preparation$input)
snapshot <- function() {
  paths <- list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE)
  # The registry's shared-memory file is volatile and carries no sealed content.
  tools::md5sum(paths[!endsWith(paths, "-shm")])
}
original_seal <- snapshot()

shown <- capture.output(run_section(inspection))
stopifnot(identical(exact$availability, "exact"), length(exact$requests) == 1L,
          identical(exact$wire_format, "openai-native-batch-v1"),
          identical(vapply(request$tasks, `[[`, "", "item_id"), c("g01", "g01")),
          identical(vapply(request$tasks, `[[`, "", "trait_id"), c("01", "02")),
          identical(request$exemplar_ids, list("example-01")),
          any(grepl("Plant herbs near the entrance.", shown, fixed = TRUE)),
          "Native structured-output schema:" %in% shown)
members <- lapply(audit$members, `[[`, "preparation")
match_prompt <- vapply(members, function(member) {
  identical(member$prompt$sha256, request$prompt$sha256)
}, logical(1))
stopifnot(sum(match_prompt) == 1L)
member <- members[[which(match_prompt)]]
rows <- lapply(strsplit(rawToChar(upload), "\n", fixed = TRUE)[[1L]], jsonlite::parse_json)
sealed <- rows[[member$position + 1L]]
stopifnot(identical(sealed$custom_id, member$member_key),
          identical(study_text_bytes(request$prompt_text), study_artifact_bytes(run_dir, member$prompt)),
          identical(study_text_bytes(request$payload_text), study_artifact_bytes(run_dir, member$payload)),
          identical(request$prompt_text, sealed$body$input[[1L]]$content[[1L]]$text),
          identical(request$body$text$format$schema, sealed$body$text$format$schema),
          identical(sealed$body$text$format$type, "json_schema"),
          identical(sealed$body$text$format$strict, TRUE))
cat("PASS rendered preview and exact instructions/schema checked against the original seal.\n")

expect_unavailable <- function(hint) {
  messages <- capture.output(output <- capture.output(run_section(inspection)), type = "message")
  stopifnot(!length(output), any(grepl(hint, messages, fixed = TRUE)),
            identical(snapshot(), original_seal))
}
spec$capture <- "minimal"
expect_unavailable("minimal_capture")
stopifnot(identical(exact$availability, "minimal_capture"), !length(exact$requests))
spec <- original_spec
spec$execution$tier <- "default"
expect_unavailable("Check the reviewed Luna setup and configuration")
stopifnot(is.null(exact))
cat("PASS minimal and unsupported cases exposed no exact data and preserved the original seal.\n")
