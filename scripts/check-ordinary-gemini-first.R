library(rubricLLM)
args <- commandArgs(TRUE)
setwd(args[[1L]])
model <- args[[2L]]
grouping <- args[[3L]]
effort <- if (nzchar(args[[4L]])) args[[4L]]
order <- args[[5L]]
explanations <- args[[6L]] == "yes"
interrupted <- args[[7L]] != ""
role <- args[[8L]]
action <- args[[9L]]

setup <- check_setup("gemini", details = TRUE)
stopifnot(identical(setup$build$status, "verified"), role %in% setup$build$roles,
          identical(setup$backend$executable, unname(Sys.which("judgmentllm"))))
if (action != "fresh") {
  writeLines(jsonlite::toJSON(list(schema_version = 1L, item_id = "007",
                                 text = "Synthetic response."), auto_unbox = TRUE), "items.jsonl")
}
response_text <- jsonlite::parse_json(readLines("items.jsonl", warn = FALSE))$text
traits <- c("01", "02")
rubric <- rubric_spec("001", "Fixture", lapply(traits, function(id) {
  rubric_trait(id, paste("Trait", id), "Evidence",
               list(rubric_level("00", "Basic", 1), rubric_level("01", "Strong", 7)))
}))
if (action != "fresh") write_rubric(rubric, "rubric.md")
stopifnot(identical(read_rubric("rubric.md"), rubric))
if (action != "fresh") {
  writeLines(c("Assess this response.", "{{ rubric }}", "{{ exemplars }}",
               "{{ output_instructions }}", "{{ response }}"), "prompt.txt")
}
spec <- scoring_spec("gemini", "models.generate_content", model, "items.jsonl", rubric,
  prompt = prompt_spec(file = "prompt.txt", structured_output = "native", output_order = order,
                      native_mechanism = "gemini.generate_content.response_json_schema"),
  generation = generation_spec(max_output_tokens = 128L, effort = effort),
  execution = execution_spec(mode = "batch_native", grouping = grouping,
                             cache_policy = "off", explanations = explanations),
  exemplars = list(rubric_exemplar("008", "Synthetic anchor.", scores = c("02" = "00", "01" = "01"),
                                  rationales = c("01" = "Human rationale."))),
  capture = "full")
wire <- jsonlite::parse_json(scoring_json(spec))
reasoning <- if (!is.null(effort)) list(effort = effort)
stopifnot(identical(wire$generation[["reasoning"]], reasoning),
          identical(wire$prompt$output_order, order))
previews <- lapply(if (grouping == "grouped") traits[1L] else traits, function(trait) {
  preview <- preview_scoring(spec, "007", trait)$data
  stopifnot(identical(preview$availability, "exact"),
            grepl("Assess this response.", preview$text, fixed = TRUE),
            grepl(response_text, preview$text, fixed = TRUE),
            grepl("Synthetic anchor.", preview$text, fixed = TRUE))
  preview$text
})
stopifnot(grepl("Human rationale.", previews[[1L]], fixed = TRUE))
jsonlite::write_json(previews, "previews.json", auto_unbox = TRUE)

run <- prepare_scoring_batch(spec, "run")
prepared <- jsonlite::read_json(run$batch$manifest)
stopifnot(identical(prepared$schema_version, 16L),
          identical(prepared$batch_shard_count, 1L),
          identical(prepared$batch_context$model, model),
          identical(prepared$generation$settings, wire$generation))
if (!is.null(effort) && effort %in% c("minimal", "medium")) {
  baseline <- spec
  baseline$generation <- generation_spec(max_output_tokens = 128L)
  omitted <- prepare_scoring_batch(baseline, "omitted-control")
  omitted_manifest <- jsonlite::read_json(omitted$batch$manifest)
  stopifnot(identical(omitted_manifest$generation$settings, list(max_output_tokens = 128L)),
            !identical(omitted_manifest$generation$requested_sha256,
                       prepared$generation$requested_sha256),
            identical(preview_scoring(baseline, "007", traits[[1L]])$data$text, previews[[1L]]),
            scoring_status(omitted)$data$batch$accepted_jobs == 0L)
}
status <- scoring_status(run)$data$batch
stopifnot(status$accepted_jobs == 0L, status$unresolved_operations == 0L)
missing <- tryCatch(submit_scoring_batch(run), error = identity)
stopifnot(inherits(missing, "rubricllm_backend_command_error"),
          identical(read_scoring_run("run")$outcome, "prepared"),
          !dir.exists(file.path("run", ".batch-submit-attempted")),
          scoring_status(run)$data$batch$unresolved_operations == 0L)

if (action %in% c("guard", "fresh")) quit(save = "no")

Sys.setenv(GOOGLE_API_KEY = "synthetic-gemini-developer-original")
if (interrupted) {
  lost <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(lost, "error"), identical(read_scoring_run("run")$outcome, "unknown"))
  again <- tryCatch(submit_scoring_batch(run), error = identity)
  stopifnot(inherits(again, "rubricllm_batch_submission_state_error"))
} else {
  run <- submit_scoring_batch(run)
  stopifnot(length(run$batch$accepted_jobs) == 1L)
}
