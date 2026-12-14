args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Usage: Rscript --vanilla prepare-direct.R ESSAYS_CSV STUDY_NATIVE_DIR NEW_OUTPUT_DIR",
       call. = FALSE)
}
library(rubricLLM)

# Read IDs and text as strings, including leading zeros and literal `NA`.
input <- read.csv(args[[1L]], colClasses = "character", na.strings = NULL,
                  check.names = FALSE, fileEncoding = "UTF-8")
essays <- rubric_responses(input, id = "essay_id", text = "essay")
if (!nrow(essays) || any(!nzchar(trimws(essays$text, whitespace = "[\\h\\v]")))) {
  stop("Supply at least one essay and give each essay nonblank text.", call. = FALSE)
}

# Use the archived rubric and template directly. Their string category labels
# map to numeric codes 0, 1 and 2 in rubric order under the Batch contract.
study <- file.path(args[[2L]], "sources", "rubric")
rubric_file <- file.path(study, "rubric_12_traits.yaml")
prompt_file <- file.path(study, "prompts", "all_12_score_only.txt")
study_files <- c(rubric_file, prompt_file, file.path(study, "writing_task.txt"))
expected <- c("ba14a2fbdf515fbba806ed484cbb0c7295f93cc656da3c78706b023ccc4b4d63",
              "df96a8dba0dd6f365451b68b5b41badab33ef78a709ab7a84f8f2daa6c85f3cc",
              "17f3a63d3892dcb9ed3c4dcbfee6426eca58f31c5b627d08d4c9326e12c30d10")
if (!all(file.exists(study_files)) ||
    !identical(vapply(study_files, digest::digest, "", algo = "sha256",
                      file = TRUE, USE.NAMES = FALSE), expected)) {
  stop("Use the unmodified #39 study rubric, score-only prompt and writing task.",
       call. = FALSE)
}
rubric <- read_rubric(rubric_file)
traits <- vapply(rubric$traits, `[[`, "", "trait_id")
spec <- scoring_spec(
  "anthropic", "messages", "claude-sonnet-5-5", input = essays, rubric = rubric,
  prompt = prompt_spec(file = normalizePath(prompt_file), structured_output = "native",
                       output_order = "together",
                       native_mechanism = "anthropic.messages.output_config.format"),
  generation = generation_spec(max_output_tokens = 4096L),
  execution = execution_spec("batch_native", grouping = "grouped",
                             explanations = FALSE, cache_policy = "off"),
  capture = "full", strict_capabilities = FALSE
)

setup <- check_setup(details = TRUE)
if (!identical(setup$build$package_payload_sha256,
               "955eb048639649e97fe0cc1b47182bcc456a8642158cb12127989364a965537f")) {
  stop("Put the verified JudgmentLLM #239 console on PATH. See the handoff setup.",
       call. = FALSE)
}
validation <- validate_scoring(spec, exhaustive_rendering = TRUE)
print_scoring_preflight(validation)
if (!isTRUE(validation$data$valid)) stop("Resolve the validation issues before preparing.")

plan <- plan_scoring(spec)
print_scoring_preflight(plan)
stopifnot(plan$data$response_count == nrow(essays), plan$data$requests == nrow(essays),
          plan$data$logical_tasks == nrow(essays) * length(traits),
          identical(unlist(plan$data$trait_groups, use.names = FALSE), traits))
preview <- preview_scoring(spec, item_id = essays$ID[[1L]], trait = traits[[1L]])
stopifnot(is.character(preview$data$text), nzchar(preview$data$text))

out <- args[[3L]]
if (!dir.create(out, mode = "0700")) stop("Choose a new output directory.", call. = FALSE)
run <- prepare_scoring_batch(spec, file.path(out, "batch-store"))
status <- scoring_status(run)$data$batch
stopifnot(identical(run$outcome, "prepared"), status$accepted_jobs == 0L,
          status$unresolved_operations == 0L)
writeLines(enc2utf8(preview$data$text), file.path(out, "preview.txt"), useBytes = TRUE)
saveRDS(list(essay_ids = essays$ID, trait_ids = traits,
             condition_id = "all_12_score_only",
             category_codes = setNames(0:2, c("0", "1", "2")),
             source_sha256 = setNames(expected, basename(study_files)),
             preview_item_id = essays$ID[[1L]],
             preview_output_commitment = preview$data$output_commitment,
             validation_issues = validation$data$issues, plan = plan$data,
             run_id = run$run_id, source_manifest_sha256 = run$batch$manifest_sha256,
             backend_payload_sha256 = setup$build$package_payload_sha256,
             status = status), file.path(out, "preparation.rds"))
cat("Prepared locally. Accepted jobs: 0. Inspect preview.txt in your private workspace.\n")
