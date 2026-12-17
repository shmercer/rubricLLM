# Each phase uses a new R process and the public installed package.
library(rubricLLM)

phase <- commandArgs(trailingOnly = TRUE)[[1L]]
stopifnot(normalizePath(find.package("rubricLLM")) ==
            normalizePath(file.path(Sys.getenv("WITNESS_R_LIBRARY"), "rubricLLM")))
store <- "store"
item_ids <- sprintf("essay-%03d", seq_len(513L))
trait_ids <- c("01", "02")
labels <- c("01" = "low", "02" = "high")
explanations <- c("01" = "Synthetic clarity.", "02" = "Synthetic support.")

status <- function() scoring_status(read_scoring_run(store))
receipts <- function(reply) lapply(reply$data$original_jobs, `[[`, "acceptance")
collect <- function(...) collect_scoring_batch(store, progress = FALSE, ...)
settle <- function(missing) {
  for (pass in seq_len(4L)) {
    cut <- collect(wait_seconds = 30, save_reference = TRUE)
    if (cut$data$batch$missing_members == missing) return(cut)
  }
  stop("Unexpected missing-member count: ", cut$data$batch$missing_members)
}

switch(phase,
  prepare = {
    input <- rubric_responses(data.frame(ID = item_ids, text = "Put a bench by the path."))
    rubric <- rubric_spec("bench-rubric", "Bench proposal", list(
      rubric_trait("01", "Clarity", "Is the proposal clear?", c(low = 0, high = 5)),
      rubric_trait("02", "Support", "Does it give a reason?", c(low = 0, high = 5))
    ))
    spec <- scoring_spec("openai", "responses", "gpt-6-luna", input, rubric,
      capture = "full", generation = generation_spec(max_output_tokens = 300L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped",
                                 cache_policy = "off", explanations = TRUE),
      prompt = prompt_spec(output_order = "scores_first", structured_output = "native",
                           native_mechanism = "openai.responses.text.format"))
    plan <- plan_scoring(spec)$data
    stopifnot(plan$requests == 513L, plan$logical_tasks == 1026L)
    run <- prepare_scoring_batch(spec, store)
    manifest <- jsonlite::read_json(run$batch$manifest)
    stopifnot(run$outcome == "prepared", run$batch$summary$jobs == 2L,
              run$batch$summary$accepted_jobs == 0L, manifest$batch_member_count == 513L,
              manifest$ordinary_partition$envelope_version == 2L,
              manifest$ordinary_partition$max_requests == 512L,
              manifest$ordinary_partition$max_input_bytes == 33554432L)
    writeLines(c(run$run_id, run$batch$manifest_sha256), "preparation.txt")
    output <- list(
      scores = lapply(trait_ids, function(id) list(trait_id = id, category_label = labels[[id]])),
      explanations = lapply(trait_ids, function(id) list(trait_id = id, text = explanations[[id]]))
    )
    jsonlite::write_json(output, "output.json", auto_unbox = TRUE)
  },
  submit = {
    run <- submit_scoring_batch(store)
    jobs <- lapply(run$batch$original_jobs, `[[`, "acceptance")
    stopifnot(run$outcome == "partial", length(jobs) == 2L,
              jobs[[1L]]$create_receipt$remote_id == "batch_1", is.null(jobs[[2L]]))
    saveRDS(jobs, "first-receipts.rds")
  },
  recover = {
    stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")),
              identical(receipts(status()), readRDS("first-receipts.rds")))
  },
  partial = {
    plain <- collect()
    cut <- if (plain$data$batch$missing_members == 1L) plain else settle(1L)
    stopifnot(cut$status == "partial", cut$data$batch$accepted_jobs == 1L,
              identical(receipts(cut), readRDS("first-receipts.rds")))
    id <- attr(cut, "bundle_id")
    audit <- scoring_batch_provenance(store, id)
    usage <- scoring_batch_usage(store, id)
    stopifnot(audit$verification == "verified", nrow(audit$results) == 1024L,
              nrow(usage) == 513L, sum(!is.na(usage$observation_id)) == 512L)
    writeLines(id, "partial-cut.txt")
  },
  advance = {
    cut <- resume_scoring_batch(store)
    jobs <- receipts(cut)
    stopifnot(cut$data$batch$accepted_jobs == 2L,
              identical(jobs[[1L]], readRDS("first-receipts.rds")[[1L]]),
              jobs[[2L]]$create_receipt$remote_id == "batch_2")
    saveRDS(jobs, "final-receipts.rds")
  },
  finish = {
    cut <- settle(0L)
    stopifnot(cut$status == "ok", !is.null(attr(cut, "result_reference")),
              identical(receipts(cut), readRDS("final-receipts.rds")))
    writeLines(attr(cut, "bundle_id"), "final-cut.txt")
  },
  reopen = {
    stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")),
              identical(receipts(status()), readRDS("final-receipts.rds")))
    audit <- scoring_batch_provenance(store)
    scores <- as_score_table(audit)
    usage <- scoring_batch_usage(store)
    expected <- expand.grid(item_id = item_ids, trait_id = trait_ids, stringsAsFactors = FALSE)
    keys <- function(rows) paste(rows$item_id, rows$trait_id)
    stopifnot(audit$verification == "verified",
              audit$manifest$bundle_id == readLines("final-cut.txt"),
              identical(sort(keys(scores)), sort(keys(expected))), all(scores$status == "complete"),
              identical(scores$category_label, unname(labels[scores$trait_id])),
              identical(scores$explanation, unname(explanations[scores$trait_id])),
              nrow(usage) == 513L, !anyNA(usage$attempt_id), !anyNA(usage$observation_id),
              !anyDuplicated(usage$attempt_id), !anyDuplicated(usage$observation_id),
              all(usage$n_results == 2L), all(usage$input_tokens == 20L),
              all(usage$output_tokens == 10L), all(is.na(usage$reported_cost_amount)))
    check_coverage <- function(coverage, available) {
      counts <- coverage$overall
      stopifnot(coverage$planned_requests == 513L, counts$planned_scores == 1026L,
                counts$requested_explanations == 1026L, counts$admitted_scores == available,
                counts$available_explanations == available,
                counts$missing_scores == 1026L - available,
                counts$missing_explanations == 1026L - available,
                identical(sort(keys(coverage$assessments)), sort(keys(expected))))
    }
    partial <- scoring_batch_coverage(store, readLines("partial-cut.txt"))
    final <- scoring_batch_coverage(store)
    check_coverage(partial, 1024L)
    check_coverage(final, 1026L)
    stopifnot(identical(partial$cut$schedule_sha256, final$cut$schedule_sha256),
              identical(final$usage, usage))
    cat("Verified 1,026 scores and explanations, 513 unique physical attempts and observations,",
        sum(usage$input_tokens), "input tokens and", sum(usage$output_tokens), "output tokens.\n")
  },
  stop("Unknown witness phase.")
)
cat("PASS", phase, "\n")
