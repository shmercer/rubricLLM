batch_fixture_reference <- function(store) {
  file.path(store, "rubricllm-batch-result-reference.json")
}

check_partial_batch_reference <- function(root, store, outcome) {
  stopifnot(identical(outcome$status, "partial"), is.null(outcome$data$settled_cut),
            !file.exists(batch_fixture_reference(store)))
  keys <- c("OPENAI_API_KEY", "ANTHROPIC_API_KEY")
  old <- Sys.getenv(keys, unset = NA_character_)
  on.exit(do.call(Sys.setenv, as.list(old[!is.na(old)])))
  Sys.unsetenv(keys)
  for (reader in list(scoring_batch_provenance, scoring_batch_usage)) {
    failure <- tryCatch(reader(store), error = identity)
    stopifnot(inherits(failure, "rubricllm_result_reference_error"),
              grepl("No saved settled Batch reference", conditionMessage(failure), fixed = TRUE))
  }
  run <- read_scoring_run(store)
  reply <- processx::run(rubricllm_backend()$executable, c(
    "results", "provenance", "--run", run$run_id, "--store", store, "--json"
  ), timeout = 30000)
  publication <- jsonlite::parse_json(reply$stdout)
  stopifnot(identical(publication$status, "ok"))
  writeLines(publication$data$manifest$bundle_id, file.path(root, "partial-cut.txt"))
  cat(run$model, "partial collection creates no saved reference.\n")
}

check_collected_batch_reference <- function(store, outcome, settled) {
  path <- batch_fixture_reference(store)
  cut <- outcome$data$settled_cut
  if (settled) {
    saved <- jsonlite::read_json(path)
    stopifnot(identical(outcome$status, "ok"), !is.null(cut), identical(saved[names(cut)], cut))
  } else {
    stopifnot(!file.exists(path), is.null(cut))
  }
}

check_saved_batch_reference <- function(root, store, later_id, rows, input, output) {
  stopifnot(!any(nzchar(Sys.getenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY")))))
  path <- batch_fixture_reference(store)
  run <- read_scoring_run(store)
  saved <- jsonlite::read_json(path)
  hashes <- function() {
    files <- list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE)
    setNames(vapply(files, digest::digest, "", algo = "sha256", file = TRUE), files)
  }
  before <- hashes()
  audit <- scoring_batch_provenance(store)
  overview <- summary(audit)
  usage <- scoring_batch_usage(run)
  cut <- audit$provenance$data$settled_cut
  stopifnot(identical(saved[names(cut)], cut), identical(audit$manifest$bundle_id, saved$bundle_id),
            identical(usage, scoring_batch_usage(store, bundle_id = saved$bundle_id)),
            nrow(audit$results) == rows, all(audit$results$model == run$model),
            all(vapply(audit$results$probabilities, is.null, logical(1))),
            nrow(usage) == 1L, usage$n_results == rows, usage$bundle_id == saved$bundle_id,
            usage$input_tokens == input, usage$output_tokens == output,
            is.na(usage$reported_cost_amount), identical(hashes(), before),
            identical(overview$bundle_id, saved$bundle_id), sum(overview$outcomes) == rows,
            overview$n_observed_attempts == 1L,
            identical(overview$tokens$total, unname(as.numeric(usage[1L, overview$tokens$counter]))),
            nrow(overview$reported_charges) == 0L, is.na(overview$estimated_cost))

  substitutions <- function() {
    bytes <- readBin(path, "raw", n = file.size(path))
    on.exit(writeBin(bytes, path))
    for (id in c(readLines(file.path(root, "partial-cut.txt")), later_id)) {
      historical <- scoring_batch_provenance(store, id)
      stopifnot(id != saved$bundle_id, identical(historical$manifest$bundle_id, id),
                is.null(historical$provenance$data$settled_cut), nrow(historical$results) == rows)
      changed <- saved
      changed$bundle_id <- id
      changed$audit_manifest_sha256 <- digest::digest(historical$provenance$data$manifest_path,
                                                     algo = "sha256", file = TRUE)
      jsonlite::write_json(changed, path, auto_unbox = TRUE)
      edited <- hashes()
      for (reader in list(scoring_batch_provenance, scoring_batch_usage)) {
        stopifnot(inherits(tryCatch(reader(store), error = identity), "rubricllm_backend_command_error"))
      }
      stopifnot(scoring_batch_usage(store, id)$bundle_id == id, identical(hashes(), edited))
    }
    changed <- saved
    changed$store_sha256 <- strrep("0", 64L)
    jsonlite::write_json(changed, path, auto_unbox = TRUE)
    stopifnot(inherits(tryCatch(scoring_batch_provenance(store), error = identity),
                       "rubricllm_backend_protocol_error"))
  }
  substitutions()
  stopifnot(identical(hashes(), before))
  cat(run$model, "fresh R summarized", rows, "settled scores and one physical attempt.\n")
  cat(run$model, "fresh R verified settled scores and usage and refused cut substitution.\n")
}
