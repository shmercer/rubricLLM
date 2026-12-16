# Exercise the installed public entry point. The original audit is synthetic
# and the console serializes the real #264 inspection model.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
launcher <- args[[2L]]

check_case <- function(count, subset = FALSE, oversize = FALSE) {
  store <- file.path(root, paste0("store-", count))
  dir.create(store)
  manifest <- file.path(store, "manifest.json")
  jobs <- (count + 511L) %/% 512L
  run_id <- strrep("f", 64L)
  model <- "claude-haiku-5-5"
  jsonlite::write_json(list(
    schema_version = 14L, run_id = run_id, task_kind = "rubric", capture = "full",
    batch_shard_count = jobs, batch_member_count = count, trait_groups = list(c("01", "02")),
    execution = list(mode = "batch_native", cache_policy = "off"),
    generation = list(provider = "anthropic", endpoint = "messages", model = model),
    batch_context = list(endpoint = "messages", model = model),
    ordinary_partition = list(max_requests = 512L, max_input_bytes = 4L * 1024L^2,
                              max_result_source_bytes = 32L * 1024L^2)
  ), manifest, auto_unbox = TRUE)
  seal <- digest::digest(file = manifest, algo = "sha256")
  jsonlite::write_json(list(count = count, oversize = oversize, manifest = seal),
                       file.path(store, "shape.json"), auto_unbox = TRUE)
  run <- list(run_id = run_id, store = store, mode = "batch_native",
              provider = "anthropic", endpoint = "messages", model = model,
              batch = list(manifest = manifest, manifest_sha256 = seal,
                           original_shards = as.list(sprintf("shard-%d", seq_len(jobs)))))
  cut <- list(bundle_id = strrep("e", 64L), audit_manifest_sha256 = strrep("a", 64L),
              source_manifest_sha256 = seal)
  member <- sprintf("%064x", seq_len(count))
  requests <- paste0("request-", member)
  if (oversize) requests[[1L]] <- strrep("x", 8192L)
  essays <- sprintf("essay-%05d", seq_len(count))
  usage <- data.frame(request_uid = requests, attempt_id = paste0("attempt-", member),
                      member_key = member)
  results <- data.frame(request_uid = rep(requests, 2L), item_id = rep(essays, 2L),
                        trait_id = rep(c("01", "02"), each = count),
                        task_id = paste0("task-", sprintf("%064x", seq_len(count * 2L))))
  run_process <- rubricLLM:::run_backend_process
  portable <- rubricLLM:::scoring_progress_capability(list(executable = launcher),
                                                      "batch-retry-request-uid-file-v1")
  inspection_bytes <- 0L
  selectors <- character()
  argv_bytes <- 0L
  testthat::local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    scoring_run_backend = function(...) list(executable = launcher, version = "0.1.0a3"),
    read_retry_original = function(...) cut,
    read_batch_wave_audit = function(...) list(results = results),
    batch_usage_rows = function(...) usage,
    run_backend_process = function(executable, args, ...) {
      reply <- run_process(executable, args, ...)
      if (identical(head(args, 2L), c("batch", "retry")) && "--inspect" %in% args) {
        inspection_bytes <<- nchar(reply$stdout, type = "bytes")
      }
      reply
    },
    run_backend_credential_process = function(executable, args, ..., timeout) {
      if (portable) {
        index <- which(args == "--request-uid-file")
        stopifnot(length(index) == 1L, !any(startsWith(args, "--request-uid=")),
                  "--expected-create-proof-sha256" %in% args)
        path <- args[[index + 1L]]
        selectors <<- c(selectors, path)
        stopifnot(identical(readLines(path), if (subset) requests[[1L]] else requests))
        argv_bytes <<- sum(nchar(c(executable, args), type = "bytes") + 1L)
        stopifnot(argv_bytes < 4096L)
      } else {
        stopifnot(sum(startsWith(args, "--request-uid=")) == 1L)
      }
      rubricLLM:::run_backend_process(executable, args, timeout = timeout)
    },
    .package = "rubricLLM"
  )
  report <- retry_scoring_batch(store, inspect = TRUE)
  stopifnot(identical(report$request_uid, requests), all(report$dispatch_ready),
            all(lengths(report$task_ids) == 2L))
  if (!oversize) stopifnot(inspection_bytes > 1048576L)
  choose <- if (subset) essays[[1L]]
  dispatch <- function() tryCatch(retry_scoring_batch(store, item_ids = choose), error = identity)
  retry_dir <- file.path(store, ".rubricllm-anthropic-retry")
  ledger <- file.path(store, "dispatch.jsonl")
  reply <- dispatch()
  if (oversize || (!portable && !subset)) {
    message <- if (oversize) "distinct original request UIDs" else "batch_retry_uid_file_backend"
    stopifnot(inherits(reply, "rubricllm_batch_retry_selection_error"),
              grepl(message, conditionMessage(reply), fixed = TRUE),
              !length(list.files(retry_dir, all.files = TRUE, no.. = TRUE)), !file.exists(ledger))
    cat(sprintf("%s refused before publication or dispatch\n",
                if (oversize) "Malformed UID" else "Oversized legacy selection"))
    return(invisible(NULL))
  }
  files <- list.files(retry_dir, pattern = "^selection-.*[.]json$", full.names = TRUE)
  stopifnot(inherits(reply, "rubricllm_backend_command_error"), length(files) == 1L)
  size <- file.info(files)$size
  plan <- jsonlite::read_json(files)
  expected <- if (subset) requests[[1L]] else requests
  stopifnot(identical(unlist(plan$request_uids), expected))
  if (!subset) stopifnot(size > 1048576L)
  stopifnot(inherits(dispatch(), "rubricllm_backend_command_error"))
  if (portable) stopifnot(length(unique(selectors)) == 2L, !any(file.exists(dirname(selectors))))
  calls <- lapply(readLines(ledger), jsonlite::parse_json)
  stopifnot(length(calls) == 2L, identical(calls[[1L]], calls[[2L]]),
            identical(calls[[1L]][[1L]], plan$retry_id),
            identical(unlist(calls[[1L]][[2L]]), expected))
  cat(sprintf("%d inspected (%d bytes), %d selected, %d saved bytes, stable reentry\n",
              count, inspection_bytes, length(expected), as.integer(size)))
  if (portable) cat(sprintf("%d argv bytes with a %d-byte selector\n", argv_bytes, 73L * length(expected)))
}

check_case(2560L, subset = TRUE)
check_case(32L * 512L)
check_case(4L, oversize = TRUE)
