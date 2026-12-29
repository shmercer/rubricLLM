test_that("an older unbound handle gives a preparation-proof diagnostic", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- scoring_run(list(
    schema_version = 1L, store = store, backend_version = "0.1.0a3",
    provider = "openai", endpoint = "decisions", model = "offline", mode = "live",
    run_id = "007", run_status = NULL, outcome = "unknown", exit_status = NULL,
    category = NULL, retryable = NULL, counts = NULL
  ))
  write_live_handle(run, file.path(store, "run-handle.json"))
  local_mocked_bindings(rubricllm_backend = function(...) stop("Unexpected backend call"))
  expect_error(publish_scoring_results(store), "saved preparation proof",
               class = "rubricllm_run_identity_error")
  expect_error(scoring_results(run, strrep("1", 64)), "saved preparation proof",
               class = "rubricllm_run_identity_error")
  expect_error(scoring_results(run, NULL), "digest from publish_scoring_results")
})

test_that("saved result access checks only the selected console's exact build", {
  skip_if_not(identical(unname(Sys.info()[["sysname"]]), "Linux"))
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  compatible <- file.path(root, "compatible")
  incompatible <- file.path(root, "incompatible")
  unidentified <- file.path(root, "unidentified")
  consoles <- c(compatible, incompatible, unidentified)
  invisible(file.create(consoles))
  Sys.chmod(consoles, mode = "0700")
  withr::local_envvar(c(RUBRICLLM_BACKEND = compatible))
  withr::local_options(rubricllm.backend = incompatible)
  run <- list(schema_version = 2L, store = root, backend_version = "0.1.0a3",
              preparation_identity = "synthetic", source_manifest_sha256 = strrep("1", 64),
              provider = "openai", endpoint = "decisions", mode = "bulk_live", run_id = "007")
  digest <- strrep("3", 64)
  calls <- character()
  local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    decisions_result_reference_io = function(...) paste0("1:2 2:3\n", rubric_encode_json(
      c(decisions_result_reference_identity(run), list(handoff_sha256 = digest))
    )),
    run_backend_process = function(executable, args, env, ...) {
      calls <<- c(calls, executable)
      if (identical(args, "--version")) {
        return(list(status = 0L, stdout = "judgmentllm 0.1.0a3\n"))
      }
      expect_identical(args, c("installed-identity", "--json"))
      expect_identical(unname(env["PYTHONDONTWRITEBYTECODE"]), "1")
      expect_false("OPENAI_API_KEY" %in% names(env))
      if (identical(executable, unidentified)) {
        return(list(status = 2L, stdout = "private diagnostic"))
      }
      payload <- if (identical(executable, compatible)) {
        read_backend_pin("grouped_decisions_results_backend")$package_payload_sha256
      } else strrep("2", 64)
      list(status = 0L, stdout = paste0(
        '{"schema_version":1,"command":"installed-identity","status":"ok",',
        '"run_id":null,"run_status":null,"artifacts":{},"error":null,',
        '"data":{"installed_identity_version":1,"package_version":"0.1.0a3",',
        '"package_payload_sha256":"', payload, '"}}'
      ))
    },
    decisions_results_call = function(operation, run, backend, digest, ...) {
      expect_identical(operation, "open-decisions")
      expect_identical(backend$executable, compatible)
      digest
    },
    read_decisions_handoff = function(cut, run) cut,
    verify_decisions_result_source = function(...) NULL,
    read_decisions_results = function(cut, receipt, run, ...) cut
  )
  expect_error(scoring_results(run), "does not match the reviewed",
               class = "rubricllm_backend_command_error")
  expect_identical(calls, rep(incompatible, 2L))
  expect_identical(scoring_results(run, backend = list(executable = compatible)), digest)
  withr::local_options(rubricllm.backend = NULL)
  expect_identical(scoring_results(run), digest)

  error <- expect_error(scoring_results(run, backend = unidentified),
                        "did not provide compatible installed build identity",
                        class = "rubricllm_backend_command_error")
  expect_false(grepl("private diagnostic", conditionMessage(error)))
  expect_error(scoring_results(run, backend = incompatible), "does not match the reviewed",
               class = "rubricllm_backend_command_error")
  expect_identical(calls, rep(c(incompatible, compatible, compatible, unidentified, incompatible), each = 2L))
  expect_error(scoring_results(run, backend = file.path(root, "missing")),
               "executable.*argument.*grouped_decisions_results_backend",
               class = "rubricllm_backend_not_found")
})

test_that("reopen refuses a substituted pin and changed committed bytes", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  original <- strrep("1", 64)
  substituted <- strrep("2", 64)
  run <- list(run_id = "007", store = store)
  local_mocked_bindings(run_backend_process = function(executable, args, env, ...) {
    expect_identical(args, c("results", "open-decisions", "--run", "007", "--store", store,
                             "--handoff-sha256", original, "--json"))
    list(status = 0L, stdout = rubric_encode_json(list(
      schema_version = 1L, status = "ok", command = "results open-decisions",
      run_id = "007", run_status = NULL, error = NULL,
      data = list(handoff_version = 1L, handoff_sha256 = substituted),
      artifacts = list(handoff = file.path(store, "cut", decisions_object_path(substituted)))
    )))
  })
  expect_error(decisions_results_call("open-decisions", run, list(executable = "fixture"),
                                      original), class = "rubricllm_backend_protocol_error")

  path <- file.path(store, "receipt.json")
  writeLines('{"handoff_version":1}', path, useBytes = TRUE)
  digest <- digest::digest(path, algo = "sha256", file = TRUE)
  expect_identical(read_decisions_metadata(path, digest, 64L)$handoff_version, 1L)
  expect_error(read_decisions_metadata(path, digest, 4L), "byte commitment")
  writeLines('{"handoff_version":2}', path, useBytes = TRUE)
  expect_error(read_decisions_metadata(path, digest, 64L), "bytes differ",
               class = "rubricllm_decisions_cut_invalid")
})

test_that("Gemini and Jev require their own rubric receipt versions and all three cut marks", {
  routes <- list(list(provider = "gemini", endpoint = "decisions", model = "gemini-decision-1"),
                 list(provider = "typesafe", endpoint = "systemone", model = "jev-1.14.0"))
  run <- list(run_id = "007", source_manifest_sha256 = strrep("1", 64))
  receipt <- list(
    handoff_version = NULL, run_id = run$run_id, source_manifest_sha256 = run$source_manifest_sha256,
    store_identity = "publication-identity", bundle_id = strrep("2", 64),
    provenance_manifest = NULL, result_high_water_mark = 12L, result_rows = 12L,
    results = NULL, usage_high_water_mark = 1L, event_high_water_mark = 20L
  )
  local_mocked_bindings(read_decisions_metadata = function(...) receipt)
  for (i in seq_along(routes)) {
    target <- c(run, routes[[i]])
    receipt$handoff_version <- i + 2L
    receipt$usage_high_water_mark <- 1L
    receipt$event_high_water_mark <- 20L
    expect_identical(read_decisions_handoff(list(), target), receipt)

    receipt$handoff_version <- 5L - i
    expect_error(read_decisions_handoff(list(), target), class = "rubricllm_decisions_cut_invalid")
    receipt$handoff_version <- i + 2L
    receipt$usage_high_water_mark <- -1L
    expect_error(read_decisions_handoff(list(), target), class = "rubricllm_decisions_cut_invalid")
    receipt$usage_high_water_mark <- 1L
    receipt$event_high_water_mark <- NULL
    expect_error(read_decisions_handoff(list(), target), class = "rubricllm_decisions_cut_invalid")
  }
})

test_that("reopen binds the saved preparation identity to the sealed manifest", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  directory <- file.path(store, "retained-cut")
  dir.create(directory)
  manifest <- file.path(directory, "manifest.json")
  writeLines('{"preparation_identity":"original-preparation"}', manifest)
  seal <- digest::digest(manifest, algo = "sha256", file = TRUE)
  receipt_file <- tempfile(tmpdir = directory)
  writeLines(rubric_encode_json(list(
    handoff_version = 1L, run_id = "007", source_manifest_sha256 = seal,
    store_identity = "publication-identity", bundle_id = strrep("1", 64),
    provenance_manifest = NULL, result_high_water_mark = 1L, result_rows = 1L,
    results = NULL
  )), receipt_file)
  pin <- digest::digest(receipt_file, algo = "sha256", file = TRUE)
  handoff <- file.path(directory, decisions_object_path(pin))
  dir.create(dirname(handoff), recursive = TRUE)
  file.rename(receipt_file, handoff)

  save_fixture <- function(preparation_identity) {
    run <- scoring_run(list(
      schema_version = 2L, store = store, backend_version = "0.1.0a3",
      provider = "openai", endpoint = "decisions", model = "offline", mode = "live",
      run_id = "007", run_status = NULL, outcome = "unknown", exit_status = NULL,
      category = NULL, retryable = NULL, counts = NULL,
      preparation_identity = preparation_identity
    ))
    write_live_handle(run, file.path(store, "run-handle.json"))
    proof <- grouped_decisions_proof_address(run)
    proof$source_manifest_sha256 <- seal
    writeLines(rubric_encode_json(proof), grouped_decisions_proof_path(run))
  }
  calls <- 0L
  result_reads <- 0L
  local_mocked_bindings(
    decisions_results_backend = function(run, backend) list(executable = "fixture"),
    run_backend_process = function(executable, args, env, ...) {
      calls <<- calls + 1L
      expect_identical(args, c("results", "open-decisions", "--run", "007", "--store", store,
                               "--handoff-sha256", pin, "--json"))
      expect_false(any(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY") %in% names(env)))
      list(status = 0L, stdout = rubric_encode_json(list(
        schema_version = 1L, status = "ok", command = "results open-decisions",
        run_id = "007", run_status = NULL, error = NULL,
        data = list(handoff_version = 1L, handoff_sha256 = pin),
        artifacts = list(handoff = handoff)
      )))
    },
    read_decisions_results = function(cut, receipt, run, ...) {
      result_reads <<- result_reads + 1L
      receipt$bundle_id
    }
  )

  save_fixture("original-preparation")
  expect_identical(scoring_results(store, pin), strrep("1", 64))

  save_fixture("different-preparation")
  files <- list.files(store, recursive = TRUE, full.names = TRUE)
  snapshot <- file.info(files)[c("size", "mtime", "ctime")]
  expect_error(scoring_results(store, pin), "Saved preparation identity",
               class = "rubricllm_decisions_cut_invalid")
  expect_identical(list.files(store, recursive = TRUE, full.names = TRUE), files)
  expect_identical(file.info(files)[names(snapshot)], snapshot)
  expect_identical(calls, 2L)
  expect_identical(result_reads, 1L)
})

test_that("one exact reference is saved and explicit historical selection stays separate", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(store = store, run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  pinned <- strrep("b", 64)
  history <- strrep("c", 64)
  calls <- character()
  verified <- character()
  available <- TRUE
  document <- ""
  local_mocked_bindings(
    decisions_results_handle = function(...) run,
    decisions_results_backend = function(...) list(executable = "fixture"),
    prove_grouped_decisions = function(run, backend, inspect, deadline = NULL) expect_true(inspect),
    decisions_result_reference_io = function(run, args = character()) {
      file <- if (nzchar(document)) "2:3" else "-"
      if (!length(args)) return(paste0("1:2 ", file, "\n", document))
      expect_identical(args[1:2], c("1:2", file))
      if (nzchar(document)) expect_identical(args[[3]], document)
      document <<- args[[3]]
      ""
    },
    decisions_results_call = function(operation, run, backend, digest = NULL, ...) {
      calls <<- c(calls, operation)
      if (identical(digest, pinned) && !available) {
        stop(errorCondition("Saved cut is unavailable.", class = "rubricllm_backend_command_error"))
      }
      list(digest = if (is.null(digest)) pinned else digest)
    },
    read_decisions_handoff = function(cut, run) cut$digest,
    verify_decisions_result_source = function(cut, receipt, run) verified <<- c(verified, receipt),
    read_decisions_results = function(cut, receipt, run, ...) receipt
  )
  expect_error(scoring_results(store), "No saved", class = "rubricllm_result_reference_error")
  expect_length(calls, 0L)
  expect_identical(publish_scoring_results(store), pinned)
  expect_identical(document, "")
  expect_length(verified, 0L)
  expect_identical(publish_scoring_results(store, save_reference = TRUE), pinned)
  before <- document
  expect_identical(verified, pinned)
  expect_identical(publish_scoring_results(store, save_reference = TRUE), pinned)
  expect_identical(scoring_results(store), pinned)
  expect_identical(scoring_results(store, history), history)
  expect_identical(calls, c(rep("publish-decisions", 2L), rep("open-decisions", 3L)))
  expect_error(save_decisions_result_reference(run, history, read_decisions_result_reference(run)),
               "different Decisions cut",
               class = "rubricllm_result_reference_error")
  expect_identical(document, before)

  available <- FALSE
  expect_error(scoring_results(store), "unavailable", class = "rubricllm_backend_command_error")
  expect_identical(scoring_results(store, history), history)
  expect_identical(tail(calls, 2L), rep("open-decisions", 2L))
  expect_identical(document, before)
})

test_that("stale and ambiguous references fail before backend selection", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  run <- list(store = store, run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  text <- ""
  local_mocked_bindings(
    decisions_results_handle = function(...) run,
    decisions_results_backend = function(...) stop("Unexpected backend lookup"),
    decisions_result_reference_io = function(...) paste0("1:2 2:3\n", text)
  )
  document <- c(decisions_result_reference_identity(run), list(handoff_sha256 = strrep("b", 64)))
  stale <- document
  stale$preparation_identity <- "another-preparation"
  text <- rubric_encode_json(stale)
  expect_error(scoring_results(store), "disagrees with the original preparation",
               class = "rubricllm_result_reference_error")
  expect_error(publish_scoring_results(store, save_reference = TRUE), "original preparation",
               class = "rubricllm_result_reference_error")
  ambiguous <- c(document, list(handoff_sha256 = strrep("c", 64)))
  text <- rubric_encode_json(ambiguous)
  expect_error(scoring_results(store), "one valid cut", class = "rubricllm_result_reference_error")
  text <- "null"
  expect_error(scoring_results(store), "one valid cut", class = "rubricllm_result_reference_error")
})

test_that("guard failures stop selection and surface a failed save", {
  run <- list(store = "/fixture", run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  calls <- character()
  local_mocked_bindings(
    grouped_receipt_helper = function(...) "/verified-helper",
    run_backend_process = function(executable, args, ...) {
      expect_identical(executable, "/verified-helper")
      expect_identical(args[1:2], c("--result-reference", run$store))
      calls <<- c(calls, if (length(args) == 2L) "read" else "save")
      list(status = 125L, stdout = "", stderr = "")
    },
    decisions_results_handle = function(...) run,
    decisions_results_backend = function(...) stop("Unexpected backend lookup")
  )
  expect_error(scoring_results(run), "Could not validate or synchronize",
               class = "rubricllm_result_reference_error")
  expect_error(publish_scoring_results(run, save_reference = TRUE), "Could not validate or synchronize",
               class = "rubricllm_result_reference_error")
  expect_error(save_decisions_result_reference(run, strrep("b", 64), list(store = "1:2", file = "-")),
               "Could not validate or synchronize", class = "rubricllm_result_reference_error")
  expect_identical(calls, c("read", "read", "save"))
})

test_that("the Linux helper guards reference identity, size and file type", {
  skip_if_not(identical(unname(Sys.info()[["sysname"]]), "Linux"))
  helper <- backend_exec_helper()
  skip_if(is.null(helper))
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  other <- normalizePath(withr::local_tempdir(), winslash = "/")
  writeLines("storage check", file.path(store, "check"))
  check <- run_backend_process(helper, c("--sync-receipts", store, "check"))
  skip_if(check$status != 0L, "The temporary directory requires local ext-family storage.")
  invoke <- function(directory, ...) {
    run_backend_process(helper, c("--result-reference", directory, ...), timeout = 5)
  }
  inspect <- function(directory) {
    read <- invoke(directory)
    expect_identical(read$status, 0L)
    strsplit(strsplit(read$stdout, "\n", fixed = TRUE)[[1L]][[1L]], " ", fixed = TRUE)[[1L]]
  }

  missing <- inspect(store)
  expect_identical(missing[[2L]], "-")
  document <- paste0(strrep("x", 16L * 1024L - 1L), "\n")
  expect_identical(invoke(store, missing, paste0(document, "x"))$status, 125L)
  expect_identical(invoke(store, missing, document)$status, 0L)
  saved <- inspect(store)
  expect_identical(invoke(store)$stdout, paste0(paste(saved, collapse = " "), "\n", document))
  expect_identical(invoke(store, saved, document)$status, 0L)
  expect_identical(invoke(store, saved, "different bytes")$status, 125L)
  expect_identical(invoke(store, missing, "another reference")$status, 125L)

  path <- file.path(other, "rubricllm-result-reference.json")
  writeLines(document, path, sep = "", useBytes = TRUE)
  second <- inspect(other)
  expect_false(identical(saved[[2L]], second[[2L]]))
  expect_identical(invoke(other, saved, document)$status, 125L)
  expect_identical(invoke(other, c(second[[1L]], saved[[2L]]), document)$status, 125L)

  writeLines(paste0(document, "x"), path, sep = "", useBytes = TRUE)
  expect_identical(invoke(other)$status, 125L)
  unlink(path)
  expect_true(file.symlink(file.path(store, "check"), path))
  expect_identical(invoke(other)$status, 125L)
  unlink(path)
  dir.create(path)
  expect_identical(invoke(other)$status, 125L)
  unlink(path, recursive = TRUE)
  mkfifo <- Sys.which("mkfifo")
  if (nzchar(mkfifo)) {
    expect_identical(system2(mkfifo, shQuote(path)), 0L)
    expect_identical(invoke(other)$status, 125L)
    unlink(path)
  }

  run <- list(store = other, run_id = "007", preparation_identity = "original",
              source_manifest_sha256 = strrep("a", 64))
  digest <- strrep("b", 64)
  snapshot <- read_decisions_result_reference(run, allow_missing = TRUE)
  save_decisions_result_reference(run, digest, snapshot)
  snapshot <- read_decisions_result_reference(run)
  expect_identical(snapshot$digest, digest)
  save_decisions_result_reference(run, digest, snapshot)
  expect_identical(read_decisions_result_reference(run), snapshot)
})

test_that("verified Decisions JSONL streams past the historical aggregate limit", {
  directory <- withr::local_tempdir()
  rows <- rep(as.character(jsonlite::toJSON(list(value = strrep("x", 2048)), auto_unbox = TRUE)),
              8200L)
  temporary <- file.path(directory, "payload")
  writeLines(rows, temporary, useBytes = TRUE)
  sha <- digest::digest(temporary, algo = "sha256", file = TRUE)
  relative <- decisions_object_path(sha)
  path <- file.path(directory, relative)
  dir.create(dirname(path), recursive = TRUE)
  expect_true(file.rename(temporary, path))
  descriptor <- list(name = "questions.jsonl", rows = length(rows), schema_version = 1L,
                     artifact = list(schema_version = 1L, media_type = "application/x-ndjson",
                                     sha256 = sha, relative_path = relative,
                                     byte_length = as.numeric(file.size(path))))
  expect_gt(descriptor$artifact$byte_length, 16L * 1024L^2)
  result <- read_audit_records(descriptor, directory, stream = TRUE)
  expect_length(result, length(rows))
  expect_identical(result[[length(result)]]$value, strrep("x", 2048))
  descriptor$rows <- descriptor$rows - 1L
  expect_error(read_audit_records(descriptor, directory, stream = TRUE),
               "does not match its published byte length or SHA-256")
})
