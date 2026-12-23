test_that("The verified Messages wave wheel keeps partitioned retry scoped to Anthropic", {
  identity_from_pin <- function(role) {
    pin <- read_backend_pin(role)
    list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
  }
  role <- "anthropic_verified_original_wave_wait_backend"
  expect_true(role %in% anthropic_expanded_wave_backend_role)
  expect_true(role %in% anthropic_direct_batch_roles("claude-haiku-5-5"))
  for (pin in c(role, anthropic_retry_wait_role, "anthropic_partitioned_retry_backend", batch_retry_file_role)) {
    expect_true(batch_partitioned_retry_identity(identity_from_pin(pin), anthropic_partitioned_retry_roles))
  }
  expect_false(batch_partitioned_retry_identity(identity_from_pin(role), openai_partitioned_retry_role))
  expect_false(batch_partitioned_retry_identity(
    identity_from_pin("anthropic_wave_retry_backend"), anthropic_partitioned_retry_roles
  ))
})

test_that("Batch retry rejects live and unsupported providers before backend selection", {
  run <- list(provider = "anthropic", endpoint = "messages",
              model = "claude-haiku-5-5", mode = "live")
  local_mocked_bindings(
    scoring_saved_handle = function(...) run,
    scoring_run_backend = function(...) stop("unexpected backend selection")
  )
  expect_error(retry_scoring_batch("store"), "one ordinary direct",
               class = "rubricllm_scoring_batch_unsupported")
  run <- list(provider = "openai", endpoint = "responses",
              model = "gpt-6-luna", mode = "live")
  expect_error(retry_scoring_batch("store"), "native Batch",
               class = "rubricllm_scoring_batch_unsupported")
})

test_that("Retry wait validates its duration and rejects inspection and single-job runs", {
  local_mocked_bindings(
    scoring_saved_handle = function(...) list(provider = "openai", mode = "batch_native"),
    scoring_run_backend = function(...) stop("unexpected backend selection")
  )
  for (duration in list(0, NA_real_, Inf, 86401, c(1, 2))) {
    expect_error(retry_scoring_batch("store", wait_seconds = duration), "positive finite")
  }
  expect_error(retry_scoring_batch("store", inspect = TRUE, wait_seconds = 1),
               "Omit `wait_seconds`")
  expect_error(retry_scoring_batch("store", wait_seconds = 1), "Responses or Anthropic Messages Batch wave run",
               class = "rubricllm_scoring_batch_unsupported")
})

test_that("Waiting reopens only a matching, non-refused saved selection", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  run <- list(provider = "openai", store = store, run_id = strrep("a", 64L))
  backend <- list(executable = "judgmentllm", retry_uid_file = TRUE)
  cut <- list(bundle_id = strrep("b", 64L))
  items <- list("007")
  selection <- list(requests = data.frame(item_id = "007", eligible = TRUE),
                    request_uids = paste0("request-", strrep("c", 64L)))
  local_mocked_bindings(batch_retry_inspect = function(...) stop("unexpected eligibility inspection"))
  reopen <- function(ids) batch_retry_selection(run, backend, cut, NULL, ids, saved_only = TRUE)
  expect_error(reopen(items), class = "rubricllm_batch_retry_selection_error")
  expect_false(dir.exists(batch_retry_directory(run)))

  original <- batch_retry_selection(run, backend, cut, NULL, items, selection)
  expect_error(reopen(list()), class = "rubricllm_batch_retry_selection_error")
  expect_identical(reopen(items)$plan, original$plan)
  expect_identical(reopen(items)$arguments, original$arguments)
  expect_false(file.exists(original$decision_path))

  write_batch_retry_document(retry_decision(original$plan, "account_refused"),
                            original$decision_path, run)
  expect_error(reopen(items), class = "rubricllm_batch_retry_selection_error")
  expect_length(list.files(batch_retry_directory(run)), 2L)
})

test_that("The Anthropic retry wait pin must also advertise the wait capability", {
  run <- list(provider = "anthropic", endpoint = "messages", model = "claude-haiku-5-5",
              mode = "batch_native", batch = list(original_shards = list("job")))
  pin <- read_backend_pin(anthropic_retry_wait_role)
  local_mocked_bindings(
    read_anthropic_batch_preparation = function(...) {
      list(trait_groups = list("trait"), batch_member_count = 3L,
           ordinary_partition = list(max_input_bytes = 4194304L))
    },
    check_anthropic_wave_preparation = function(...) NULL,
    scoring_run_backend = function(...) list(executable = "judgmentllm"),
    check_named_batch_audit_backend = function(backend, schema, run, roles) {
      expect_identical(roles, anthropic_retry_wait_role)
      list(package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256)
    },
    scoring_progress_capability = function(backend, capability) {
      identical(capability, "anthropic-messages-expiration-retry-v1")
    }
  )
  expect_error(anthropic_retry_backend(run, NULL, waiting = TRUE), "advertise Anthropic retry wait",
               class = "rubricllm_scoring_batch_unsupported")
})

test_that("Larger Anthropic continuation is scoped to one registered follow-up job", {
  large <- list(ordinary_partition = list(max_input_bytes = 32L * 1024L^2))
  historical <- list(ordinary_partition = list(max_input_bytes = 4L * 1024L^2))
  role <- anthropic_large_input_retry_wait_role
  expect_identical(anthropic_retry_wave_roles(large), anthropic_large_input_retry_role)
  expect_true(role %in% anthropic_retry_wave_roles(large, reading = TRUE))
  expect_false(role %in% anthropic_retry_wave_roles(historical, reading = TRUE))

  run <- list(batch = list(original_shards = list("first", "second")))
  expect_silent(check_anthropic_large_retry_jobs(run, 3L))
  for (jobs in c(2L, 4L)) {
    expect_error(check_anthropic_large_retry_jobs(run, jobs),
                 "one registered Anthropic follow-up job",
                 class = "rubricllm_scoring_batch_unsupported")
  }
})

test_that("An empty verified selection leaves no Anthropic retry claim", {
  run <- list(provider = "anthropic", store = withr::local_tempdir())
  local_mocked_bindings(
    batch_retry_inspect = function(...) list(
      requests = data.frame(item_id = "007", eligible = FALSE, reason = "other_provider_outcome"),
      request_uids = "request-007"
    )
  )
  expect_error(batch_retry_selection(run, NULL, list(), NULL, list()),
               "No original requests have a verified eligible failure",
               class = "rubricllm_batch_retry_selection_error")
  expect_false(dir.exists(batch_retry_directory(run)))
})

test_that("Batch retry transports the exact selection privately and cleans up after errors", {
  run <- list(provider = "anthropic", store = withr::local_tempdir())
  uids <- paste0("request-", sprintf("%064x", seq_len(16384L)))
  plan <- list(original = list(bundle_id = strrep("a", 64L),
                               create_proof_sha256 = strrep("b", 64L)),
               retry_id = strrep("c", 64L), request_uids = as.list(uids))
  args <- batch_retry_arguments(run, list(retry_uid_file = TRUE), plan, character(), FALSE)
  expect_length(args$bytes, 16384L * 73L)
  paths <- character()
  for (fail in c(FALSE, TRUE)) {
    result <- tryCatch(with_batch_retry_arguments(run, args, function(command) {
      expect_length(command, 8L)
      expect_identical(command[1:6], c("--bundle-id", plan$original$bundle_id,
                                        "--expected-create-proof-sha256", plan$original$create_proof_sha256,
                                        "--retry-id", plan$retry_id))
      expect_identical(command[[7L]], "--request-uid-file")
      path <- command[[8L]]
      paths <<- c(paths, path)
      expect_identical(readLines(path), uids)
      if (.Platform$OS.type == "unix") {
        expect_identical(as.integer(file.info(path)$mode), strtoi("600", base = 8L))
        expect_identical(as.integer(file.info(dirname(path))$mode), strtoi("700", base = 8L))
      }
      if (fail) stop("synthetic dispatch failure")
      "ok"
    }), error = identity)
    if (fail) expect_match(conditionMessage(result), "synthetic dispatch failure") else
      expect_identical(result, "ok")
    expect_false(dir.exists(dirname(tail(paths, 1L))))
  }
  expect_length(unique(paths), 2L)
  for (invalid in list(character(), NA_character_, rep(uids[[1L]], 2L), toupper(uids[[1L]]),
                       paste0(uids[[1L]], "\n"), "request-1", c(uids, paste0("request-", strrep("f", 64L))))) {
    plan$request_uids <- as.list(invalid)
    expect_error(batch_retry_arguments(run, list(retry_uid_file = TRUE), plan, character(), FALSE),
                 class = "rubricllm_batch_retry_selection_error")
  }
})

test_that("Legacy retry keeps small flags and refuses oversized arguments before claiming", {
  store <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  run <- list(provider = "openai", store = store, run_id = strrep("a", 64L))
  backend <- list(executable = "judgmentllm")
  cut <- list(bundle_id = strrep("b", 64L))
  uids <- paste0("request-", sprintf("%064x", seq_len(2048L)))
  selection <- list(requests = data.frame(item_id = "007", eligible = TRUE), request_uids = uids[[1L]])
  explicit <- batch_retry_selection(run, backend, cut, NULL, list("007"), selection)
  omitted <- batch_retry_selection(run, backend, cut, NULL, list(), selection)
  expect_identical(explicit$plan$request_uids, omitted$plan$request_uids)
  expect_false(identical(explicit$plan$retry_id, omitted$plan$retry_id))
  expect_null(explicit$arguments$bytes)
  expect_identical(tail(explicit$arguments$args, 1L), paste0("--request-uid=", uids[[1L]]))
  expect_true(batch_retry_legacy_fits(rep(tail(explicit$arguments$args, 1L), 300L), "windows"))
  expect_false(batch_retry_legacy_fits(rep(tail(explicit$arguments$args, 1L), 400L), "windows"))

  selection$requests <- data.frame(item_id = rep("021", length(uids)), eligible = TRUE)
  selection$request_uids <- uids
  before <- list.files(batch_retry_directory(run))
  expect_error(batch_retry_selection(run, backend, cut, NULL, list("021"), selection),
               "batch_retry_uid_file_backend", class = "rubricllm_batch_retry_selection_error")
  expect_identical(list.files(batch_retry_directory(run)), before)
})

test_that("study retry selectors use the sealed count beyond the historical limit", {
  run <- list(provider = "openai", batch = list(study_jobs = 2L))
  backend <- list(retry_uid_file = TRUE, study_retry_members = 16385L)
  uids <- paste0("request-", sprintf("%064x", seq_len(16385L)))
  plan <- list(original = list(bundle_id = strrep("a", 64L)),
               retry_id = strrep("b", 64L), request_uids = as.list(uids))
  args <- batch_retry_arguments(run, backend, plan, character(), FALSE)
  expect_length(args$bytes, length(uids) * 73L)
  backend$study_retry_members <- 16384L
  expect_error(batch_retry_arguments(run, backend, plan, character(), FALSE),
               class = "rubricllm_batch_retry_selection_error")
})

test_that("study retry inspection splits bounded file-backed replies without losing members", {
  run <- list(store = withr::local_tempdir())
  uids <- paste0("request-", sprintf("%064x", 1:3))
  reads <- list()
  checked <- list()
  paths <- character()
  local_mocked_bindings(batch_call = function(action, run, backend, extra, max_output_bytes) {
    expect_identical(action, "retry")
    expect_identical(extra[[1L]], "--inspect")
    expect_identical(extra[[2L]], "--request-uid-file")
    expect_lte(max_output_bytes, 8 * 1024^2)
    path <- tail(extra, 1L)
    paths <<- c(paths, path)
    selected <- readLines(path)
    reads[[length(reads) + 1L]] <<- selected
    if (length(selected) > 1L) {
      backend_process_error("Synthetic bounded stdout", "rubricllm_backend_output_limit", stream = "stdout")
    }
    list(status = "ok", selected = selected)
  })
  pages <- study_retry_inspection_pages(run, NULL, "--inspect", uids,
    function(reply, selected) {
      expect_identical(reply$selected, selected)
      selected
    }, page_size = 2L, progress = function(stage, completed, total) {
      expect_identical(stage, "Checked retry inspection pages")
      checked[[length(checked) + 1L]] <<- c(completed, total)
    })
  expect_identical(unlist(pages), uids)
  expect_identical(checked, list(c(1, 3), c(2, 3), c(3, 3)))
  expect_identical(lengths(reads), c(2L, 1L, 1L, 1L))
  expect_false(any(file.exists(paths)))
})
