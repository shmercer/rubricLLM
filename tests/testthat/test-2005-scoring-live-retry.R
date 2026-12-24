test_that("live scoring retry keeps inspection and outcome offline", {
  catalog <- withr::local_tempdir()
  run <- list(run_id = "007", provider = "openai", original_live = list(catalog = catalog))
  calls <- list()
  selectors <- list()
  operation_id <- "live-retry-v1-selector-saved"
  selection <- data.frame(item_id = c("001", "001"), trait = c("01", "02"))
  groups <- list(list(members = list(as.list(selection[1, ]), as.list(selection[2, ]))))
  reply <- function(executable, args, credential) {
    expect_identical(executable, "fixture")
    expect_identical(args[seq_len(6L)],
                     c("runs", "live-retry", "--run", "007", "--store", catalog))
    fields <- function(flag) args[match(flag, args) + 1L]
    calls[[length(calls) + 1L]] <<- list(args = args, credential = credential)
    if ("--selection-file" %in% args) {
      selectors[[length(selectors) + 1L]] <<-
        lapply(readLines(fields("--selection-file")), jsonlite::parse_json)
    }
    data <- if ("--inspect" %in% args) {
      list(counts = list(eligible_pacing = list(physical = 2L, scientific = 4L)),
           requests = groups,
           cursor = if (!"--cursor" %in% args) "second-page")
    } else {
      list(operation = list(operation_id = operation_id))
    }
    list(status = 0L, stdout = jsonlite::toJSON(
      list(command = "runs live-retry", status = "ok", run_id = "007", data = data),
      auto_unbox = TRUE, null = "null"
    ))
  }
  local_mocked_bindings(
    original_scoring_target = function(...) list(run = run, backend = list(executable = "fixture")),
    run_backend_process = function(executable, args, ...) reply(executable, args, FALSE),
    run_backend_credential_process = function(executable, args, provider, check_configured, ...) {
      expect_identical(provider, "openai")
      expect_true(check_configured)
      reply(executable, args, TRUE)
    }
  )

  first <- retry_scoring_live(run, inspect = TRUE, page_size = 1L, progress = FALSE)
  second <- retry_scoring_live(run, inspect = TRUE, page_size = 1L,
                                cursor = first$cursor, progress = FALSE)
  expect_identical(first$cursor, "second-page")
  expect_null(second$cursor)
  expect_identical(first$counts, second$counts)
  expect_length(first$requests, 1L)
  expect_identical(first$counts$eligible_pacing$physical, 2L)
  expect_true(any(calls[[1]]$args == "--page-size"))
  expect_true(any(calls[[2]]$args == "second-page"))

  retry_scoring_live(run, selection = selection, progress = FALSE)
  path <- file.path(catalog, "selection.jsonl")
  writeLines(c('{"item_id":"001","trait":"01"}', '{"item_id":"001","trait":"02"}'), path)
  retry_scoring_live(run, action = "new", selection_file = path, progress = FALSE)
  retry_scoring_live(run, action = "resume", progress = FALSE)
  outcome <- retry_scoring_live(run, action = "outcome", operation_id = operation_id,
                                 progress = FALSE)
  expect_identical(outcome$operation$operation_id, operation_id)
  expect_identical(selectors, rep(list(groups[[1L]]$members), 2L))
  expect_identical(vapply(calls, `[[`, FALSE, "credential"),
                   c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
  for (i in 3:6) {
    args <- calls[[i]]$args
    expect_identical(args[match("--action", args) + 1L], c("retry", "new", "resume", "outcome")[[i - 2L]])
  }
  expect_true(any(calls[[6]]$args == operation_id))
})

test_that("invalid and original-only scoring retry requests cannot dispatch", {
  local_mocked_bindings(
    original_scoring_target = function(...) list(run = list(original_live = list())),
    run_backend_process = function(...) stop("Unexpected offline command."),
    run_backend_credential_process = function(...) stop("Unexpected advancement.")
  )
  for (action in c("new", "resume", "outcome")) {
    expect_error(retry_scoring_live("saved", inspect = TRUE, action = action),
                 "inspect requires the default retry action")
  }
  expect_error(retry_scoring_live("saved", selection = data.frame(item_id = character(),
                                                                 trait = character())),
               "supply item_id and trait character columns")
  expect_error(retry_scoring_live("saved", selection_file = "select.jsonl", action = "outcome"),
               "use a selector only")
  expect_error(retry_scoring_live("saved", cursor = "cursor"), "only when inspecting")
  expect_error(retry_scoring_live("saved", operation_id = "id"), "only when reading an outcome")
  expect_error(retry_scoring_live("saved", inspect = TRUE), "original continuation only")
})

test_that("scoring retry selector staging consumes the caller deadline", {
  elapsed <- 0
  serialize <- jsonlite::stream_out
  local_mocked_bindings(
    stream_out = function(...) {
      serialize(...)
      elapsed <<- 0.35
    },
    .package = "jsonlite"
  )
  local_mocked_bindings(
    scoring_elapsed_time = function() elapsed,
    original_scoring_target = function(...) stop("Unexpected backend discovery."),
    run_backend_credential_process = function(...) stop("Unexpected advancement.")
  )
  expect_error(
    retry_scoring_live("saved", selection = data.frame(item_id = "001", trait = "01"),
                       timeout = 0.10),
    class = "rubricllm_backend_timeout"
  )
})
