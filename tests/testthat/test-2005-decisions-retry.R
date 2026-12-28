test_that("saved Decisions selectors and outcomes remain credential-free", {
  run <- list(run_id = "007", provider = "openai", endpoint = "decisions",
              managed_backend_payload_sha256 = strrep("a", 64), store = "saved")
  calls <- list()
  payloads <- list()
  local_mocked_bindings(
    scoring_saved_handle = function(run, backend = NULL) run,
    scoring_lifecycle_target = function(run, backend, inspect, deadline) {
      expect_true(inspect)
      list(run = run, backend = list(executable = "fixture"))
    },
    run_backend_credential_process = function(...) stop("Unexpected credential resolution."),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args[1:6], c("runs", "retry-decisions", "--run", "007", "--store", "saved"))
      calls[[length(calls) + 1L]] <<- args
      index <- match("--selection-file", args)
      if (!is.na(index)) payloads[[length(payloads) + 1L]] <<- readLines(args[index + 1L])
      list(status = 0L, stdout = jsonlite::toJSON(list(
        command = "runs retry-decisions", status = "ok", run_id = "007",
        data = list(automatic_retry = FALSE, cursor = "next")
      ), auto_unbox = TRUE))
    }
  )
  first <- retry_scoring_decisions(run, inspect = TRUE, page_size = 1L)
  retry_scoring_decisions(run, inspect = TRUE, cursor = first$cursor)
  retry_scoring_decisions(run, action = "outcome", operation_id = "older")
  retry_scoring_decisions(run, data.frame(item_id = "001", trait = "09"), action = "new")
  retry_scoring_decisions(run, data.frame(item_id = character(), trait = character()))
  expect_true(all(c("--page-size", "1") %in% calls[[1L]]))
  expect_true(all(c("--cursor", "next") %in% calls[[2L]]))
  expect_true(all(c("--action", "outcome", "older") %in% calls[[3L]]))
  expect_true("new" %in% calls[[4L]])
  expect_identical(jsonlite::parse_json(payloads[[1L]]), list(item_id = "001", trait = "09"))
  expect_identical(payloads[[2L]], character())
  expect_error(retry_scoring_decisions(run, inspect = TRUE, action = "new"), "default retry")
  expect_error(retry_scoring_decisions(run, selection_file = "ids", action = "resume"), "use a selector only")
})
