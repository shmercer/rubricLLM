scoring_progress_test_frame <- paste0(
  '{"schema_version":1,"event":"live_progress","mode":"live","stage":"executing",',
  '"elapsed_seconds":10,"local":{"planned_tasks":24,"planned_requests":2,',
  '"completed_tasks":12,"failed_tasks":null,"unresolved_submissions":null}}'
)

test_that("live progress validates complete frames and omits unavailable counts", {
  frame <- scoring_progress_test_frame
  lines <- character()
  reader <- scoring_progress_reader(function(line) {
    lines <<- c(lines, line)
    raw()
  })
  feed <- function(x) reader(charToRaw(x))
  bad <- c(
    '{"event":"diagnostic","message":"private fixture text"}',
    sub('"live_progress"', '"batch_progress"', frame, fixed = TRUE),
    sub('"executing"', '"executing\\u0000private"', frame, fixed = TRUE),
    sub('"executing"', '"private"', frame, fixed = TRUE),
    sub('"mode":"live"', '"mode":"bulk_live"', frame, fixed = TRUE),
    sub('"schema_version":1', '"schema_version":1,"schema_version":1', frame, fixed = TRUE),
    sub('"elapsed_seconds":10', '"elapsed_seconds":10.0', frame, fixed = TRUE),
    sub('"elapsed_seconds":10', '"elapsed_seconds":2147483648', frame, fixed = TRUE),
    sub('"completed_tasks":12', '"completed_tasks":-1', frame, fixed = TRUE),
    sub('"failed_tasks":null', '"failed_tasks":null,"private":1', frame, fixed = TRUE),
    paste0(frame, " {}"),
    paste0(frame, strrep(" ", 512L - nchar(frame)))
  )
  feed(paste0(paste(bad, collapse = "\n"), "\n"))
  reader(c(charToRaw(frame), as.raw(c(0L, 255L, 10L))))
  feed(strrep("x", 8192L))
  feed(frame)
  feed("\n")
  feed(substr(frame, 1L, 42L))
  expect_length(lines, 0L)
  feed(paste0(substring(frame, 43L), strrep(" ", 511L - nchar(frame)), "\n"))
  expect_identical(lines, paste0("Scoring executing (10 s). Local counts (logical tasks planned 24, ",
                                 "physical requests planned 2, logical tasks completed 12).\n"))
})

test_that("a display error or short write ends reporting and retains interrupts", {
  feed <- function(reader) reader(charToRaw(paste0(scoring_progress_test_frame, "\n")))
  for (sink_result in list(function() stop("closed observer"), function() as.raw(1L))) {
    calls <- 0L
    reader <- scoring_progress_reader(function(line) {
      calls <<- calls + 1L
      sink_result()
    })
    expect_no_error(feed(reader))
    expect_no_error(feed(reader))
    expect_identical(calls, 1L)
  }
  reader <- scoring_progress_reader(function(line) {
    signalCondition(structure(list(message = "interrupted"), class = c("interrupt", "condition")))
  })
  expect_s3_class(tryCatch(feed(reader), interrupt = identity), "interrupt")
})

test_that("Windows managed Decisions progress arrives before the control reply", {
  skip_if_not(.Platform$OS.type == "windows")
  skip_if_not_installed("processx", "3.9.0")
  launcher <- file.path(R.home(), "bin", "Rscript.exe")
  fixture <- tempfile(fileext = ".R")
  marker <- tempfile()
  withr::defer(unlink(c(fixture, marker)))
  frame <- '{"schema_version":1,"event":"decisions_progress","mode":"bulk_live","stage":"executing","elapsed_seconds":15,"local":null}'
  writeLines(c(
    'writeLines("private diagnostic", stderr())',
    paste0("writeLines(", sQuote(frame, q = FALSE), ", stderr())"),
    "flush(stderr())",
    "Sys.sleep(1)",
    'writeLines("ready", commandArgs(TRUE)[[1L]])',
    'writeLines("control")'
  ), fixture)
  rendered <- character()
  before_reply <- FALSE
  reader <- scoring_progress_reader(function(line) {
    rendered <<- c(rendered, line)
    before_reply <<- !file.exists(marker)
    raw()
  }, decisions_mode = "bulk_live")
  reply <- run_backend_process(launcher, c("--vanilla", fixture, marker), stderr_callback = reader)
  expect_true(before_reply)
  expect_true(file.exists(marker))
  expect_match(rendered, "^Scoring executing")
  expect_identical(reply$status, 0L)
  expect_match(reply$stdout, "^control\r?\n$")
  expect_identical(reply$stderr, "")
})

test_that("scoring progress probes the selected backend only for eligible calls", {
  token <- "openai-decisions-grouped-rubric-scoring-receipt-progress-v1"
  wire <- list(schema_version = 4L, provider = "openai", endpoint = "decisions",
               execution = list(mode = "live", request_grouping = list(mode = "auto")))
  backend <- list(executable = "selected")
  calls <- 0L
  interactive <- FALSE
  reply <- list(status = 0L, stdout = paste0('["', token, '"]'))
  local_mocked_bindings(
    rubric_interactive = function() interactive,
    run_backend_process = function(executable, args, env, ...) {
      calls <<- calls + 1L
      expect_identical(executable, backend$executable)
      expect_identical(args, "--capabilities")
      expect_false("OPENAI_API_KEY" %in% names(env))
      reply
    }
  )
  check <- function(progress, target = wire, os = "unix") {
    scoring_progress_supported(target, backend, progress, os_type = os)
  }
  expect_false(check(FALSE))
  expect_false(check(NULL))
  expect_false(check(TRUE, os = "windows"))
  expect_false(check(TRUE, target = modifyList(wire, list(provider = "gemini"))))
  single <- wire
  single$execution$request_grouping$mode <- "single"
  expect_false(check(TRUE, target = single))
  expect_identical(calls, 0L)
  expect_true(check(TRUE))
  interactive <- TRUE
  expect_true(check(NULL))
  for (stdout in c("not JSON", '[]', paste0('{"capability":"', token, '"}'),
                   paste0('["', token, '",null]'), paste0('["', token, '-future"]'))) {
    reply$stdout <- stdout
    expect_false(check(NULL))
  }
  reply$status <- 2L
  reply$stdout <- paste0('["', token, '"]')
  expect_false(check(TRUE))
})

test_that("a material phase is visible before return while stdout stays machine-readable", {
  skip_if_not_installed("processx", "3.9.0")
  if (.Platform$OS.type == "unix") skip_if(is.null(backend_exec_helper()))
  local_mocked_bindings(rubric_interactive = function() FALSE)
  path <- tempfile(fileext = ".R")
  marker <- tempfile()
  withr::defer(unlink(c(path, marker)))
  writeLines(c("Sys.sleep(0.5)",
               'writeLines("ready", commandArgs(TRUE)[[1L]])',
               'cat("{\\"status\\":\\"ok\\"}\\n")'), path)
  argv <- c("--vanilla", path, marker)
  rscript <- file.path(R.home(), "bin", if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  messages <- character()
  time <- 0L
  clock <- function() {
    time <<- time + 15L
    c(elapsed = time)
  }
  for (enabled in c(TRUE, FALSE)) {
    report <- scoring_work_progress(enabled, "Scoring", clock)
    reply <- withCallingHandlers({
      if (!is.null(report)) report("Verifying original results")
      run_backend_process(rscript, argv, timeout = 5, on_poll = report)
    }, message = function(condition) {
      if (!length(messages)) expect_false(file.exists(marker))
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleMessage")
    })
    expect_identical(jsonlite::parse_json(reply$stdout), list(status = "ok"))
    expect_true(file.exists(marker))
    unlink(marker)
    if (enabled) {
      expect_true(sum(grepl("Verifying original results", messages, fixed = TRUE)) >= 2)
    } else expect_length(messages, 0L)
    messages <- character()
  }
})
