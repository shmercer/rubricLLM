test_that("the reader displays only complete, closed progress frames", {
  reader <- batch_progress_reader()
  frame <- paste0('{"schema_version":1,"event":"batch_progress","mode":"extended_wait",',
                  '"stage":"heartbeat","elapsed_seconds":10,"wait_seconds":20,',
                  '"local":{"prepared_jobs":1,"accepted_jobs":null,"missing_members":2}}')
  expected <- "Batch: Still collecting (10 s). Local counts (prepared jobs = 1, members without a local result = 2)."
  feed <- function(...) reader(charToRaw(paste0(..., collapse = "")))

  expect_no_message(feed(substr(frame, 1L, 22L)))
  expect_message(feed(substr(frame, 23L, nchar(frame)), "\n"), expected, fixed = TRUE)

  bad <- c(
    '{"event":"diagnostic","message":"private fixture marker"}',
    sub('"heartbeat"', '"private fixture marker"', frame),
    sub('"extended_wait"', '"unknown"', frame),
    sub('"heartbeat"', '"heartbeat\\u0000unsafe"', frame, fixed = TRUE),
    sub('"schema_version":1', '"schema_version":2', frame),
    sub('"schema_version":1', '"schema_version":1,"schema_version":1', frame),
    sub('"accepted_jobs":null', '"accepted_jobs":null,"extra":0', frame),
    sub('"accepted_jobs":null', '"accepted_jobs":-1', frame),
    sub('"accepted_jobs":null', '"accepted_jobs":2147483648', frame),
    sub('"elapsed_seconds":10', '"elapsed_seconds":10.5', frame),
    sub('"wait_seconds":20', '"wait_seconds":86401', frame),
    paste0(frame, " {}"),
    substr(frame, 1L, 8L)
  )
  expect_no_message(feed(paste0(bad, "\n")))
  expect_no_message(reader(c(charToRaw(frame), as.raw(c(0L, 255L, 10L)))))
  expect_message(feed(frame, strrep(" ", 511L - nchar(frame)), "\n"), expected, fixed = TRUE)
  expect_no_message(feed(frame, strrep(" ", 512L - nchar(frame)), "\n"))
  expect_no_message(feed(strrep("x", 8192L)))
  expect_message(feed(frame, "\n", frame, "\n", frame), expected, fixed = TRUE)
  expect_message(feed("\n"), expected, fixed = TRUE)
})

test_that("streamed stderr can exceed the terminal output cap", {
  skip_on_os("windows")
  rscript <- file.path(R.home("bin"), "Rscript")
  code <- paste0('for (i in seq_len(256L)) cat(strrep("x", 8192L), file = stderr()); ',
                 'cat("{\\"status\\":\\"partial\\"}\\n"); quit(status = 3)')
  expect_no_message(result <- run_backend_process(
    rscript, c("--vanilla", "-e", code), max_output_bytes = 64L,
    stderr_callback = batch_progress_reader()
  ))
  expect_identical(result, list(status = 3L, stdout = '{"status":"partial"}\n', stderr = ""))
})

test_that("managed frames show durable invocation and resumed counts", {
  read <- batch_progress_reader()
  frame <- paste0('{"schema_version":1,"event":"batch_progress","mode":"extended_wait",',
                  '"stage":"pending","elapsed_seconds":14,"wait_seconds":100,"local":null,',
                  '"collection":{"phase":"processing","expected":100,"saved":25,"new":15,',
                  '"failed":2,"jobs":2,"accepted":1,"ready":1,"source_bytes":1048576,',
                  '"source_total":2097152,"rate":5.0,"eta_seconds":12}}')
  feed <- function(line) read(charToRaw(paste0(line, "\n")))
  expect_message(feed(frame), paste0("provider jobs settled 1/2.*40/100 physical results saved",
    ".*25 already saved, 15 this collection, 2 saved outcomes unsuccessful",
    ".*source 1.00 MiB/2.00 MiB.*5.00 results/s recently.*00:00:14 elapsed.*about 00:00:12 remaining"))
  expect_no_message(feed(sub('"new":15', '"new":-1', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"new":15', '"new":15,"new":15', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"mode":"extended_wait"', '"mode":"prepare"', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"schema_version":1', '"schema_version":1,"schema_version":1',
                             frame, fixed = TRUE)))
})

test_that("audit progress leaves JSONL records and error offsets unchanged", {
  text <- paste(rep('{"id":"row"}', 2050L), collapse = "\n")
  pages <- list()
  observed <- function(done, total) {
    pages[[length(pages) + 1L]] <<- c(done, total)
  }
  expect_identical(result_jsonl(text, on_rows = observed), result_jsonl(text))
  expect_identical(pages, list(c(1024, 2050), c(2048, 2050), c(2050, 2050)))
  expect_error(result_jsonl("{}\ninvalid", offset = 7L, on_rows = observed), "JSONL line 9")
  expect_null(batch_read_progress(FALSE))
  now <- 0
  progress <- batch_read_progress(TRUE, clock = function() c(elapsed = now))
  expect_message(progress("Opening verified evidence"), "Batch | Opening verified evidence", fixed = TRUE)
  expect_message(progress("Parsing", 1024, 2050), "1024/2050 records", fixed = TRUE)
  now <- 3
  expect_no_message(progress("Parsing", 1500, 2050))
  now <- 15
  expect_message(progress("Parsing", 2048, 2050), "2048/2050 records", fixed = TRUE)
})
