test_rscript <- function() {
  name <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  file.path(R.home("bin"), name)
}

write_version_fixture <- function(path, body) {
  writeLines(c(paste0("#!", test_rscript(), " --vanilla"),
               'stopifnot(identical(commandArgs(TRUE), "--version"))', body), path)
  Sys.chmod(path, "0755")
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

test_that("backend discovery honors precedence and accepts literal paths", {
  skip_on_os("windows") # Synthetic console scripts use a POSIX shebang.
  root <- normalizePath(withr::local_tempdir(pattern = "local r\u00e9f & "),
                        winslash = "/", mustWork = TRUE)
  withr::local_dir(root)
  version_line <- c('stopifnot(identical(Sys.getenv("PYTHONNOUSERSITE"), "1"))',
                    'cat("judgmentllm 0.1.0a3\\n")')
  argument <- write_version_fixture("./argument path", version_line)
  option <- write_version_fixture("./option path", version_line)
  environment <- write_version_fixture("./environment path", version_line)
  on_path <- write_version_fixture("./judgmentllm", version_line)
  withr::local_options(rubricllm.backend = option)
  withr::local_envvar(c(RUBRICLLM_BACKEND = environment, PATH = root))

  expect_identical(rubricllm_backend("./argument path"),
                   list(executable = argument, version = "0.1.0a3"))
  expect_identical(rubricllm_backend()$executable, option)
  withr::local_options(rubricllm.backend = NULL)
  expect_identical(rubricllm_backend()$executable, environment)
  withr::local_envvar(c(RUBRICLLM_BACKEND = ""))
  expect_identical(rubricllm_backend()$executable, on_path)
  unknown_dir <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  unknown <- file.path(unknown_dir, "judgmentllm")
  writeLines("plain text fixture", unknown)
  Sys.chmod(unknown, "0755")
  withr::local_envvar(c(PATH = paste(unknown_dir, root, sep = .Platform$path.sep)))
  expect_error(rubricllm_backend(), class = "rubricllm_backend_launch_failed")
  withr::local_envvar(c(PATH = ""))
  expect_error(rubricllm_backend(), class = "rubricllm_backend_not_found")
})

test_that("invalid selections fail without fallback or exposing the path value", {
  root <- withr::local_tempdir()
  withr::local_options(rubricllm.backend = test_rscript())
  withr::local_envvar(c(RUBRICLLM_BACKEND = test_rscript(), PATH = root))
  missing <- file.path(root, "private-fixture-value")

  error <- expect_error(rubricllm_backend(missing), "executable.*argument",
                        class = "rubricllm_backend_not_found")
  expect_false(grepl("private-fixture-value", paste(capture.output(str(error)), collapse = " ")))
  expect_error(rubricllm_backend(root), class = "rubricllm_backend_not_found")
  expect_error(rubricllm_backend("judgmentllm"), class = "rubricllm_backend_not_found")
  withr::local_options(rubricllm.backend = "")
  expect_error(rubricllm_backend(), "rubricllm.backend.*option",
               class = "rubricllm_backend_not_found")
  withr::local_options(rubricllm.backend = NULL)
  withr::local_envvar(c(RUBRICLLM_BACKEND = missing))
  expect_error(rubricllm_backend(), "RUBRICLLM_BACKEND",
               class = "rubricllm_backend_not_found")
})

test_that("path expansion failures stay inside the sanitized diagnostic", {
  path <- paste0("~/private-fixture-value/", strrep("x", 16384L))
  withr::local_options(rubricllm.backend = path)
  expect_no_warning(error <- tryCatch(rubricllm_backend(), error = identity))
  expect_s3_class(error, "rubricllm_backend_not_found")
  expect_identical(error$source, "the `rubricllm.backend` option")
  expect_false(grepl("private-fixture-value", paste(capture.output(str(error)), collapse = " ")))
})

test_that("non-regular selections stop before reading any launcher bytes", {
  skip_on_os("windows")
  fifo_path <- withr::local_tempfile()
  fifo <- processx::conn_create_fifo(fifo_path)
  withr::defer(close(fifo))
  Sys.chmod(fifo_path, "0755")
  link <- withr::local_tempfile()
  expect_true(file.symlink(fifo_path, link))
  local_mocked_bindings(backend_launcher_format = function(...) {
    stop("Launcher inspection must not run for a non-regular path")
  })
  for (path in c(fifo_path, link)) {
    expect_error(rubricllm_backend(path), class = "rubricllm_backend_not_found")
    expect_error(run_backend_process(path, "--version"),
                 class = "rubricllm_backend_launch_failed")
  }
})

test_that("the POSIX helper rejects an OS format error after launcher screening", {
  skip_on_os("windows")
  path <- withr::local_tempfile()
  writeBin(as.raw(c(127L, 69L, 76L, 70L)), path) # A truncated ELF header.
  Sys.chmod(path, "0755")
  expect_true(backend_launcher_format(path))
  expect_error(run_backend_process(path, "--version"),
               class = "rubricllm_backend_launch_failed")

  fixture <- write_version_fixture(path, 'quit(status = 125)')
  expect_identical(run_backend_process(fixture, "--version"),
                   list(status = 125L, stdout = "", stderr = ""))
})

test_that("POSIX helper validation rejects missing, foreign, and changed copies", {
  skip_on_os("windows")
  installed <- backend_exec_helper()
  expect_true(file.exists(installed))
  path <- withr::local_tempfile()
  expect_null(backend_exec_helper(path))
  expect_true(file.copy(installed, path, copy.mode = TRUE))
  expect_null(backend_exec_helper(path))
  record <- paste0(path, ".identity")
  withr::defer(unlink(record))
  expect_true(file.copy(paste0(installed, ".identity"), record))
  expected <- readLines(record)
  writeLines(c("foreign-platform", expected[[2L]]), record)
  expect_null(backend_exec_helper(path))
  writeLines(expected, record)
  expect_identical(backend_exec_helper(path), path)
  writeLines("inert fixture", path)
  expect_null(backend_exec_helper(path))
  local_mocked_bindings(backend_exec_helper = function() NULL)
  expect_error(run_backend_process(test_rscript(), "--version"),
               class = "rubricllm_backend_launch_failed")
})

test_that("version errors use the pin and keep child diagnostics private", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  withr::local_envvar(c(RUBRICLLM_TEST_PRIVATE = "private-fixture-value"))
  fixture <- file.path(root, "judgmentllm")
  check <- function(body, class) {
    executable <- write_version_fixture(fixture, body)
    error <- tryCatch(rubricllm_backend(executable), error = identity)
    expect_s3_class(error, class)
    expect_false(grepl("private-fixture-value", paste(capture.output(str(error)), collapse = " ")))
    error
  }
  check('cat("private-fixture-value\\n")', "rubricllm_invalid_backend_version")
  check('cat("judgmentllm 0.1.0a3+private-fixture-value\\n")',
        "rubricllm_unsupported_backend_version")
  error <- check(c('cat("judgmentllm 0.1.0a3\\n")',
                   'cat("private-fixture-value", file = stderr())', 'quit(status = 2)'),
                 "rubricllm_backend_version_failed")
  expect_identical(error$status, 2L)
  check(c('stopifnot(Sys.getenv("RUBRICLLM_TEST_PRIVATE") == "")',
          'cat(strrep("x", 4097), file = stderr())', 'Sys.sleep(10)'),
        "rubricllm_backend_output_limit")
})

test_that("subprocess arguments, scoped env, and partial status stay distinct", {
  withr::local_envvar(c(RUBRICLLM_TEST_PARENT = "parent-only",
                       RUBRICLLM_TEST_CHILD = NA_character_))
  env <- backend_process_env()
  expect_identical(env[["PYTHONNOUSERSITE"]], "1")
  command <- paste(
    'stopifnot(identical(Sys.getenv("PYTHONNOUSERSITE"), "1"))',
    'stopifnot(identical(Sys.getenv("PYTHONDONTWRITEBYTECODE"), "1"))',
    'stopifnot(Sys.getenv("RUBRICLLM_TEST_PARENT") == "")',
    'cat(commandArgs(TRUE), sep = "\\n")',
    'cat(Sys.getenv("RUBRICLLM_TEST_CHILD"), file = stderr())',
    'quit(status = 3)', sep = "; "
  )
  argument <- "caf\u00e9 with spaces; $(literal) & 'quote'"
  result <- run_backend_process(
    test_rscript(), c("--vanilla", "-e", command, argument, ""),
    env = c(env, RUBRICLLM_TEST_CHILD = "child-only", PYTHONDONTWRITEBYTECODE = "")
  )
  newline <- if (.Platform$OS.type == "windows") "\r\n" else "\n"
  expect_identical(result, list(status = 3L, stdout = paste0(argument, newline, newline),
                                stderr = "child-only"))
  expect_identical(Sys.getenv("RUBRICLLM_TEST_PARENT"), "parent-only")
  expect_identical(Sys.getenv("RUBRICLLM_TEST_CHILD", unset = NA_character_), NA_character_)
})

test_that("both output streams preserve exact limits and fail on overflow", {
  run <- function(code, limit = 8193L) {
    run_backend_process(test_rscript(), c("--vanilla", "-e", code),
                        max_output_bytes = limit)
  }
  result <- run(paste0('cat(strrep("x", 8191), rawToChar(as.raw(c(195, 169))), sep = ""); ',
                       'cat(strrep("y", 8193), file = stderr())'))
  expect_identical(result$stdout, paste0(strrep("x", 8191), "\u00e9"))
  expect_identical(result$stderr, strrep("y", 8193))
  for (stream in c("stdout", "stderr")) {
    code <- sprintf('cat("private-fixture-value", file = %s()); Sys.sleep(10)', stream)
    error <- expect_error(run(code, limit = 1L), class = "rubricllm_backend_output_limit")
    expect_identical(error$stream, stream)
    expect_false(grepl("private-fixture-value", paste(capture.output(str(error)), collapse = " ")))
  }
  expect_error(run('cat(rawToChar(as.raw(255)))'),
               class = "rubricllm_backend_output_invalid")
  expect_identical(run("invisible(NULL)"), list(status = 0L, stdout = "", stderr = ""))
})

test_that("a quiet backend waits on its output streams", {
  polled_process <- FALSE
  polled_stream <- FALSE
  poll <- processx::poll
  local_mocked_bindings(poll = function(processes, ms) {
    polled_process <<- polled_process || any(vapply(processes, inherits, logical(1), "process"))
    polled_stream <<- polled_stream || any(names(processes) %in% c("stdout", "stderr"))
    poll(processes, ms)
  }, .package = "processx")
  result <- run_backend_process(test_rscript(),
    c("--vanilla", "-e", "Sys.sleep(0.2); cat('ready')"))
  expect_identical(result, list(status = 0L, stdout = "ready", stderr = ""))
  expect_true(polled_stream)
  expect_false(polled_process)
})

test_that("a stalled child times out and an R interrupt cleans up the child", {
  expect_error(
    run_backend_process(test_rscript(), c("--vanilla", "-e", "Sys.sleep(10)"),
                        timeout = 0.5),
    class = "rubricllm_backend_timeout"
  )
  child <- NULL
  local_mocked_bindings(collect_backend_output = function(process, ...) {
    child <<- process
    signalCondition(structure(list(), class = c("interrupt", "condition")))
  })
  interrupted <- tryCatch({
    run_backend_process(test_rscript(), c("--vanilla", "-e", "Sys.sleep(10)"))
    FALSE
  }, interrupt = function(e) TRUE)
  expect_true(interrupted)
  expect_false(child$is_alive())
})

test_that("backend resolution completes before starting a child timeout", {
  timeout <- 5
  started_after <- NULL
  collect <- collect_backend_output
  local_mocked_bindings(collect_backend_output = function(process, deadline, ...) {
    expect_gte(deadline, started_after + timeout)
    collect(process, deadline, ...)
  })
  result <- run_backend_process({
    Sys.sleep(0.05)
    test_rscript()
  }, {
    started_after <- proc.time()[["elapsed"]]
    c("--vanilla", "-e", "cat('ready')")
  }, timeout = timeout)
  expect_identical(result, list(status = 0L, stdout = "ready", stderr = ""))
})

test_that("timeout cleanup reaches a marked descendant after its leader exits", {
  skip_if_not(Sys.info()[["sysname"]] == "Linux")
  pid_file <- withr::local_tempfile()
  leader_script <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    'pid_file <- commandArgs(TRUE)[[1L]]',
    'code <- "writeLines(as.character(Sys.getpid()), commandArgs(TRUE)[[1L]]); Sys.sleep(10)"',
    'child <- processx::process$new(file.path(R.home("bin"), "Rscript"),',
    '  c("--vanilla", "-e", code, pid_file), stdout = "", stderr = "", cleanup = FALSE)',
    'while (!file.exists(pid_file) && child$is_alive()) Sys.sleep(0.01)'
  ), leader_script)

  leader <- NULL
  collect <- collect_backend_output
  local_mocked_bindings(collect_backend_output = function(process, ...) {
    leader <<- process
    collect(process, ...)
  })
  env <- c(backend_process_env(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  expect_error(
    run_backend_process(test_rscript(), c("--vanilla", leader_script, pid_file),
                        env = env, timeout = 3),
    class = "rubricllm_backend_timeout"
  )
  expect_identical(leader$get_exit_status(), 0L)
  pid <- as.integer(readLines(pid_file, n = 1L))
  expect_gt(pid, 0L)
  stopped <- function() {
    tryCatch(ps::ps_status(ps::ps_handle(pid)) %in% c("zombie", "dead"),
             ps_error = function(e) !pid %in% ps::ps_pids())
  }
  for (attempt in seq_len(50L)) {
    if (stopped()) break
    Sys.sleep(0.02)
  }
  expect_true(stopped())
})

test_that("managed discovery tries compatible PATH candidates and honors explicit selection", {
  withr::local_options(rubricllm.backend = NULL)
  # The mock consoles are synthetic paths outside any actual installation.
  withr::local_envvar(c(RUBRICLLM_BACKEND = NA_character_, R_USER_DATA_DIR = withr::local_tempdir()))
  seen <- character()
  local_mocked_bindings(
    backend_path_locations = function() c("/old/console", "/compatible/console"),
    resolve_backend_file = identity,
    judgment_automatic_console = function(path, candidates) path,
    verified_backend_console = function(executable, managed, ...) {
      seen <<- c(seen, executable)
      expect_true(managed)
      if (executable == "/old/console") managed_backend_error("Incompatible installation")
      list(executable = executable, managed = list())
    }
  )
  expect_identical(rubricllm_backend(managed = TRUE)$executable, "/compatible/console")
  expect_identical(seen, c("/old/console", "/compatible/console"))
  seen <- character()
  expect_error(rubricllm_backend("/old/console", managed = TRUE), "Incompatible installation")
  expect_identical(seen, "/old/console")
})

test_that("saved managed discovery finds the recorded build through PATH", {
  withr::local_options(rubricllm.backend = NULL)
  withr::local_envvar(RUBRICLLM_BACKEND = NA_character_)
  run <- list(backend_version = "0.1.0a3", managed_backend_payload_sha256 = strrep("a", 64L))
  local_mocked_bindings(
    backend_path_locations = function() c("/new/console", "/original/console"),
    resolve_backend_file = identity,
    judgment_automatic_console = function(path, candidates) path,
    rubricllm_backend = function(path) list(executable = path, version = "0.1.0a3"),
    verify_managed_backend = function(backend, ...) list(package_payload_sha256 =
      if (backend$executable == "/original/console") run$managed_backend_payload_sha256 else strrep("b", 64L))
  )
  expect_identical(scoring_run_backend(run, NULL)$executable, "/original/console")
  expect_error(scoring_run_backend(run, "/new/console"), "Use the exact managed JudgmentLLM backend")
})

test_that("new ordinary scoring prefers the current managed build even after the fallback on PATH", {
  withr::local_options(rubricllm.backend = NULL)
  # The mock consoles are synthetic paths outside any actual installation.
  withr::local_envvar(c(RUBRICLLM_BACKEND = NA_character_, R_USER_DATA_DIR = withr::local_tempdir()))
  current <- list(version = "0.1.0a3", package_payload_sha256 = strrep("a", 64L),
                  ordinary_capability_contract_version = 1L)
  paths <- c("/fallback/console", "/current/console")
  installation <- function(executable) {
    list(package_version = current$version, package_payload_sha256 =
      if (executable == "/current/console") current$package_payload_sha256 else strrep("b", 64L))
  }
  local_mocked_bindings(
    read_backend_pin = function(role) current,
    backend_path_locations = function() paths,
    resolve_backend_file = identity,
    judgment_automatic_console = function(path, candidates) path,
    verified_backend_console = function(executable, managed, ...) {
      list(executable = executable, version = current$version,
           managed = if (managed) installation(executable))
    },
    verify_managed_backend = function(backend, pin, ...) {
      observed <- installation(backend$executable)
      if (!backend_identity_matches(observed, pin)) managed_backend_error("Different build")
      observed
    }
  )
  expect_identical(rubricllm_backend(managed = TRUE)$executable, "/current/console")
  expect_identical(ordinary_scoring_backend(NULL)$executable, "/current/console")
  expect_identical(ordinary_scoring_backend("/fallback/console")$executable, "/fallback/console")
  paths <- "/fallback/console"
  expect_identical(rubricllm_backend(managed = TRUE)$executable, "/fallback/console")
  expect_identical(ordinary_scoring_backend(NULL)$executable, "/fallback/console")
})
