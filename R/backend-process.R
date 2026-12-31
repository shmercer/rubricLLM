run_backend_information <- function(executable, args, env = backend_process_env(),
                                    timeout = 5, max_output_bytes = 4096L, deadline = NULL) {
  run <- function(command, limit, bytes) {
    run_backend_process(executable, command, env = env, timeout = limit,
                        max_output_bytes = bytes, deadline = deadline)
  }
  scoring_remaining_time(deadline)
  response <- judgment_backend_information(executable, args, timeout, max_output_bytes, run)
  scoring_remaining_time(deadline)
  response %||% run(args, timeout, max_output_bytes)
}

backend_process_env <- function() {
  env <- c(PATH = Sys.getenv("PATH"), TMPDIR = tempdir(), PYTHONNOUSERSITE = "1")
  if (.Platform$OS.type == "windows") {
    env[["PATH"]] <- file.path(Sys.getenv("SystemRoot"), "System32")
    env <- c(env, SystemRoot = Sys.getenv("SystemRoot"), TEMP = tempdir())
  }
  env
}

backend_process_error <- function(message, class, ...) {
  stop(errorCondition(message, class = c(class, "rubricllm_backend_process_error"), ...))
}

# Internal transport for a resolved executable. Keep output private to callers
# and preserve nonzero exits (including partial results) for the CLI layer.
# A transport failure exposes only a package diagnostic, never partial output.
# `env` is the complete environment supplied to processx, never an overlay.
# A streaming caller consumes stderr bytes as they arrive and receives empty
# captured stderr. Stdout retains its usual independent capture limit.
run_backend_process <- function(executable, args, env = backend_process_env(),
                                timeout = 30, max_output_bytes = 1048576L,
                                stderr_callback = NULL, on_poll = NULL, deadline = NULL) {
  stopifnot(is.character(env), length(env) > 0L, !anyNA(env),
            !is.null(names(env)), all(nzchar(names(env))), !anyNA(names(env)),
            is.numeric(timeout), length(timeout) == 1L, !is.na(timeout), timeout > 0,
            is.numeric(max_output_bytes), length(max_output_bytes) == 1L,
            is.finite(max_output_bytes), max_output_bytes >= 1,
            max_output_bytes < .Machine$integer.max,
            max_output_bytes == floor(max_output_bytes),
            is.null(stderr_callback) || is.function(stderr_callback),
            is.null(on_poll) || is.function(on_poll))
  # Python bytecode would change the verified managed installation tree.
  env[["PYTHONDONTWRITEBYTECODE"]] <- "1"
  scoring_remaining_time(deadline)
  launch_error <- function() {
    backend_process_error(
      paste0("Could not start JudgmentLLM. Check the executable and its ",
             "installation in the reviewed backend environment."),
      "rubricllm_backend_launch_failed"
    )
  }
  requested <- executable
  executable <- resolve_backend_file(executable)
  if (is.null(executable) || !backend_launcher_format(executable) ||
      !judgment_verify_process_launch(requested, executable)) launch_error()
  unix <- .Platform$OS.type == "unix"
  command <- executable
  if (unix) {
    command <- backend_exec_helper()
    if (is.null(command)) {
      backend_process_error(
        "The POSIX launch helper is missing or incompatible. Reinstall rubricLLM.",
        "rubricllm_backend_launch_failed"
      )
    }
    args <- c(executable, args)
  }
  # Routine process caps apply within any deadline shared by the caller.
  force(args)
  deadline <- min(deadline %||% Inf, scoring_elapsed_time() + timeout)
  process <- NULL
  stderr_pipe <- NULL
  completed <- FALSE
  on.exit(suspendInterrupts({
    if (!is.null(process)) {
      suppressWarnings(try(process$kill(grace = 0), silent = TRUE))
      if (!completed) {
        # Also look for marked descendants when the original child already exited.
        suppressWarnings(try(process$kill_tree(), silent = TRUE))
      }
    }
    for (connection in stderr_pipe) suppressWarnings(try(close(connection), silent = TRUE))
  }))
  suspendInterrupts({
    regular <- tryCatch(backend_file_is_executable(executable),
                        warning = function(w) FALSE, error = function(e) FALSE)
    if (!regular) launch_error()
    # Windows polling can decode buffered bytes before the first raw read.
    process <- tryCatch(suppressWarnings({
      # processx's "|" uses a socket on POSIX. Batch progress requires a pipe.
      if (unix && !is.null(stderr_callback)) {
        stderr_pipe <- processx::conn_create_proc_pipepair("binary")
      }
      scoring_remaining_time(deadline)
      processx::process$new(
        command, args, env = env, stdout = "|",
        stderr = if (is.null(stderr_pipe)) "|" else stderr_pipe[[1L]], encoding = "binary",
        poll_connection = if (unix) TRUE else NULL,
        cleanup = TRUE, cleanup_tree = TRUE, windows_hide_window = TRUE
      )
    }), rubricllm_backend_timeout = function(e) stop(e),
      error = function(e) launch_error()
    )
    if (!is.null(stderr_pipe)) close(stderr_pipe[[1L]])
  })
  result <- tryCatch(
    suppressWarnings({
      if (unix && !backend_exec_started(process, deadline)) launch_error()
      collect_backend_output(process, deadline, max_output_bytes, stderr_callback,
                             if (!is.null(stderr_pipe)) stderr_pipe[[2L]], on_poll)
    }),
    error = function(e) {
      if (inherits(e, "rubricllm_backend_process_error")) stop(e)
      backend_process_error("Could not collect JudgmentLLM process output.",
                            "rubricllm_backend_io_failed")
    }
  )
  completed <- TRUE
  result
}

backend_exec_helper <- function(path = system.file("exec", .Platform$r_arch,
                                                  "rubricllm-exec", package = "rubricLLM")) {
  tryCatch({
    if (!nzchar(path) || !backend_file_is_executable(path)) return(NULL)
    record <- paste0(path, ".identity")
    if (!isTRUE(fs::file_info(record, fail = FALSE, follow = FALSE)$type == "file")) {
      return(NULL)
    }
    # Only pass the package-built binary to processx. Reject a foreign or
    # damaged installation before processx could try to interpret that file.
    expected <- readLines(record, n = 3L)
    actual <- c(R.version$platform, unname(tools::md5sum(path)))
    if (!anyNA(actual) && identical(expected, actual)) path
  }, warning = function(w) NULL, error = function(e) NULL)
}

backend_exec_started <- function(process, deadline) {
  channel <- process$get_poll_connection()
  status <- raw()
  while (processx::conn_is_incomplete(channel)) {
    remaining <- deadline - scoring_elapsed_time()
    if (remaining <= 0) {
      backend_process_error("The JudgmentLLM process timed out.",
                            "rubricllm_backend_timeout")
    }
    processx::poll(list(channel), ceiling(min(remaining * 1000, 100)))
    status <- c(status, processx::conn_read_bytes(channel, 2L - length(status)))
    if (length(status) >= 2L) return(FALSE)
  }
  identical(status, as.raw(1L))
}

backend_launcher_format <- function(executable) {
  if (.Platform$OS.type == "windows") {
    return(grepl("\\.exe$", executable, ignore.case = TRUE))
  }
  # This screen rejects obvious format mismatches before the direct OS launch.
  header <- tryCatch(
    suppressWarnings(readBin(executable, "raw", 256L)), error = function(e) raw()
  )
  if (length(header) < 4L) return(FALSE)
  magic <- paste0(header[1:4], collapse = "")
  if (magic %in% c("7f454c46", "feedface", "cefaedfe", "feedfacf", "cffaedfe",
                   "cafebabe", "bebafeca", "cafebabf", "bfbafeca")) return(TRUE)
  if (!identical(header[1:2], charToRaw("#!"))) return(FALSE)
  end <- match(as.raw(10L), header, nomatch = length(header) + 1L)
  if (end > 256L) return(FALSE)
  line <- header[seq_len(end - 1L)]
  !any(line == as.raw(0L)) &&
    grepl("^#![ \t]*/[^ \t\r]+", rawToChar(line), useBytes = TRUE)
}

collect_backend_output <- function(process, deadline, limit, stderr_callback = NULL,
                                   stderr_pipe = NULL, on_poll = NULL) {
  channels <- list(stdout = process$get_output_connection(),
                   stderr = if (is.null(stderr_pipe)) process$get_error_connection() else stderr_pipe)
  reads <- list(stdout = process$read_output_bytes, stderr = process$read_error_bytes)
  if (!is.null(stderr_pipe)) {
    reads$stderr <- function(n) processx::conn_read_bytes(stderr_pipe, n)
  }
  chunks <- list(stdout = list(), stderr = list())
  sizes <- c(stdout = 0L, stderr = 0L)

  repeat {
    open <- vapply(channels, processx::conn_is_incomplete, logical(1))
    pipes_open <- any(open)
    if (!pipes_open && !process$is_alive()) break
    remaining <- deadline - scoring_elapsed_time()
    if (remaining <= 0) {
      backend_process_error("The JudgmentLLM process timed out.",
                            "rubricllm_backend_timeout")
    }
    if (!is.null(on_poll)) on_poll()
    wait_ms <- ceiling(min(remaining * 1000, 100))
    if (!pipes_open) {
      process$wait(wait_ms)
      next
    }
    # The completed launch handshake can keep process-wide polling ready.
    # Poll only streams that can still deliver bytes or EOF.
    ready <- processx::poll(channels[open], wait_ms)
    for (stream in names(ready)[vapply(ready, identical, logical(1), "ready")]) {
      drain <- stream == "stderr" && !is.null(stderr_callback)
      size <- if (drain) 8192L else min(8192L, limit + 1L - sizes[[stream]])
      bytes <- reads[[stream]](size)
      if (!length(bytes)) next
      if (drain) {
        stderr_callback(bytes)
        next
      }
      sizes[[stream]] <- sizes[[stream]] + length(bytes)
      if (sizes[[stream]] > limit) {
        backend_process_error("JudgmentLLM exceeded its process output limit.",
                              "rubricllm_backend_output_limit", stream = stream)
      }
      chunks[[stream]][[length(chunks[[stream]]) + 1L]] <- bytes
    }
  }
  output <- lapply(chunks, function(parts) {
    bytes <- do.call(c, parts)
    if (!length(bytes)) return("")
    string <- if (!any(bytes == as.raw(0L))) rawToChar(bytes)
    if (is.null(string) || !validUTF8(string)) {
      backend_process_error(
        "JudgmentLLM returned non-text output. Check the selected executable and installation.",
        "rubricllm_backend_output_invalid"
      )
    }
    Encoding(string) <- "UTF-8"
    string
  })
  c(list(status = process$get_exit_status()), output)
}
