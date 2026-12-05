# Run from the repository root with Rscript --vanilla scripts/check-posix-helper.R.
check_posix_helper <- function() {
  stopifnot(.Platform$OS.type == "unix", file.exists("src/backend-exec.c"))
  work <- tempfile("rubricllm-helper-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  package <- file.path(work, "rubricLLM")
  library_path <- file.path(work, "library")
  dir.create(package)
  dir.create(library_path)
  files <- c("DESCRIPTION", "LICENSE", "NAMESPACE", "R", "inst", "man", "src")
  stopifnot(file.copy(files, package, recursive = TRUE))

  source <- file.path(package, "src", "backend-exec.c")
  helper <- file.path(package, "src", "rubricllm-exec")
  unlink(helper)
  writeLines("inert packaging fixture", helper)
  stopifnot(file.access(helper, 1L) != 0L,
            Sys.setFileTime(source, as.POSIXct("2000-01-01", tz = "UTC")),
            file.mtime(helper) > file.mtime(source))
  placeholder <- unname(tools::md5sum(helper))

  # --clean runs cleanup after installation, leaving the stale input in place
  # until the build rule runs. --preclean would mask reuse of the helper.
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "--clean", "-l", shQuote(library_path),
                      shQuote(package)))
  stopifnot(status == 0L, !file.exists(helper))
  library(rubricLLM, lib.loc = library_path)
  installed <- rubricLLM:::backend_exec_helper()
  stopifnot(length(installed) == 1L, unname(tools::md5sum(installed)) != placeholder)

  result <- rubricLLM:::run_backend_process(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", "cat(commandArgs(TRUE))", "rebuilt helper")
  )
  stopifnot(identical(result, list(status = 0L, stdout = "rebuilt helper", stderr = "")))
  cat("Fresh POSIX helper installed and launched. Build artifact cleaned.\n")
}

check_posix_helper()
