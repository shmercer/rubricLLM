# These fixtures model earlier consoles with direct local stores. Installed
# witnesses exercise the real project resolver and claim boundary separately.
local_direct_scoring_fixture <- function(.env = parent.frame()) {
  testthat::local_mocked_bindings(
    scoring_project_location = function(...) NULL,
    scoring_claim_ordinary_stage = function(run_dir, backend, deadline, managed = FALSE) {
      if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
        stop("Supply a new run directory with an existing parent.", call. = FALSE)
      }
      if (managed) initialize_managed_scoring_store(backend, run_dir, deadline)
    },
    .package = "rubricLLM",
    .env = .env
  )
}
