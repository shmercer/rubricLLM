# These fixtures model earlier consoles with direct local stores. Installed
# witnesses exercise the real project resolver and claim boundary separately.
local_direct_scoring_fixture <- function(.env = parent.frame()) {
  stage <- stage_scoring_run
  testthat::local_mocked_bindings(
    scoring_project_location = function(...) NULL,
    stage_scoring_run = function(..., managed = NULL, live_managed_retry = NULL, project = NULL) {
      if (!is.null(managed) || !is.null(live_managed_retry)) project <- list()
      stage(..., managed = managed, live_managed_retry = live_managed_retry, project = project)
    },
    scoring_claim_ordinary_stage = function(run_dir, backend, deadline) {
      if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
        stop("Supply a new run directory with an existing parent.", call. = FALSE)
      }
    },
    .package = "rubricLLM",
    .env = .env
  )
}
