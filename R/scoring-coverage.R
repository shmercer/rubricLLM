#' Inspect coverage of the pinned scoring configuration
#'
#' @return A data frame with schema versions, JudgmentLLM field or operation,
#'   coverage status, R mapping, and scope/evidence. The reviewed backend pin
#'   and inventory version are attached as attributes.
#' @details `supported` means the mapped R field or operation is available
#'   within the scope recorded in that row.
#'   `deferred` identifies remaining R work, `inapplicable` identifies fields
#'   outside this rubric contract, `unverified` identifies missing evidence,
#'   and `upstream_unavailable` identifies missing public interfaces or
#'   unavailable backend operations.
#'   Use installed JudgmentLLM validation for the actual route and model.
#' @export
scoring_coverage <- function() {
  path <- function(file) system.file(file, package = "rubricLLM", mustWork = TRUE)
  contract <- jsonlite::read_json(path("scoring-contract.json"))
  pin <- jsonlite::read_json(path("compatibility.json"))$backend
  if (!identical(contract$backend, pin[c("version", "commit", "wheel_sha256")])) {
    stop("Scoring coverage pin differs from compatibility.json. Review the field and CLI contracts.",
         call. = FALSE)
  }
  coverage <- utils::read.delim(path("scoring-coverage.tsv"), colClasses = "character",
                               quote = "", na.strings = NULL, check.names = FALSE)
  attr(coverage, "backend") <- pin
  attr(coverage, "inventory_version") <- contract$inventory_version
  coverage
}
