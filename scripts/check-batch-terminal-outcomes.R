# Run with an installed rubricLLM and sockets blocked. The fixture root
# contains the original synthetic split stores from the consolidated Batch check.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
baseline <- args[[1L]]
diagnostics <- args[[2L]]
fixtures <- args[[3L]]

check_cut <- function(provider) {
  fixture <- file.path(fixtures, provider, "split")
  store <- file.path(fixture, "store")
  combined <- provider != "gemini"
  bundle <- readLines(file.path(fixture, if (combined) "combined.txt" else "original.txt"))
  previous <- scoring_batch_coverage(store, bundle, backend = baseline, include_retries = combined,
                                     inspect_retries = FALSE)
  snapshot <- function() {
    tools::md5sum(list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE))
  }
  before <- snapshot()
  report <- scoring_batch_coverage(store, bundle, backend = diagnostics, include_retries = combined,
                                   inspect_retries = FALSE)
  attempts <- report$attempts
  fields <- c("run_id", "request_uid", "attempt_id", "outcome", "original_attempt", "retry_eligible",
              "retry_dispatch_ready", "retry_reason")
  stopifnot(identical(snapshot(), before), identical(report$cut, previous$cut),
            identical(report$assessments, previous$assessments),
            identical(report$request_counts, previous$request_counts),
            identical(report$usage, previous$usage),
            identical(attempts[fields], previous$attempts[fields]),
            all(is.na(attempts$provider_message)), any(!is.na(attempts$terminal_outcome)),
            all(is.na(attempts$terminal_outcome[!attempts$original_attempt])))
  codes <- stats::na.omit(attempts$provider_code)
  if (provider == "gemini") {
    stopifnot(is.integer(attempts$provider_code), setequal(codes, c(13L, 14L)),
              setequal(stats::na.omit(attempts$judgmentllm_diagnostic), c("INTERNAL (13)", "UNAVAILABLE (14)")))
  } else {
    stopifnot(is.character(attempts$provider_code), all(is.na(attempts$judgmentllm_diagnostic)))
  }
  cat(provider, "preserved the cut, science and attempt states with", sum(!is.na(attempts$terminal_outcome)),
      "verified terminal diagnostics.\n")
}

invisible(lapply(c("openai", "anthropic", "gemini"), check_cut))
