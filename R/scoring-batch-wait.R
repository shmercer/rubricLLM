#' Wait for and collect accepted native Batch jobs
#'
#' @param run The original [rubricllm_run][read_scoring_run] Batch handle or the
#'   path to its original store.
#' @param backend Explicit path to the console installed from the
#'   `batch_wait_backend` wheel in `compatibility.json`, or a descriptor from
#'   [rubricllm_backend()] for that console. Verify the wheel SHA-256 at
#'   installation because other reviewed wheels report the same version.
#' @param wait_seconds Optional positive finite total wait in seconds, up
#'   to 86,400. `NULL` uses the backend's short wait (30 seconds).
#' @param poll_interval_seconds Optional positive finite interval between
#'   polls in seconds. `NULL` uses the backend's cadence. For an extended
#'   wait, the backend uses at least 30 seconds between passes.
#' @param api_key Optional OpenAI key for the original account, sent only in
#'   the child environment.
#' @param mock_fixture Optional original synthetic fixture for
#'   `mock/synthetic`.
#' @param openai_study_seal Optional exact SHA-256 of the original manifest
#'   for a Responses run already approved through JudgmentLLM. Use the
#'   original approved credential.
#' @return A version-1 JudgmentLLM collection envelope with `backend_version`,
#'   `exit_status`, and `run` attributes. Exit 3 gives `status = "partial"`
#'   with the original receipt in `attr(result, "run")`. Inspect `data$batch`
#'   and use the same store for a later collection.
#' @details The collector waits on original accepted jobs in `mock/synthetic`
#'   and the supported OpenAI Responses and Chat Completions routes.
#'   JudgmentLLM verifies the original scope and retains durable evidence.
#'   R allows 30 additional seconds for startup, cleanup and reporting.
#'   An earlier backend approval expiry still ends collection.
#'
#'   Backend command errors carry the original run and validated response.
#'   During backend selection or collection, local interruption raises
#'   `rubricllm_scoring_interrupted` and a subprocess timeout raises
#'   `rubricllm_backend_timeout`. Both carry the original run and the
#'   `"batch collect"` command. Inspect
#'   [scoring_status()] after either condition and collect again from the
#'   original store as needed.
#' @seealso [submit_scoring_batch()], [scoring_status()]
#' @export
collect_scoring_batch <- function(run, backend = NULL, wait_seconds = NULL,
                                  poll_interval_seconds = NULL, api_key = NULL,
                                  mock_fixture = NULL, openai_study_seal = NULL) {
  duration <- batch_wait_seconds(wait_seconds, "wait_seconds", maximum = 86400)
  interval <- batch_wait_seconds(poll_interval_seconds, "poll_interval_seconds")
  run <- scoring_saved_handle(run)
  if (run$mode != "batch_native" || !run$provider %in% c("mock", "openai") || !batch_route(run)) {
    batch_unsupported("This run's route has no supported native Batch collector in rubricLLM.", run)
  }
  if (is.null(run$run_id) || is.null(run$batch)) {
    stop(errorCondition("Collection requires the original verified Batch preparation receipt.",
                        class = "rubricllm_run_identity_error", run = run))
  }
  manifest_sha256 <- batch_manifest_digest(run$batch$manifest, run)
  if (!identical(manifest_sha256, run$batch$manifest_sha256)) {
    batch_protocol_error("Batch manifest", run)
  }
  if (!is.null(openai_study_seal) &&
      !(identical(run$provider, "openai") && identical(run$endpoint, "responses") &&
        identical(openai_study_seal, manifest_sha256))) {
    stop("`openai_study_seal` must be the original Responses preparation SHA-256.", call. = FALSE)
  }
  fixture <- live_fixture_args(run, mock_fixture)
  provider <- if (run$provider != "mock") run$provider
  env <- if (!is.null(provider) || !is.null(api_key)) backend_credential_env(provider, api_key)
  args <- c("--wait", duration, interval, fixture,
            if (!is.null(openai_study_seal)) c("--openai-study-seal", openai_study_seal))
  response <- batch_call("collect", run, backend, args, api_key = api_key, env = env,
                         timeout = (wait_seconds %||% 30) + 30)
  if (response$status == "error") batch_command_error(response, run)
  attr(response, "run") <- run
  response
}

batch_wait_seconds <- function(value, field, maximum = Inf) {
  if (is.null(value)) return(character())
  if (is.object(value) || !is.null(dim(value)) || is.complex(value) ||
      !result_number(value) || value <= 0 || value > maximum) {
    limit <- if (is.finite(maximum)) sprintf(" up to %d", maximum) else ""
    stop(sprintf("`%s` must be a positive finite number of seconds%s.", field, limit),
         call. = FALSE)
  }
  c(paste0("--", chartr("_", "-", field)),
    trimws(formatC(value, format = "g", digits = 17, decimal.mark = ".")))
}

batch_wait_backend <- function(run, backend) {
  required <- function() {
    batch_unsupported(paste0(
      "Set `backend` to the JudgmentLLM console from the `batch_wait_backend` wheel ",
      "in `compatibility.json`. Its `batch collect --help` must list ",
      "`--wait`, `--wait-seconds`, and `--poll-interval-seconds`."
    ), run)
  }
  if (is.null(backend)) required()
  backend <- scoring_run_backend(run, backend)
  help <- run_backend_process(
    backend$executable, c("batch", "collect", "--help"),
    env = c(backend_process_env(), NO_COLOR = "1", TERMINAL_WIDTH = "160"), timeout = 5
  )
  flags <- c("--wait", "--wait-seconds", "--poll-interval-seconds")
  if (!identical(help$status, 0L) ||
      !all(vapply(flags, function(flag) {
        grepl(paste0("(^|[[:space:]])", flag, "([[:space:]]|$)"), help$stdout, perl = TRUE)
      }, logical(1)))) required()
  backend
}
