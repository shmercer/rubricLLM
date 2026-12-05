# Development-only installed-wheel check. Run from the source root in a
# credential-free, network-isolated environment.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, file.exists(args))
backend <- normalizePath(args, mustWork = TRUE)
pkgload::load_all(quiet = TRUE)
local({
  directory <- tempfile("scoring-config-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  path <- function(name) file.path(directory, name)
  process <- function(...) processx::run(backend, c(...), error_on_status = FALSE)
  version <- process("--version")
  stopifnot(version$status == 0L)
  rubricLLM:::check_backend_version(version$stdout)

  rubric <- rubric_spec("001", "Writing", list(
    rubric_trait("01", "Clarity", "", c(Low = 0, High = 3)),
    rubric_trait("02", "Evidence", "", c(Low = 0, High = 7))))
  write_rubric(rubric, path("rubric.json"))
  writeLines('{"schema_version":1,"item_id":"007","text":"A synthetic example."}',
             path("responses.jsonl"))
  v3 <- function(model) scoring_spec("openai", "responses", model, "responses.jsonl", "rubric.json",
    capture = "minimal", generation = generation_spec(temperature = 0L, effort = "none"),
    prompt = prompt_spec(structured_output = "text"),
    execution = execution_spec(grouping = "grouped", groups = list(c("02", "01")), explanations = FALSE))
  v4 <- scoring_spec("mock", "synthetic", "offline-v4", "responses.jsonl", rubric, 4,
    exemplars = list(rubric_exemplar("008", "An example anchor.", scores = c("01" = "High"))),
    prompt = prompt_spec(exemplar_ids_by_trait = list("01" = "008", "02" = character()),
                         output_instructions = "Score only the given question."),
    execution = execution_spec(request_grouping = list(mode = "auto", max_questions_per_request = 2)))
  probe <- function(spec, command, expected_status = 0L) {
    file <- path("spec.json")
    writeLines(enc2utf8(scoring_json(spec)), file, useBytes = TRUE)
    result <- process(command, "--config", file, "--json")
    envelope <- jsonlite::parse_json(result$stdout)
    if (result$status != expected_status) stop(result$stdout, call. = FALSE)
    stopifnot(envelope$schema_version == 1L, envelope$command == command)
    envelope$data
  }
  generative <- v3("gpt-6-luna")
  stopifnot(isTRUE(probe(generative, "validate")$valid))
  plan <- probe(generative, "plan")
  stopifnot(plan$logical_tasks == 2L, plan$requests == 1L,
            identical(plan$trait_groups, list(list("02", "01"))))
  cat("V3 OpenAI Responses offline: valid, two traits in one request in the requested order.\n")
  validated <- probe(v4, "validate")
  stopifnot(isTRUE(validated$valid), validated$decisions$logical_tasks == 2L,
            validated$decisions$physical_requests == 1L)
  plan <- probe(v4, "plan")
  stopifnot(plan$run_spec_version == 4L, plan$logical_tasks == 2L, plan$requests == 1L)
  cat("V4 mock Decisions: valid, two questions in one request with explicit exemplar selection.\n")
  rejected <- probe(v3("gpt-4.1-mini"), "validate", 2L)
  codes <- vapply(rejected$issues, "[[", "", "code")
  stopifnot(identical(rejected$valid, FALSE), "unsupported_cache_policy" %in% codes)
  cat("Unadmitted V3 model: JudgmentLLM rejects the configuration offline.\n")
})
