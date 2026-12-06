# Development-only check with installed rubricLLM and the reviewed CLI.
# Verify the wheel provenance separately and run with networking disabled.
args <- commandArgs(TRUE)
if (!length(args) %in% c(1L, 2L, 4L)) {
  stop("Supply the installed JudgmentLLM console and, for CI, the startup probe directory.", call. = FALSE)
}
library(rubricLLM)

check_scoring_config <- function(backend) {
  cat(R.version.string, "| installed JudgmentLLM", backend$version, "\n")
  directory <- tempfile("scoring caf\u00e9 & ")
  dir.create(directory, mode = "0700")
  before <- setwd(directory)
  on.exit({
    setwd(before)
    unlink(directory, recursive = TRUE)
  })
  dir.create("source files")
  rubric <- rubric_spec("001", "Writing", list(
    rubric_trait("01", "Clarity", "", c(Low = 0, High = 3)),
    rubric_trait("02", "Evidence", "", c(Low = 0, High = 7))))
  write_rubric(rubric, "source files/rubric.json")
  essay <- "  A synthetic caf\u00e9 example.\nSecond line.  "
  anchor <- "Inert exemplar text."
  writeLines(jsonlite::toJSON(list(schema_version = 1L, item_id = "007", text = essay),
                             auto_unbox = TRUE), "source files/responses.jsonl", useBytes = TRUE)
  writeLines(c("Fixture instructions.", "{{ rubric }}", "{{ exemplars }}",
               "{{ output_instructions }}", "{{ response }}"), "source files/prompt.txt")
  writeLines(jsonlite::toJSON(list(schema_version = 1L, exemplars = list(list(
    schema_version = 1L, exemplar_id = "008", text = anchor,
    scores = list("01" = "High", "02" = "Low")))), auto_unbox = TRUE),
    "source files/exemplars.json", useBytes = TRUE)
  examples <- list(rubric_exemplar("008", anchor, scores = c("01" = "High", "02" = "Low"),
                                  metadata = list(origin = "synthetic", verified = FALSE)))

  check_import <- function(spec, expected) {
    config <- file.path(directory, "import.json")
    writeLines(scoring_json(spec), config, useBytes = TRUE)
    on.exit(unlink(config))
    imported <- read_scoring_spec(config)
    prior <- setwd(dirname(directory))
    on.exit(setwd(prior), add = TRUE)
    stopifnot(identical(scoring_json(imported), scoring_json(spec)),
              identical(validate_scoring(imported, backend)$data, expected))
  }

  # Compare the R return with direct CLI output from the same typed JSON, in
  # the directory where its relative paths were authored.
  direct <- function(spec, command, selectors = character()) {
    config <- file.path(directory, "direct.json")
    on.exit(unlink(config))
    writeLines(enc2utf8(scoring_json(spec)), config, useBytes = TRUE)
    result <- rubricLLM:::run_backend_process(
      backend$executable, c(command, "--config", config, selectors, "--json"),
      env = c(rubricLLM:::backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
    )
    stopifnot(result$status == 0L)
    jsonlite::parse_json(result$stdout)
  }

  v3 <- function(model = "gpt-6-luna", generation = generation_spec(temperature = 0L, effort = "none")) {
    scoring_spec("openai", "responses", model,
      list(path = "source files/responses.jsonl", format = NULL, allow_empty_text = FALSE),
      "source files/rubric.json", exemplars = "source files/exemplars.json",
      capture = "minimal", output_path = "unused-run-data", generation = generation,
      prompt = prompt_spec(file = "source files/prompt.txt", structured_output = "text",
                           native_mechanism = NULL),
      execution = execution_spec(grouping = "grouped", groups = list(c("02", "01")),
                                 explanations = FALSE, tier = NULL))
  }
  generative <- v3()
  missing <- tryCatch(
    plan_scoring(generative, backend = file.path(directory, "missing-judgmentllm")),
    rubricllm_backend_not_found = identity
  )
  stopifnot(inherits(missing, "rubricllm_backend_not_found"),
            grepl("reviewed JudgmentLLM wheel", conditionMessage(missing), fixed = TRUE))
  cat("Missing explicit backend: actionable error before planning.\n")

  report <- validate_scoring(generative, backend)
  plan <- plan_scoring(generative, backend)$data
  preview <- preview_scoring(generative, "007", "01", backend)$data
  stopifnot(isTRUE(report$data$valid), attr(report, "exit_status") == 0L,
            identical(attr(report, "backend_version"), backend$version),
            identical(report$data, direct(generative, "validate")$data),
            identical(plan, direct(generative, "plan")$data),
            plan$logical_tasks == 2L, plan$requests == 1L,
            identical(plan$trait_groups, list(list("02", "01"))),
            "estimated_cost" %in% names(plan), is.null(plan$estimated_cost),
            identical(preview, direct(generative, c("templates", "preview"),
                                      c("--item-id=007", "--trait=01"))$data),
            identical(preview, preview_scoring(generative, "007", backend = backend)$data),
            grepl(essay, preview$text, fixed = TRUE), grepl(anchor, preview$text, fixed = TRUE),
            identical(preview$exemplar_ids, list("008")),
            identical(preview$output_schema$type, "object"),
            identical(preview$output_commitment$selection$mechanism, "text"),
            identical(vapply(preview$output_commitment$contract$traits, `[[`, "", "trait_id"),
                      c("02", "01")),
            identical(preview$output_commitment$contract$explanations, FALSE))
  cat("V3: exact CLI text/schema, explicit FALSE, relative source paths, ordered two-trait request.\n")

  # The installed backend treats explicit zero as requested sampling.
  # With reasoning omitted it rejects zero, and accepts the omitted control.
  zero <- validate_scoring(v3(generation = generation_spec(temperature = 0L)), backend)
  omitted <- validate_scoring(v3(generation = generation_spec()), backend)
  sparse <- validate_scoring(v3(generation = generation_spec(temperature = NULL, effort = NULL)), backend)
  stopifnot(identical(zero$data$valid, FALSE), attr(zero, "exit_status") == 2L,
            "generation.temperature" %in% vapply(zero$data$issues, `[[`, "", "field"),
            isTRUE(omitted$data$valid), identical(omitted, sparse))
  cat("V3: backend distinguishes explicit zero from omitted sampling and accepts sparse null equivalence.\n")
  check_import(generative, report$data)
  check_import(v3(generation = generation_spec(temperature = 0L)), zero$data)

  instructions <- "Score this question only. {{ literal }}\n"
  decisions <- scoring_spec("mock", "synthetic", "offline-v4", "source files/responses.jsonl", rubric, 4L,
    exemplars = examples, output_path = "unused-run-data",
    prompt = prompt_spec(exemplar_ids_by_trait = list("01" = "008", "02" = character()),
                         output_instructions = instructions),
    execution = execution_spec(explanations = FALSE, tier = NULL,
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  validated <- validate_scoring(decisions, backend)$data
  check_import(decisions, validated)
  cat("V3/V4 typed JSON import: validation and rejection agree with the original spec from another directory.\n")
  plan <- plan_scoring(decisions, backend)$data
  preview <- preview_scoring(decisions, "007", "02", backend)$data
  stopifnot(isTRUE(validated$valid), validated$decisions$logical_tasks == 2L,
            validated$decisions$physical_requests == 1L,
            plan$run_spec_version == 4L, plan$logical_tasks == 2L, plan$requests == 1L,
            identical(preview, direct(decisions, c("templates", "preview"),
                                      c("--item-id=007", "--trait=02"))$data),
            identical(preview$shared_input, essay),
            identical(vapply(preview$questions, `[[`, "", "trait_id"), c("01", "02")),
            grepl(anchor, preview$questions[[1L]]$instructions, fixed = TRUE),
            !grepl(anchor, preview$questions[[2L]]$instructions, fixed = TRUE),
            all(vapply(preview$questions, function(q) grepl("{{ literal }}", q$instructions, fixed = TRUE),
                       logical(1))))
  cat("V4 mock: exact shared input and two ordered questions, per-trait exemplar selection.\n")

  check_prompt_authoring(backend, generative, decisions, essay, anchor, instructions)

  for (route in list(
    list(provider = "typesafe", endpoint = "systemone", model = "jev-1.14.0",
         plan_version = 2L, limit_version = 3L, local_body_bytes = 8388608L),
    list(provider = "gemini", endpoint = "decisions", model = "gemini-decision-1",
         plan_version = 3L, limit_version = 4L, local_body_bytes = 262144L)
  )) {
    spec <- scoring_spec(route$provider, route$endpoint, route$model,
      "source files/responses.jsonl", rubric, 4L, execution = decisions$execution)
    plan <- plan_scoring(spec, backend)$data
    stopifnot(identical(plan, direct(spec, "plan")$data),
              identical(plan$plan_version, route$plan_version), plan$run_spec_version == 4L,
              plan$logical_tasks == 2L, plan$requests == 1L,
              identical(plan$limits$limit_version, route$limit_version),
              identical(plan$limits$local_body_bytes, route$local_body_bytes))
    cat(sprintf("V4 %s: exact plan version %d payload with counts and limits.\n",
                route$provider, plan$plan_version))
  }

  decisions$execution$request_grouping <- NULL
  decisions$execution$tier <- NULL
  split <- plan_scoring(decisions, backend)$data
  question <- preview_scoring(decisions, "007", "02", backend)$data
  first_question <- preview_scoring(decisions, "007", backend = backend)$data
  stopifnot(split$logical_tasks == 2L, split$requests == 2L, length(question$questions) == 1L,
            identical(question$questions[[1L]]$trait_id, "02"), length(first_question$questions) == 1L,
            identical(first_question$questions[[1L]]$trait_id, "01"))
  independent <- generative
  independent$execution <- execution_spec(grouping = "independent", explanations = FALSE)
  ambiguity <- tryCatch(preview_scoring(independent, "007", backend = backend), error = identity)
  missing_item <- tryCatch(preview_scoring(decisions, "999", "02", backend), error = identity)
  rejected <- validate_scoring(v3("gpt-4.1-mini"), backend)
  missing_input <- decisions
  missing_input$input <- "absent.jsonl"
  bad_validation <- tryCatch(validate_scoring(missing_input, backend), error = identity)
  bad_plan <- tryCatch(plan_scoring(missing_input, backend), error = identity)
  stopifnot(inherits(ambiguity, "rubricllm_backend_command_error"), ambiguity$exit_status == 2L,
            inherits(missing_item, "rubricllm_backend_command_error"), missing_item$exit_status == 2L,
            identical(rejected$data$valid, FALSE),
            "unsupported_cache_policy" %in% vapply(rejected$data$issues, `[[`, "", "code"),
            inherits(bad_validation, "rubricllm_backend_command_error"),
            bad_validation$exit_status == 1L, identical(bad_validation$category, "execution"),
            inherits(bad_plan, "rubricllm_backend_command_error"),
            bad_plan$exit_status == 1L, identical(bad_plan$category, "execution"),
            identical(list.files(all.files = TRUE, no.. = TRUE), "source files"))
  cat("Offline failures: ambiguous and unknown selectors, missing input and unsupported V3 model. No run artifacts.\n")
}

check_prompt_authoring <- function(backend, generative, decisions, essay, anchor, instructions) {
  launch <- function(args) rubricLLM:::run_backend_process(
    backend$executable, args,
    env = c(rubricLLM:::backend_process_env(), PYTHONDONTWRITEBYTECODE = "1", PYTHONUTF8 = "1")
  )
  listing <- launch(c("templates", "list"))
  stopifnot(listing$status == 0L, identical(list_prompt_presets(backend), listing$stdout))
  preset <- "rubric_scores_only"
  preset_path <- file.path("source files", "installed preset.txt")
  stopifnot(launch(c("templates", "init", "--preset", preset, "--output", preset_path))$status == 0L)
  copied <- get_prompt_preset(preset, backend)
  stopifnot(identical(copied, read_prompt_template(preset_path)),
            identical(get_prompt_preset(preset, backend), copied))
  absent <- tryCatch(get_prompt_preset("unknown-preset", backend), error = identity)
  stopifnot(inherits(absent, "rubricllm_backend_command_error"), absent$exit_status == 2L)
  revised <- edit_prompt_template(copied, function(x) paste0("Fixture edit.\n", x))
  stopifnot(!identical(revised$source_sha256, copied$source_sha256),
            identical(get_prompt_preset(preset, backend), copied))
  for (name in c("unknown-preset", "pairwise_forced_choice")) {
    wrong_preset <- generative
    wrong_preset$prompt <- prompt_spec(preset = name, structured_output = "text")
    rejected <- tryCatch(preview_scoring(wrong_preset, "007", "02", backend), error = identity)
    stopifnot(inherits(rejected, "rubricllm_backend_command_error"))
  }
  cat("Presets: installed listing, byte-identical preset copy and backend admission.\n")

  advanced <- prompt_template(paste(
    "  Caf\u00e9 instructions.",
    "{% for entry in traits %}{{ entry['block'] }}{% endfor %}",
    "{% for entry in exemplar_items %}{{ entry['block'] }}{% endfor %}",
    "{{ output_instructions }}", "{{ response }}", sep = "\n"
  ), mode = "advanced")
  selection <- prompt_template_registry()
  selection <- register_prompt_template(selection, "advanced", advanced)
  registry_path <- file.path("source files", "prompt registry.json")
  save_prompt_templates(selection, registry_path)
  draft <- get_prompt_template(load_prompt_templates(registry_path), "advanced")
  stopifnot(identical(draft, advanced))
  draft_path <- file.path("source files", "custom caf\u00e9.txt")
  stage <- function(spec, template) {
    spec$prompt$file <- write_prompt_template(template, draft_path, overwrite = TRUE)
    spec$prompt$advanced <- identical(template$mode, "advanced")
    spec
  }
  preview <- function(spec) preview_scoring(spec, "007", "02", backend)$data
  expect_rejected <- function(spec, status = 2L) {
    result <- tryCatch(preview(spec), error = identity)
    stopifnot(inherits(result, "rubricllm_backend_command_error"), result$exit_status == status)
    result
  }
  generative$exemplars <- list(
    rubric_exemplar("009", "Another exemplar.", scores = c("01" = "Low", "02" = "High")),
    rubric_exemplar("008", anchor, scores = c("01" = "High", "02" = "Low"))
  )
  rendered <- preview(stage(generative, draft))
  stopifnot(startsWith(rendered$text, "  Caf\u00e9 instructions.\n"),
            grepl(essay, rendered$text, fixed = TRUE),
            identical(rendered$exemplar_ids, list("009", "008")))

  simple <- prompt_template("{{ criterion }}\n{{ exemplars }}\n{{ output_instructions }}\n{{ response }}")
  stopifnot(grepl(essay, preview(stage(generative, simple))$text, fixed = TRUE))
  for (invalid in c(
    "{{ rubric }}\n{{ output_instructions }}\n{{ response }}",
    paste0(simple$source, "\n{{ response }}"),
    paste0(simple$source, "\n{{ rubric }}"),
    sub("output_instructions", "output_format", simple$source, fixed = TRUE)
  )) {
    expect_rejected(stage(generative, prompt_template(invalid)))
  }
  expect_rejected(stage(generative, prompt_template(advanced$source)))
  expect_rejected(stage(generative, edit_prompt_template(advanced, function(x) {
    paste0(x, "\n{% include 'absent.txt' %}")
  })))
  cat("Generative drafts: exact installed simple/advanced previews, protected blocks and sandbox rejection.\n")

  question <- prompt_template("{{ trait }}\n{{ exemplars }}\n{{ output_instructions }}",
                              kind = "decisions")
  advanced_question <- prompt_template(
    paste("{% for entry in traits %}{{ entry['block'] }}{% endfor %}",
          "{% for entry in exemplar_items %}{{ entry['block'] }}{% endfor %}",
          "{{ output_instructions }}", sep = "\n"),
    kind = "decisions", mode = "advanced"
  )
  for (draft in list(question, advanced_question)) {
    rendered <- preview(stage(decisions, draft))
    first <- rendered$questions[[1L]]$instructions
    second <- rendered$questions[[2L]]$instructions
    stopifnot(identical(rendered$shared_input, essay),
              grepl(anchor, first, fixed = TRUE), !grepl(anchor, second, fixed = TRUE),
              grepl(instructions, first, fixed = TRUE), grepl(instructions, second, fixed = TRUE),
              !grepl(essay, first, fixed = TRUE), !grepl(essay, second, fixed = TRUE))
  }
  invalid_questions <- list(
    prompt_template(paste0(question$source, "\n{{ response }}"), "decisions"),
    prompt_template(advanced_question$source, "decisions"),
    edit_prompt_template(advanced_question, function(x) paste0(x, "\n{% include 'absent.txt' %}"))
  )
  for (draft in invalid_questions) {
    rejected <- expect_rejected(stage(decisions, draft), status = 1L)
    stopifnot(identical(rejected$category, "internal"))
  }
  cat("Decisions drafts: separate shared input, per-trait exemplars and literal output override.\n")
}

run_installed_check <- function(console, probe = NULL, check = check_scoring_config) {
  if (is.null(probe)) {
    check(rubricllm_backend(console))
    return(invisible(NULL))
  }

  # Scope the added startup settings to this R test process. Keep the package's
  # normal child environment and launcher, including its executable validation.
  original_env <- getFromNamespace("backend_process_env", "rubricLLM")
  home <- Sys.getenv("HOME")
  launches <- 0L
  receipts <- file.path(probe, "launches")
  before <- if (file.exists(receipts)) length(readLines(receipts, warn = FALSE)) else 0L
  assignInNamespace("backend_process_env", function() {
    launches <<- launches + 1L
    c(original_env(), HOME = home, PYTHONPATH = probe, PYTHONSAFEPATH = "1",
      PYTHONPYCACHEPREFIX = file.path(probe, "cache"))
  }, "rubricLLM")
  on.exit(assignInNamespace("backend_process_env", original_env, "rubricLLM"))

  check(rubricllm_backend(console))
  verified <- if (file.exists(receipts)) readLines(receipts, warn = FALSE) else character()
  if (launches == 0L ||
      !identical(verified[seq_along(verified) > before], rep("verified", launches))) {
    stop("The isolated HOME and verified console must be confirmed for every R launch.", call. = FALSE)
  }
  cat(sprintf("Verified the isolated HOME and installed console for all %d R launches.\n", launches))
}

if (length(args) == 4L) {
  source(args[[3L]], local = TRUE)
  check <- switch(basename(args[[3L]]),
    "check-live-scoring.R" = function(backend) {
      if (args[[4L]] == "reopen") reopen_live_scoring(backend, args[[2L]])
      else check_live_scoring(backend, args[[2L]])
    },
    "check-credentials.R" = function(backend) check_credentials(backend, args[[4L]], args[[2L]]),
    "check-batch-scoring.R" = function(backend) check_batch_scoring(backend, args[[4L]]),
    stop("Unknown installed backend check.", call. = FALSE)
  )
  run_installed_check(args[[1L]], args[[2L]], check)
} else {
  run_installed_check(args[[1L]], if (length(args) == 2L) args[[2L]])
}
