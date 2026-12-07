# Run with the installed package and prepared-preview wheel under socket isolation.
library(rubricLLM)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
source(file.path(dirname(script), "study-input-fixture.R"))

check_decisions_study_partition <- function(request, traits, provider, essay) {
  questions <- request$decisions$questions
  body <- request$body
  shared_field <- if (provider == "typesafe") "state" else "input"
  fields <- c("model", shared_field, "questions",
              if (provider == "openai") "prompt_cache_options")
  stopifnot(setequal(names(body), fields), identical(body[[shared_field]], essay$text),
            identical(vapply(questions, `[[`, "", "trait_id"), traits))
  if (provider == "openai") {
    stopifnot(identical(body$prompt_cache_options, list(mode = "explicit")))
  }
  # The prepared-preview reader already checks native key order and body hashes.
  Map(function(question, native) list(key = question$key, scale = question$scale_mapping,
                                     native = native), questions, unname(body$questions))
}

check_decisions_study_inputs <- function(console, study) {
  fixture <- read_study_rubric(study)
  levels <- as_rubric_table(fixture$rubric)
  responses <- file.path(fixture$sources, "responses_demo.csv")
  essay <- read.csv(responses, encoding = "UTF-8", colClasses = "character")
  stopifnot(identical(essay$item_id, "essay_demo_001"))
  original <- paste(readLines(file.path(fixture$sources, "prompts", "one_trait_score_only.txt"),
                             encoding = "UTF-8"), collapse = "\n")
  rubric_slot <- "{{ rubric }}"
  sections <- strsplit(original, rubric_slot, fixed = TRUE)[[1L]]
  stopifnot(length(sections) == 2L)
  context <- sections[[1L]]
  template <- tempfile("study-question-", fileext = ".txt")
  on.exit(unlink(template))
  # Match the #156 adaptation: the native request carries the essay separately
  # and the Score primitive supplies the output format.
  writeBin(study_text_bytes(paste0(context, rubric_slot, "\n\n{{ output_instructions }}")), template)
  output_instructions <- paste0(
    "Score the shared essay on this trait using the rubric\u2019s ordered levels and their descriptions. ",
    "Base the assessment on evidence in the essay. Do not generate an explanation."
  )
  output <- tempfile("unused-study-output-")

  routes <- list(
    c("openai", "decisions", "gpt-6-luna"),
    c("gemini", "decisions", "gemini-decision-1"),
    c("typesafe", "systemone", "jev-1.14.0")
  )
  partitions <- list(independent = as.list(fixture$traits), grouped = list(fixture$traits))
  reference_instructions <- NULL
  for (route in routes) {
    provider <- route[[1L]]
    reference <- NULL
    for (mode in c("live", "bulk_live")) {
      for (form in names(partitions)) {
        cell <- paste(paste(route, collapse = "/"), mode, form)
        expected <- partitions[[form]]
        execution <- list(mode = mode, concurrency = 1L, cache_policy = "off")
        if (form == "grouped") {
          execution$request_grouping <- list(mode = "auto", max_questions_per_request = 12L)
        }
        spec <- scoring_spec(provider, route[[2L]], route[[3L]], responses, fixture$rubric,
          schema_version = 4L, prompt = prompt_spec(file = template),
          execution = do.call(execution_spec, execution), capture = "full", output_path = output)
        plan <- plan_scoring(spec, console)$data
        preview <- preview_scoring(spec, essay$item_id, backend = console, prepared = TRUE)$data
        requests <- preview$requests
        stopifnot(identical(preview$availability, "exact"), identical(preview$mode, mode),
                  identical(preview$model, route[[3L]]), identical(plan$logical_tasks, 12L),
                  identical(plan$requests, length(expected)), length(requests) == length(expected))
        members <- do.call(c, Map(check_decisions_study_partition, requests, expected,
                                  MoreArgs = list(provider = provider, essay = essay)))
        stopifnot(!anyDuplicated(vapply(members, `[[`, "", "key")))
        for (i in seq_along(members)) {
          member <- members[[i]]
          trait <- fixture$traits[[i]]
          native <- member$native
          instructions <- native$instructions
          descriptors <- levels$descriptor[levels$trait_id == trait]
          stopifnot(identical(vapply(member$scale, `[[`, "", "label"), fixture$labels),
                    identical(vapply(member$scale, `[[`, 0, "numeric_value"), fixture$codes),
                    startsWith(instructions, context),
                    grepl(paste0("Trait ID: `", trait, "`"), instructions, fixed = TRUE),
                    all(vapply(descriptors, grepl, logical(1), x = instructions, fixed = TRUE)),
                    endsWith(instructions, output_instructions),
                    !grepl(essay$text, instructions, fixed = TRUE))
          native_levels <- if (provider == "openai") native$levels else native$criteria
          expected_levels <- if (provider == "gemini") {
            as.list(paste0(fixture$labels, ": ", descriptors))
          } else {
            Map(function(label, description) list(label = label, description = description),
                fixture$labels, descriptors, USE.NAMES = FALSE)
          }
          stopifnot(identical(native_levels, expected_levels))
        }
        if (is.null(reference)) reference <- members
        if (!identical(members, reference)) {
          stop(cell, " changed the original questions, keys or score levels.", call. = FALSE)
        }
        stopifnot(!file.exists(output))
        cat(sprintf("#17 %s: 12 original questions, %d local prepared request(s).\n",
                    cell, length(requests)))
      }
    }
    instructions <- vapply(reference, function(member) member$native$instructions, "")
    if (is.null(reference_instructions)) reference_instructions <- instructions
    stopifnot(identical(instructions, reference_instructions))
  }
}

args <- commandArgs(trailingOnly = TRUE)
check_decisions_study_inputs(args[[1L]], args[[2L]])
