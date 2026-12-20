# Run with the installed package and hash-verified console under socket isolation.
library(rubricLLM)

check_prepared_preview <- function(console, require_prompt_text = FALSE, discover = FALSE) {
  directory <- tempfile("prepared-preview-")
  dir.create(directory)
  before <- setwd(directory)
  on.exit({
    setwd(before)
    unlink(directory, recursive = TRUE)
  })

  essay <- "  Synthetic caf\u00e9.\nSecond line.  "
  anchor <- "Synthetic exemplar selected only for the first trait."
  output <- "  Use these levels. Keep {{ literal }}.\n "
  source <- function(text) {
    writeLines(jsonlite::toJSON(list(item_id = "007", text = text), auto_unbox = TRUE),
               "items.jsonl", useBytes = TRUE)
  }
  source(essay)
  rubric <- rubric_spec("001", "Fixture", lapply(c("01", "02", "03"), function(id) {
    rubric_trait(id, paste("Trait", id), paste("Protected trait", id),
      list(rubric_level("00", "Basic evidence.", 1), rubric_level("01", "Strong evidence.", 7)))
  }))
  write_rubric(rubric, "rubric.json")
  template <- c("Fixture question", "{{ trait }}", "{{ exemplars }}", "{{ output_instructions }}")
  writeLines(template, "question.txt")
  sources <- tools::md5sum(c("items.jsonl", "rubric.json", "question.txt"))

  spec_for <- function(provider, endpoint, model, mode) {
    scoring_spec(provider, endpoint, model, "items.jsonl", "rubric.json", 4L,
      prompt = prompt_spec(file = "question.txt", output_instructions = output,
        exemplar_ids_by_trait = list("01" = "008", "02" = character(), "03" = character())),
      exemplars = list(rubric_exemplar("008", anchor,
        scores = c("01" = "01", "02" = "00", "03" = "00"))),
      capture = "full", output_path = "unused-output",
      execution = execution_spec(mode = mode, cache_policy = "off",
        request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  }
  prepared <- function(spec, trait = NULL, item = "007") {
    preview_scoring(spec, item, trait, backend = if (!discover) console, prepared = TRUE)$data
  }
  direct <- function(spec) {
    config <- file.path(directory, "direct.json")
    writeLines(scoring_json(spec), config, useBytes = TRUE)
    on.exit(unlink(config))
    result <- rubricLLM:::run_backend_process(
      console, c("templates", "preview", "--config", config, "--item-id", "007", "--prepared", "--json"),
      env = c(rubricLLM:::backend_process_env(), PYTHONUTF8 = "1", PYTHONDONTWRITEBYTECODE = "1")
    )
    stopifnot(result$status == 0L)
    jsonlite::parse_json(result$stdout)$data
  }
  verify_bytes <- function(text, commitment) {
    bytes <- charToRaw(enc2utf8(text))
    stopifnot(identical(commitment$sha256, digest::digest(bytes, algo = "sha256", serialize = FALSE)),
              length(bytes) == commitment$byte_length)
  }
  routes <- list(
    c("openai", "decisions", "gpt-6-luna", "live"),
    c("typesafe", "systemone", "jev-1.14.0", "live"),
    c("gemini", "decisions", "gemini-decision-1", "bulk_live")
  )
  for (route in routes) {
    spec <- do.call(spec_for, as.list(route))
    original <- scoring_json(spec)
    result <- prepared(spec, item = c(selected = "007"))
    stopifnot(identical(result$availability, "exact"), identical(result$mode, route[[4L]]),
              length(result$requests) == 2L, identical(scoring_json(spec), original))
    wire <- result
    wire$requests <- lapply(wire$requests, function(request) {
      stopifnot(identical(request$body, jsonlite::parse_json(request$payload_text)))
      request$body <- NULL
      request
    })
    stopifnot(identical(wire, direct(spec)))
    first <- result$requests[[1L]]
    last <- result$requests[[2L]]
    stopifnot(identical(prepared(spec, "02")$requests, list(first)),
              identical(prepared(spec, "03")$requests, list(last)),
              identical(vapply(first$tasks, `[[`, "", "trait_id"), c("01", "02")),
              identical(last$tasks[[1L]]$trait_id, "03"),
              identical(first$exemplar_ids, list("008")), identical(last$exemplar_ids, list()))
    for (request in result$requests) {
      rendered <- preview_scoring(spec, "007", request$tasks[[1L]]$trait_id, console)$data
      verify_bytes(rendered$text, request$prompt)
      verify_bytes(request$payload_text, request$payload)
      if (require_prompt_text || "prompt_text" %in% names(request)) {
        verify_bytes(request[["prompt_text"]], request$prompt)
        stopifnot(identical(request[["prompt_text"]], rendered$text),
                  !identical(request[["prompt_text"]], request$payload_text))
      }
      stopifnot(identical(rendered$shared_input, essay))
      openai <- route[[1L]] == "openai"
      input <- if (route[[1L]] == "typesafe") request$body$state else request$body$input
      stopifnot(identical(input, essay), identical(request$body$model, route[[3L]]))
      for (i in seq_along(request$tasks)) {
        question <- request$decisions$questions[[i]]
        native <- if (openai) request$body$questions[[i]] else request$body$questions[[question$key]]
        instructions <- native$instructions
        stopifnot(identical(instructions, rendered$questions[[i]]$instructions),
                  grepl(paste("Protected trait", question$trait_id), instructions, fixed = TRUE),
                  grepl("Strong evidence.", instructions, fixed = TRUE),
                  grepl(output, instructions, fixed = TRUE),
                  identical(grepl(anchor, instructions, fixed = TRUE), question$trait_id == "01"),
                  identical(vapply(question$scale_mapping, `[[`, "", "label"), c("00", "01")),
                  identical(vapply(question$scale_mapping, `[[`, 0, "numeric_value"), c(1, 7)))
        if (route[[1L]] == "gemini") {
          stopifnot(identical(native$criteria, list("00: Basic evidence.", "01: Strong evidence.")))
        }
      }
      if (openai) stopifnot(identical(request$body$prompt_cache_options$mode, "explicit"))
    }
    plan <- plan_scoring(spec, console)$data
    stopifnot(plan$logical_tasks == 3L, plan$requests == 2L)
    if (require_prompt_text) {
      independent <- spec
      independent$execution$request_grouping <- list(mode = "single")
      single <- prepared(independent)
      stopifnot(identical(single$availability, "exact"), length(single$requests) == 3L,
                all(vapply(single$requests, function(request) length(request$tasks) == 1L, logical(1))))
      for (request in single$requests) {
        verify_bytes(request[["prompt_text"]], request$prompt)
        verify_bytes(request$payload_text, request$payload)
      }
    }
    cat(sprintf("Prepared %s/%s %s: native bodies and commitments match the installed console.\n",
                route[[1L]], route[[2L]], route[[4L]]))
  }
  stopifnot(identical(sources, tools::md5sum(names(sources))), !file.exists("unused-output"))

  expect_failure <- function(expression, category, markers) {
    error <- tryCatch(force(expression), error = identity)
    stopifnot(inherits(error, "rubricllm_backend_command_error"),
              identical(error$category, category))
    evidence <- paste(capture.output(str(error)), collapse = "\n")
    stopifnot(!any(vapply(markers, grepl, logical(1), x = evidence, fixed = TRUE)))
  }
  expect_failure(prepared(spec, item = "missing-private-selector"), "not_found",
                 c("missing-private-selector", essay, anchor, directory))
  minimal <- spec
  minimal$capture <- "minimal"
  denied <- prepared(minimal)
  stopifnot(identical(denied$availability, "minimal_capture"), length(denied$requests) == 0L)
  marker <- "`/synthetic/private/fixture.txt`"
  source(marker)
  denied <- prepared(spec)
  stopifnot(identical(denied$availability, "withheld"), length(denied$requests) == 0L,
            !grepl(marker, jsonlite::toJSON(denied), fixed = TRUE))
  source(essay)
  writeLines(c("Synthetic invalid question", "{{ trait }}", "{{ exemplars }}"), "question.txt")
  error <- tryCatch(prepared(spec), error = identity)
  stopifnot(inherits(error, "rubricllm_backend_command_error"),
            !grepl("Synthetic invalid question", conditionMessage(error), fixed = TRUE))
  stopifnot(!file.exists("unused-output"),
            !length(Sys.glob(file.path(tempdir(), "judgmentllm-prepared-preview-*"))))
  cat("Prepared preview: redacted failures, minimal capture, withholding, and protected template enforcement.\n")
}

args <- commandArgs(trailingOnly = TRUE)
check_prepared_preview(args[[1L]], require_prompt_text = "--require-prompt-text" %in% args[-1L],
                       discover = "--discover" %in% args[-1L])
