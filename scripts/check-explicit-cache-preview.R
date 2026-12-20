# Run with installed rubricLLM and the common console under socket isolation.
library(rubricLLM)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
console <- args[[1L]]

check_cache_previews <- function(console) {
  directory <- tempfile("rubricllm-cache-preview-")
  stopifnot(dir.create(directory))
  on.exit(unlink(directory, recursive = TRUE))
  template <- file.path(directory, "prompt.txt")
  edit_template <- function(heading) {
    writeLines(c(heading, "{{ rubric }}", "{{ output_instructions }}", "{{ response }}"),
               template, useBytes = TRUE)
  }
  edit_template("Assess this garden proposal.")
  responses <- rubric_responses(data.frame(
    ID = c("001", "002"), text = c("Plant herbs by the gate. \u96ea", "Build a path to the entrance.")
  ))
  rubric <- rubric_spec("garden", "Garden proposal", list(
    rubric_trait("01", "Clarity", "Is the proposal clear?", c(low = 0, high = 5)),
    rubric_trait("02", "Reason", "Does the proposal give a reason?", c(low = 0, high = 5))
  ))
  routes <- list(
    c("openai", "responses", "gpt-6-luna", "openai.responses.text.format"),
    c("openai", "responses", "gpt-6.1-terra", "openai.responses.text.format"),
    c("anthropic", "messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
    c("anthropic", "messages", "claude-sonnet-5-5", "anthropic.messages.output_config.format")
  )
  make_spec <- function(route, cache = "explicit", ttl = NULL) {
    scoring_spec(route[[1L]], route[[2L]], route[[3L]], responses, rubric,
      capture = "full", generation = generation_spec(max_output_tokens = 512L),
      execution = execution_spec(mode = "batch_native", grouping = "grouped", cache_policy = cache),
      prompt = prompt_spec(file = template, structured_output = "native", native_mechanism = route[[4L]],
                           cache_breakpoints = if (cache == "explicit") list(list(after = "assessment"),
                                                                          list(after = "output_instructions")),
                           anthropic_cache_ttl = ttl)
    )
  }
  read_preview <- function(spec, item = "001") {
    preview_scoring(spec, item_id = item, trait = "02", backend = console, prepared = TRUE)$data
  }
  for (route in routes) {
    expected_ttl <- switch(route[[3L]], "claude-haiku-5-5" = "5m", "claude-sonnet-5-5" = "1h", "30m")
    spec <- make_spec(route, ttl = if (expected_ttl == "1h") expected_ttl)
    view <- read_preview(spec)
    stopifnot(identical(view$availability, "exact"), length(view$requests) == 1L)
    first <- view$requests[[1L]]
    second <- read_preview(spec, "002")$requests[[1L]]
    stopifnot(identical(view$wire_format, sprintf("%s-native-batch-v1", route[[1L]])),
              identical(vapply(first$tasks, `[[`, "", "item_id"), c("001", "001")),
              identical(vapply(first$tasks, `[[`, "", "trait_id"), c("01", "02")),
              identical(first$cache$qualification, "offline_candidate"),
              identical(first$cache$effective_ttl, expected_ttl),
              identical(first$cache, second$cache),
              !identical(first$payload, second$payload),
              all(vapply(first$cache$prefixes, `[[`, 1L, "matching_requests") == 2L))
    spec$capture <- "minimal"
    minimal <- read_preview(spec)
    stopifnot(identical(minimal$availability, "minimal_capture"), !length(minimal$requests))
    cat("Exact cache preview and minimal withholding passed for", paste(route[1:3], collapse = "/"), "\n")
  }
  spec <- make_spec(routes[[1L]])
  original <- read_preview(spec)$requests[[1L]]
  edit_template("Assess this edited garden proposal.")
  edited <- read_preview(spec)$requests[[1L]]
  stopifnot(!identical(original$prompt, edited$prompt), !identical(original$payload, edited$payload),
            !identical(original$cache$prefixes[[1L]], edited$cache$prefixes[[1L]]),
            identical(list.files(directory), "prompt.txt"))
  off <- make_spec(routes[[1L]], cache = "off")
  stopifnot(is.null(read_preview(off)$requests[[1L]]$cache))
}

check_cache_previews(console)
