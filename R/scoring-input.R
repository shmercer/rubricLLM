scoring_input <- function(input, route, mode) {
  if (is.character(input)) return(scoring_value(input, "path", "input"))
  if (inherits(input, "rubric_responses")) {
    mode <- mode %||% "live"
    supported <- if (identical(mode, "batch_native")) batch_route(route) else
      mode %in% live_modes && (original_scoring_route(route) || grouped_decisions_route(route))
    if (!supported) scoring_invalid("input", "requires a supported route for rubric_responses")
    responses <- rubric_responses(input)
    if (!nrow(responses)) scoring_invalid("input", "must contain at least one response")
    if (any(responses$text == "")) {
      assessment_invalid("text", "must be nonempty or supplied via a file with allow_empty_text = TRUE",
                         responses$text == "")
    }
    return(responses[c("ID", "text")])
  }
  if (is.data.frame(input)) scoring_invalid("input", "must be mapped with rubric_responses()")
  scoring_fields(input, "input", list(path = "path", format = c("?", "csv", "jsonl"),
                                      allow_empty_text = "bool"), required = "path")
}

# The destination is inside a directory created exclusively for this operation.
stage_scoring_input <- function(wire, directory, run = NULL, progress = NULL, deadline = NULL) {
  scoring_remaining_time(deadline, run)
  responses <- wire$input
  if (!inherits(responses, "rubric_responses")) return(wire)

  path <- file.path(directory, "responses.jsonl")
  write_live_file(path, run, function(staged) {
    output <- file(staged, open = "wt")
    on.exit(close(output))
    total <- nrow(responses)
    for (start in seq.int(1L, total, by = 1024L)) {
      scoring_remaining_time(deadline, run)
      end <- min(total, start + 1023L)
      lines <- vapply(seq.int(start, end), function(i) {
        jsonlite::toJSON(list(item_id = responses$ID[[i]], text = responses$text[[i]]),
                         auto_unbox = TRUE)
      }, character(1))
      writeLines(enc2utf8(lines), output, useBytes = TRUE)
      if (!is.null(progress)) progress("Staging response rows", end, total)
    }
  })
  wire$input <- list(path = path, format = "jsonl")
  wire
}
