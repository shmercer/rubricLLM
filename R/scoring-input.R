scoring_input <- function(input, route, mode) {
  if (is.character(input)) return(scoring_value(input, "path", "input"))
  if (inherits(input, "rubric_responses")) {
    if (!identical(mode, "batch_native") || !batch_route(route)) {
      scoring_invalid("input", "accepts rubric_responses only on supported native Batch routes")
    }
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
stage_scoring_input <- function(wire, directory, run = NULL) {
  responses <- wire$input
  if (!inherits(responses, "rubric_responses")) return(wire)

  path <- file.path(directory, "responses.jsonl")
  lines <- vapply(seq_len(nrow(responses)), function(i) {
    jsonlite::toJSON(list(item_id = responses$ID[[i]], text = responses$text[[i]]),
                     auto_unbox = TRUE)
  }, character(1))
  write_live_document(lines, path, run)
  wire$input <- list(path = path, format = "jsonl")
  wire
}
