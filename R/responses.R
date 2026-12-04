#' Prepare written responses
#'
#' Construct an offline response data frame from existing columns. Row order
#' and additional columns are retained. Additional columns are local metadata.
#'
#' @param data A data frame with distinct, nonempty column names.
#' @param id,text Names of the columns containing character IDs and response text.
#' @return A `rubric_responses` data frame with canonical `ID` and `text` columns
#'   followed by any additional columns. `print()` and `summary()` show counts.
#' @details IDs must be unique and nonempty, with no surrounding whitespace or
#'   ASCII control characters. Leading zeros are retained. Text must be
#'   nonmissing and is stored in UTF-8 with whitespace and line endings intact.
#'   The object can represent empty strings. The JudgmentLLM input reader
#'   requires its explicit empty-text option to take those records.
#' @export
#' @examples
#' responses <- rubric_responses(
#'   data.frame(student = c("007", "7"), answer = c("  First\n", "Second")),
#'   id = "student", text = "answer"
#' )
#' summary(responses)
rubric_responses <- function(data, id = "ID", text = "text") {
  id <- assessment_text(id, "id", 1L)
  text <- assessment_text(text, "text", 1L)
  if (!is.data.frame(data) || anyNA(names(data)) || any(!nzchar(names(data))) ||
      anyDuplicated(names(data))) {
    stop("`data` must be a data frame with distinct, nonempty column names.",
         call. = FALSE)
  }
  if (id == text || !all(c(id, text) %in% names(data))) {
    stop("`id` and `text` must select two distinct columns in `data`.", call. = FALSE)
  }
  extra <- setdiff(names(data), c(id, text))
  if (any(c("ID", "text") %in% extra)) {
    stop("Additional columns must not collide with the canonical `ID` or `text` columns.",
         call. = FALSE)
  }

  out <- as.data.frame(data)[c(id, text, extra)]
  names(out)[1:2] <- c("ID", "text")
  out$ID <- assessment_text(out$ID, "ID", kind = "id")
  assessment_unique(out$ID, "ID")
  out$text <- assessment_text(out$text, "text")
  class(out) <- c("rubric_responses", "data.frame")
  out
}

#' @rdname rubric_responses
#' @param x,object A `rubric_responses` object.
#' @param ... Additional arguments (unused).
#' @export
summary.rubric_responses <- function(object, ...) {
  c(responses = nrow(object), empty_text = sum(object$text == ""),
    metadata_columns = ncol(object) - 2L)
}

#' @rdname rubric_responses
#' @export
print.rubric_responses <- function(x, ...) {
  cat("<rubric_responses>\n")
  print(summary(x))
  invisible(x)
}
