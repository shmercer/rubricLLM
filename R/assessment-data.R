assessment_whitespace <- "[\\x{0009}-\\x{000D}\\x{001C}-\\x{0020}\\x{0085}\\p{Z}]"

assessment_text <- function(x, field, size = NULL, kind = "text") {
  if (!is.vector(x, "character") || (!is.null(size) && length(x) != size)) {
    expected <- if (is.null(size)) "a character vector" else "one character string"
    stop(sprintf("`%s` must be %s.", field, expected), call. = FALSE)
  }

  invalid <- is.na(x) | Encoding(x) == "bytes" | !validEnc(x)
  if (any(invalid)) {
    assessment_invalid(field, "must contain valid, nonmissing text", invalid)
  }
  x <- enc2utf8(x)
  if (kind == "id") {
    pattern <- paste0("\\A", assessment_whitespace, "|", assessment_whitespace,
                      "\\z|[\\x{0000}-\\x{001F}\\x{007F}]|\\A\\z")
    invalid <- grepl(pattern, x, perl = TRUE)
    if (any(invalid)) {
      assessment_invalid(field,
                         "must contain nonempty IDs without surrounding whitespace or ASCII controls",
                         invalid)
    }
  }
  if (kind == "label") {
    invalid <- grepl(paste0("\\A", assessment_whitespace, "*\\z"), x, perl = TRUE)
    if (any(invalid)) {
      assessment_invalid(field, "must contain nonblank category labels", invalid)
    }
  }
  x
}

assessment_invalid <- function(field, message, invalid) {
  rows <- which(invalid)
  suffix <- if (length(rows) > 5L) ", ..." else ""
  stop(sprintf("`%s` %s (position%s %s%s).", field, message,
               if (length(rows) == 1L) "" else "s",
               paste(rows[seq_len(min(length(rows), 5L))], collapse = ", "),
               suffix), call. = FALSE)
}

assessment_unique <- function(x, field) {
  invalid <- duplicated(x)
  if (any(invalid)) {
    assessment_invalid(field, "must be unique", invalid)
  }
}

assessment_objects <- function(x, class, field, minimum = 0L) {
  if (!is.vector(x, "list") || length(x) < minimum ||
      !all(vapply(x, inherits, logical(1), what = class))) {
    stop(sprintf("`%s` must be a list of %s objects with at least %d entries.",
                 field, class, minimum), call. = FALSE)
  }
}
