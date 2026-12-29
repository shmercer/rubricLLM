#' Read JudgmentLLM rubric results offline
#'
#' @param path Path to a local normalized rubric JSONL, canonical CSV, or
#'   R-compatible rubric CSV export.
#' @param export Optional path to the saved version 1 control JSON from
#'   `judgmentllm results export --json`. The imported file can be a local
#'   copy of the published artifact.
#' @param na_string Missing-value marker used to write the R-compatible CSV.
#'   Canonical CSV has its own fixed null encoding.
#' @param format File format, `"jsonl"` or `"csv"`. Defaults to the format in
#'   `export` if supplied, or the file extension. The CSV header identifies
#'   the canonical or R-compatible view.
#' @return A list with `results`, a data frame in export order, and `export`,
#'   the original parsed control envelope when supplied. `resolved_levels` is
#'   a list-column of ordered label/code data frames. `probabilities` is a
#'   list-column of ordered named numeric vectors, with `NULL` for unavailable
#'   distributions. Unavailable scalar fields are typed `NA` values.
#' @details Reads schema 1 rubric exports. Every logical attempt is retained,
#'   including unsuccessful outcomes and retries. Use `category_label` and
#'   `numeric_category_value` for the reported selection, the modal fields for
#'   the distribution mode, and `expected_value` for the mapped expectation.
#'   `provider_expected_index` carries the provider's zero-based expectation
#'   when available. `primary_score_kind` identifies the kind of primary score.
#'   Native distributions are checked against their recorded sum tolerance,
#'   mapped expectation and first modal level in rubric order. Imported scores
#'   and probabilities retain their published values.
#'
#'   Result rows retain nullable token fields as supplied. For physical
#'   Decisions usage, read the submission evidence with [read_rubric_audit()].
#'   When an envelope is supplied, its published file digest, row count,
#'   view and run ID must match. Check `export$data$incomplete_source` for the
#'   backend's completeness flag. Without the envelope, completeness is unknown.
#'
#'   Audit paths in the export are retained as text. Import needs only R and
#'   the local files provided by the caller.
#' @seealso [as_score_table()] for explicit attempt selection and analysis views.
#' @param progress Logical scalar or `NULL` for interactive progress.
#' @export
#' @examples
#' path <- system.file("extdata", "rubric-results-r.csv", package = "rubricLLM")
#' result <- read_rubric_results(path)$results
#' result[c("item_id", "trait_id", "attempt_id", "primary_score", "primary_score_kind")]
#' result$probabilities[[2L]]
read_rubric_results <- function(path, export = NULL, na_string = "NA",
                                format = NULL, progress = NULL) {
  report_progress <- scoring_work_progress(progress, "Scoring results")
  path <- result_file(path)
  envelope <- NULL
  if (!is.null(export)) {
    envelope <- result_json(rubric_read_text(result_file(export), "Export"),
                            "Export envelope")
    check_result_export(envelope, path)
    if (!is.null(format) && !identical(format, envelope$data$format)) {
      stop("`format` differs from the export envelope.", call. = FALSE)
    }
    format <- envelope$data$format
  }
  if (is.null(format)) {
    format <- tolower(tools::file_ext(path))
  }
  format <- assessment_text(format, "format", 1L)
  if (!format %in% c("jsonl", "csv")) {
    stop("Use `format = 'jsonl'` or `format = 'csv'` for this file.", call. = FALSE)
  }

  if (!is.null(report_progress)) report_progress("Reading local normalized results")
  contents <- rubric_read_text(path, "Result")
  if (format == "jsonl") {
    records <- result_jsonl(contents, on_rows = if (!is.null(report_progress)) function(done, total) {
      report_progress("Parsing canonical result records", done, total)
    })
    view <- "canonical"
  } else {
    data <- rubric_delimited_read(contents, ",", "result CSV")
    view <- if ("response_id" %in% names(data)) "r" else "canonical"
    records <- result_csv_records(data, view, na_string)
  }
  if (!is.null(report_progress)) report_progress("Assembling the result table")
  results <- rubric_result_frame(records)

  if (!is.null(envelope) &&
      (view != envelope$data$view || nrow(results) != envelope$data$row_count ||
       any(results$run_id != envelope$run_id))) {
    stop("Result view, row count or run ID differs from the export envelope.",
         call. = FALSE)
  }
  if (!is.null(report_progress)) report_progress("Result table ready")
  list(results = results, export = envelope)
}

result_file <- function(path) {
  path <- assessment_text(path, "path", 1L)
  path <- windows_retained_path(path)
  if (!nzchar(path) || !file.exists(path) || dir.exists(path)) {
    stop("Supply a path to an existing local export file.", call. = FALSE)
  }
  path
}

result_json <- function(text, where) {
  tryCatch(jsonlite::parse_json(text), error = function(e) {
    stop(where, " contains invalid JSON.", call. = FALSE)
  })
}

result_jsonl <- function(text, project = identity, offset = 0L, on_rows = NULL) {
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  parse <- function(i) {
    project(result_json(lines[[i]], paste("JSONL line", offset + i)))
  }
  total <- length(lines)
  if (is.null(on_rows) || !total) return(lapply(seq_along(lines), parse))
  records <- vector("list", total)
  for (start in seq.int(1L, total, by = 1024L)) {
    end <- min(total, start + 1023)
    page <- seq.int(start, end)
    records[page] <- lapply(page, parse)
    on_rows(end, total)
  }
  records
}

result_schema <- c(
  schema_version = "number", run_id = "id", task_id = "id", request_uid = "id",
  attempt_id = "id", status = "text", error_kind = "text", error_message = "text",
  provider = "text", endpoint = "text", model = "text", tier = "text", mode = "text",
  explanation = "text", confidence = "number", input_tokens = "number",
  output_tokens = "number", cache_read_tokens = "number", cache_write_tokens = "number",
  raw_response_path = "text", prompt_path = "text", manifest_sha256 = "text",
  probability_sum_tolerance = "number", task_kind = "text", item_id = "id",
  trait_id = "id", resolved_levels = "array", category_label = "text",
  numeric_category_value = "number", modal_category_label = "text",
  modal_numeric_category_value = "number", probabilities = "array",
  provider_expected_index = "number", expected_value = "number",
  primary_score = "number", primary_score_kind = "text"
)

# These union columns belong exclusively to pairwise results in canonical CSV.
result_csv_pairwise <- c(
  "pair_id", "pair_uid", "left_item_id", "right_item_id", "original_order",
  "presented_order", "source_pair_uid", "repetition_index", "is_reversal",
  "reversal_group", "winner_id", "tie", "allow_ties", "p_left", "p_right", "p_tie"
)

result_has_fields <- function(x, fields) {
  is.list(x) && !is.null(names(x)) && !anyDuplicated(names(x)) &&
    setequal(names(x), fields)
}

result_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

result_number <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x)
}

result_count <- function(x) {
  result_number(x) && x >= 0 && x == trunc(x)
}

result_csv_records <- function(data, view, na_string) {
  fields <- names(result_schema)
  nested <- fields[result_schema == "array"]
  if (view == "r") {
    na_string <- assessment_text(na_string, "na_string", 1L)
    if (!nzchar(na_string) || grepl("[\r\n]", na_string)) {
      stop("`na_string` must be a nonempty single-line string.", call. = FALSE)
    }
    header <- c("response_id", paste0(nested, "_json"), setdiff(fields, nested))
  } else {
    na_string <- "\\N"
    header <- c(fields, result_csv_pairwise)
  }
  if (anyDuplicated(names(data)) || !setequal(names(data), header)) {
    stop("CSV header does not match a schema 1 JudgmentLLM rubric export.",
         call. = FALSE)
  }
  data[] <- lapply(data, function(column) {
    column[column == na_string] <- NA_character_
    column
  })
  invalid_kind <- is.na(data$task_kind) | data$task_kind != "rubric"
  if (any(invalid_kind)) {
    assessment_invalid("task_kind", "must be rubric", invalid_kind)
  }
  if (view == "r") {
    if (anyNA(data$response_id) || anyNA(data$item_id) ||
        any(data$response_id != data$item_id)) {
      stop("CSV `response_id` must match `item_id`.", call. = FALSE)
    }
    names(data)[match(paste0(nested, "_json"), names(data))] <- nested
  } else if (any(!is.na(data[result_csv_pairwise]))) {
    stop("Canonical rubric rows must have null pairwise fields.", call. = FALSE)
  }
  data <- data[fields]

  lapply(seq_len(nrow(data)), function(i) {
    where <- paste("CSV record", i)
    cells <- as.list(data[i, , drop = FALSE])
    lapply(names(cells), function(field) {
      value <- cells[[field]]
      if (is.na(value)) {
        return(NULL)
      }
      type <- result_schema[[field]]
      if (type %in% c("number", "array")) {
        parsed <- result_json(value, paste(where, field))
        if (is.null(parsed)) {
          stop(where, " must use the CSV missing marker in ", field, ".", call. = FALSE)
        }
        return(parsed)
      }
      if (view == "canonical" && startsWith(value, "\\\\")) substring(value, 2L) else value
    }) |> stats::setNames(fields)
  })
}

rubric_result_frame <- function(records) {
  rows <- lapply(seq_along(records), function(i) rubric_result_row(records[[i]], i))
  scalar <- result_schema[result_schema != "array"]
  columns <- lapply(names(scalar), function(field) {
    missing <- if (scalar[[field]] == "number") NA_real_ else NA_character_
    vapply(rows, function(row) if (is.null(row[[field]])) missing else row[[field]], missing)
  })
  data <- as.data.frame(stats::setNames(columns, names(scalar)))
  data$resolved_levels <- I(lapply(rows, `[[`, "resolved_levels"))
  data$probabilities <- I(lapply(rows, `[[`, "probabilities"))
  key <- data[c("run_id", "task_id", "attempt_id")]
  if (anyDuplicated(key)) {
    stop("Duplicate rubric result for the same run, task and attempt.", call. = FALSE)
  }
  data[names(result_schema)]
}

rubric_result_row <- function(row, i) {
  fail <- function(message) {
    stop(sprintf("Result row %d: %s.", i, message), call. = FALSE)
  }
  if (!result_has_fields(row, names(result_schema))) {
    fail("fields do not match the schema 1 normalized rubric result")
  }
  if (!identical(row$schema_version, 1L)) {
    fail("unsupported normalized result schema_version")
  }
  if (!identical(row$task_kind, "rubric")) {
    fail("task_kind must be rubric")
  }
  if (!result_string(row$status) ||
      !row$status %in% c("complete", "invalid", "refused", "errored", "cancelled")) {
    fail("unsupported or missing status")
  }

  for (field in names(result_schema)) {
    value <- row[[field]]
    switch(result_schema[[field]],
      id = assessment_text(value, field, 1L, "id"),
      text = if (!is.null(value) && !result_string(value)) fail(paste("invalid", field)),
      number = if (!is.null(value) && !result_number(value)) fail(paste("invalid", field))
    )
  }
  counts <- row[c("input_tokens", "output_tokens", "cache_read_tokens", "cache_write_tokens")]
  if (any(!vapply(counts, function(x) is.null(x) || result_count(x), logical(1)))) {
    fail("usage counts must be nonnegative integers or null")
  }
  if (!is.null(row$mode) && !row$mode %in% c("live", "bulk_live", "batch_native")) {
    fail("unrecognized mode")
  }
  if (!is.null(row$confidence) && (row$confidence < 0 || row$confidence > 1)) {
    fail("confidence must be between zero and one")
  }

  mapping <- result_ordered_values(row$resolved_levels, "label", "numeric_value", fail)
  if (length(mapping) < 2L || anyDuplicated(names(mapping)) || any(diff(mapping) <= 0)) {
    fail("resolved_levels must have unique labels and increasing codes")
  }
  modal <- row$modal_category_label
  for (pair in list(c("category_label", "numeric_category_value"),
                    c("modal_category_label", "modal_numeric_category_value"))) {
    label <- row[[pair[[1L]]]]
    code <- row[[pair[[2L]]]]
    if (is.null(label) != is.null(code) ||
        (!is.null(label) && (!label %in% names(mapping) || mapping[[label]] != code))) {
      fail(paste(pair[[1L]], "and its code must agree with resolved_levels"))
    }
  }
  tolerance <- row$probability_sum_tolerance
  if (!is.null(tolerance) && (tolerance < 0 || tolerance >= 1)) {
    fail("probability_sum_tolerance must be in [0, 1)")
  }
  index <- row$provider_expected_index
  if (!is.null(index) && (index < 0 || index > length(mapping) - 1L)) {
    fail("provider_expected_index is outside the category index range")
  }

  has_probabilities <- !is.null(row$probabilities)
  if (has_probabilities) {
    p <- result_ordered_values(row$probabilities, "level_label", "probability", fail)
    if (!identical(names(p), names(mapping)) || any(p < 0 | p > 1)) {
      fail("probabilities must contain every level in rubric order with values in [0, 1]")
    }
    if (is.null(tolerance) || abs(result_precise_sum(p) - 1) > tolerance) {
      fail("probabilities require a valid sum within probability_sum_tolerance")
    }
    expected <- result_precise_sum(p * mapping)
    if (!is.finite(expected) || is.null(row$expected_value) || row$expected_value != expected) {
      fail("expected_value must match the mapped probability expectation")
    }
    if (!identical(modal, names(mapping)[which.max(p)])) {
      fail("modal_category_label must match the first maximum in rubric order")
    }
    row$probabilities <- p
  } else if (!is.null(modal) || !is.null(row$expected_value)) {
    fail("modal and expected values require probabilities")
  }
  if (row$status == "complete") {
    kind <- if (has_probabilities) "expected" else "category_code"
    score <- if (has_probabilities) row$expected_value else row$numeric_category_value
    if (is.null(score) || is.null(row$primary_score) ||
        row$primary_score != score || !identical(row$primary_score_kind, kind)) {
      fail("primary score and kind disagree with the reported result")
    }
  } else if (!is.null(row$primary_score) || !is.null(row$primary_score_kind)) {
    fail("an unsuccessful attempt cannot have a primary score or kind")
  }
  row$resolved_levels <- data.frame(label = names(mapping), numeric_value = unname(mapping))
  row
}

# The backend compares against math.fsum of binary64 values. Keep rounding
# residuals during summation so validation agrees even on platforms where
# sum() has no extended precision, or when mapped terms nearly cancel.
result_precise_sum <- function(values) {
  partials <- numeric(length(values))
  size <- 0L
  for (value in values) {
    remaining <- 0L
    for (i in seq_len(size)) {
      term <- partials[[i]]
      if (abs(term) > abs(value)) {
        smaller <- value
        value <- term
        term <- smaller
      }
      total <- value + term
      if (!is.finite(total)) {
        return(total)
      }
      residual <- term - (total - value)
      if (residual != 0) {
        remaining <- remaining + 1L
        partials[[remaining]] <- residual
      }
      value <- total
    }
    size <- remaining + as.integer(value != 0)
    if (value != 0) {
      partials[[size]] <- value
    }
  }
  total <- 0
  while (size > 0L) {
    term <- partials[[size]]
    size <- size - 1L
    previous <- total
    total <- previous + term
    if (!is.finite(total)) {
      return(total)
    }
    residual <- term - (total - previous)
    if (residual != 0) {
      # A smaller partial on the same side breaks a halfway rounding tie.
      if (size > 0L && sign(residual) == sign(partials[[size]])) {
        adjusted <- total + 2 * residual
        if (adjusted - total == 2 * residual) {
          total <- adjusted
        }
      }
      break
    }
  }
  total
}

result_ordered_values <- function(x, label, value, fail) {
  if (!is.list(x) || !is.null(names(x)) || !length(x)) {
    fail(paste("expected an ordered array of", label, "and", value))
  }
  labels <- character(length(x))
  values <- numeric(length(x))
  for (i in seq_along(x)) {
    entry <- x[[i]]
    if (!result_has_fields(entry, c(label, value)) || !result_string(entry[[label]]) ||
        !result_number(entry[[value]])) {
      fail(paste("invalid", label, "or", value, "entry"))
    }
    labels[[i]] <- assessment_text(entry[[label]], label, 1L, "label")
    values[[i]] <- entry[[value]]
  }
  stats::setNames(values, labels)
}
