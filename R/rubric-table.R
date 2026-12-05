rubric_table_metadata <- c("rubric_id", "rubric_name", "rubric_description",
                           "trait_id", "trait_name", "trait_description", "trait_order")
rubric_table_level <- c("label", "numeric_value", "descriptor", "source_label")

#' Convert a rubric between long and wide tables
#'
#' @param rubric A [rubric_spec()] object.
#' @param data A data frame using the columns returned by `as_rubric_table()`.
#' @param layout Either `"long"` (one row per category) or `"wide"` (one row
#'   per trait).
#' @return `as_rubric_table()` returns a base data frame.
#'   `rubric_from_data_frame()` returns a validated `rubric_spec`.
#' @details Both layouts include rubric ID, name and description, trait ID,
#'   name and description, and one-based `trait_order`. Long tables add
#'   one-based `level_order`, `label`, `numeric_value`, `descriptor` and
#'   `source_label`. Wide tables repeat the four category columns with
#'   suffixes `_1`, `_2`, and so on. A terminal unused slot has empty text and
#'   `NA_real_` for its code. Column order and row order do not affect import.
#'   Orders must be consecutive and metadata repeated across rows must agree.
#'
#' Text columns must be character, with empty strings for empty guidance.
#' An `NA` code means implicit coding, and explicit codes must be supplied for
#' every category of a trait. See `summary(rubric)` for resolved codes.
#' `source_label` is normally empty. When present, it is a JSON number token
#' preserving the native numeric scalar behind a category label.
#' @export
#' @examples
#' trait <- rubric_trait("01", "Evidence", "", c(Absent = 0, Present = 3))
#' rubric <- rubric_spec("001", "Writing", list(trait))
#' wide <- as_rubric_table(rubric, "wide")
#' identical(rubric_from_data_frame(wide, "wide"), rubric)
as_rubric_table <- function(rubric, layout = c("long", "wide")) {
  layout <- match.arg(layout)
  rubric <- validate_rubric_object(rubric)
  rows <- lapply(seq_along(rubric$traits), function(i) {
    trait <- rubric$traits[[i]]
    data.frame(
      rubric_id = rubric$rubric_id, rubric_name = rubric$name,
      rubric_description = rubric$description,
      trait_id = trait$trait_id, trait_name = trait$name,
      trait_description = trait$description, trait_order = i,
      level_order = seq_along(trait$levels),
      label = vapply(trait$levels, "[[", character(1), "label"),
      numeric_value = vapply(trait$levels, function(level) {
        if (is.null(level$numeric_value)) NA_real_ else level$numeric_value
      }, numeric(1)),
      descriptor = vapply(trait$levels, "[[", character(1), "description"),
      source_label = vapply(trait$levels, function(level) {
        if (is.null(level$source_label)) "" else level$source_label
      }, character(1))
    )
  })
  if (layout == "long") {
    return(do.call(rbind, rows))
  }

  count <- max(vapply(rows, nrow, integer(1)))
  wide <- lapply(rows, function(trait) {
    levels <- trait[rubric_table_level]
    padding <- seq_len(count) > nrow(levels)
    levels <- levels[seq_len(count), , drop = FALSE]
    levels[padding, c("label", "descriptor", "source_label")] <- ""
    fields <- unlist(lapply(seq_len(count), function(i) {
      stats::setNames(as.list(levels[i, ]), paste0(rubric_table_level, "_", i))
    }), recursive = FALSE)
    cbind(trait[1L, rubric_table_metadata], as.data.frame(fields))
  })
  do.call(rbind, wide)
}

#' @rdname as_rubric_table
#' @export
rubric_from_data_frame <- function(data, layout = c("long", "wide")) {
  rubric_from_table(data, match.arg(layout), file_cells = FALSE)
}

validate_rubric_object <- function(rubric) {
  if (!inherits(rubric, "rubric_spec")) {
    stop("`rubric` must be a rubric_spec object.", call. = FALSE)
  }
  do.call(rubric_spec, unclass(rubric))
}

rubric_table_columns <- function(data, layout) {
  if (!is.data.frame(data) || !nrow(data) || anyNA(names(data)) ||
      anyDuplicated(names(data))) {
    stop("A rubric table must have data rows and unique column names.", call. = FALSE)
  }
  if (layout == "long") {
    expected <- c(rubric_table_metadata, "level_order", rubric_table_level)
  } else {
    slots <- (ncol(data) - length(rubric_table_metadata)) / length(rubric_table_level)
    if (slots < 2 || slots != floor(slots)) {
      stop("A wide rubric table needs complete category columns for at least two slots.",
           call. = FALSE)
    }
    expected <- c(rubric_table_metadata, unlist(lapply(seq_len(slots), function(i) {
      paste0(rubric_table_level, "_", i)
    })))
  }
  missing <- setdiff(expected, names(data))
  extra <- setdiff(names(data), expected)
  if (length(missing) || length(extra)) {
    stop(paste0("Invalid ", layout, " rubric table columns.",
                if (length(missing)) paste(" Missing:", paste(missing, collapse = ", ")),
                if (length(extra)) paste(" Unexpected:", paste(extra, collapse = ", "))),
         call. = FALSE)
  }
  expected
}

rubric_from_table <- function(data, layout, file_cells) {
  columns <- rubric_table_columns(data, layout)
  data <- as.data.frame(data)[columns]
  orders <- intersect(c("trait_order", "level_order"), columns)
  codes <- grep("^numeric_value(?:_|$)", columns, perl = TRUE, value = TRUE)
  for (field in setdiff(columns, c(orders, codes))) {
    data[[field]] <- assessment_text(data[[field]], field)
  }
  for (field in c(orders, codes)) {
    value <- data[[field]]
    if (file_cells) {
      value <- rubric_table_numbers(value, field, field %in% orders)
    }
    if (!is.vector(value, "numeric")) {
      stop(sprintf("`%s` must contain numbers.", field), call. = FALSE)
    }
    invalid <- if (field %in% orders) {
      !is.finite(value) | value < 1 | value != floor(value)
    } else {
      is.nan(value) | is.infinite(value)
    }
    if (any(invalid)) {
      assessment_invalid(field, "contains invalid numbers", invalid)
    }
    data[[field]] <- value
  }

  if (layout == "wide") {
    data <- rubric_wide_to_long(data)
  }
  shared <- rubric_table_constant(data, rubric_table_metadata[1:3])
  orders <- sort(unique(data$trait_order))
  if (!all(orders == seq_along(orders))) {
    stop("`trait_order` must be consecutive starting at 1.", call. = FALSE)
  }
  traits <- lapply(orders, function(i) {
    rows <- data[data$trait_order == i, , drop = FALSE]
    trait <- rubric_table_constant(rows, rubric_table_metadata[4:6])
    rows <- rows[order(rows$level_order), , drop = FALSE]
    if (!all(rows$level_order == seq_len(nrow(rows)))) {
      stop(sprintf("Trait at order %d needs unique consecutive `level_order` values starting at 1.",
                   i), call. = FALSE)
    }
    levels <- lapply(seq_len(nrow(rows)), function(j) {
      code <- rows$numeric_value[[j]]
      source <- rows$source_label[[j]]
      rubric_level(rows$label[[j]], rows$descriptor[[j]],
                   if (!is.na(code)) code, if (nzchar(source)) source)
    })
    rubric_trait(trait[[1L]], trait[[2L]], trait[[3L]], levels)
  })
  rubric_spec(shared[[1L]], shared[[2L]], traits, shared[[3L]])
}

rubric_table_constant <- function(data, fields) {
  lapply(fields, function(field) {
    values <- unique(data[[field]])
    if (length(values) != 1L) {
      stop(sprintf("Conflicting `%s` values in the rubric table.", field), call. = FALSE)
    }
    values[[1L]]
  })
}

rubric_wide_to_long <- function(data) {
  assessment_unique(data$trait_order, "trait_order")
  count <- (ncol(data) - length(rubric_table_metadata)) / length(rubric_table_level)
  long <- lapply(seq_len(nrow(data)), function(i) {
    row <- data[i, , drop = FALSE]
    levels <- lapply(rubric_table_level, function(field) {
      unlist(row[paste0(field, "_", seq_len(count))], use.names = FALSE)
    })
    levels <- as.data.frame(stats::setNames(levels, rubric_table_level))
    present <- nzchar(levels$label)
    if (!all(present == (seq_len(count) <= sum(present))) ||
        any(nzchar(levels$descriptor[!present]) | nzchar(levels$source_label[!present]) |
            !is.na(levels$numeric_value[!present]))) {
      stop(sprintf("Wide table row %d needs consecutive categories followed by empty slots.",
                   i), call. = FALSE)
    }
    if (sum(present) < 2L) {
      stop(sprintf("Wide table row %d needs at least two categories.", i), call. = FALSE)
    }
    cbind(row[rep(1L, sum(present)), rubric_table_metadata], level_order = which(present),
          levels[present, , drop = FALSE])
  })
  do.call(rbind, long)
}

rubric_table_numbers <- function(value, field, order) {
  value <- assessment_text(value, field)
  empty <- value == ""
  pattern <- if (order) "\\A[1-9][0-9]*\\z" else rubric_decimal_pattern
  invalid <- !grepl(pattern, value, perl = TRUE) & (!empty | order)
  if (any(invalid)) {
    assessment_invalid(field, "must contain decimal numbers", invalid)
  }
  result <- rep(NA_real_, length(value))
  if (any(!empty)) {
    result[!empty] <- parse_decimal_labels(value[!empty])
  }
  if (any(!is.finite(result[!empty]))) {
    assessment_invalid(field, "must contain finite numbers", !empty & !is.finite(result))
  }
  result
}
