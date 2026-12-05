#' Construct an ordinal rubric
#'
#' Assemble a rubric from ordered traits and ordered levels. Each trait has
#' its own scale.
#'
#' @param label A nonblank character category label, kept verbatim.
#' @param description Character guidance stored verbatim. It is required for
#'   a trait and defaults to an empty string for a level or rubric.
#' @param numeric_value A finite numeric code, or `NULL` for implicit coding.
#'   Codes are stored as doubles.
#' @param source_label Optional JSON number token for a native numeric label.
#'   Its canonical label must match `label`.
#' @param trait_id,rubric_id A single nonempty character ID without surrounding
#'   whitespace or ASCII control characters.
#' @param name A character display name.
#' @param levels A list of at least two `rubric_level` objects, in order, or a
#'   named numeric vector whose names are labels and whose values are explicit
#'   codes. Labels must be unique within each trait.
#' @param traits A nonempty ordered list of `rubric_trait` objects with
#'   unique IDs.
#' @details Supply finite, strictly increasing codes for every level, or leave
#'   coding implicit for every level. Omission and `NULL` both request implicit
#'   coding. A supplied zero is an explicit code. With implicit coding, wholly
#'   numeric labels supply their numeric values, which must also increase
#'   strictly. Other scales use zero-based indices, with a warning when a
#'   numeric label in a mixed scale differs from its index. Category labels
#'   are retained even when they supply numeric values.
#' @return `rubric_level()`, `rubric_trait()`, and `rubric_spec()` return S3
#'   lists containing the supplied fields. `summary()` on a rubric returns
#'   a data frame of ordered trait IDs, category labels, resolved numeric
#'   codes, and coding rules. `print()` displays the rubric ID, name, counts
#'   and category summary, then returns the rubric invisibly.
#' @export
#' @examples
#' quality <- rubric_trait("01", "Quality", "Judge clarity.", list(
#'   rubric_level("Beginning", "A claim appears.", 0),
#'   rubric_level("Developing", "Some evidence is present.", 2),
#'   rubric_level("Advanced", "The evidence supports the claim.", 7)
#' ))
#' organization <- rubric_trait("02", "Organization", "", c(Loose = 0, Clear = 3))
#' rubric <- rubric_spec("001", "Writing", list(quality, organization))
#' summary(rubric)
rubric_level <- function(label, description = "", numeric_value = NULL,
                         source_label = NULL) {
  label <- assessment_text(label, "label", 1L, "label")
  description <- assessment_text(description, "description", 1L)
  if (!is.null(numeric_value) &&
      (!is.vector(numeric_value, "numeric") || length(numeric_value) != 1L ||
       !is.finite(numeric_value))) {
    stop("`numeric_value` must be NULL or one finite number.", call. = FALSE)
  }
  level <- list(label = unname(label), description = unname(description),
                numeric_value = if (!is.null(numeric_value)) as.double(numeric_value))
  if (!is.null(source_label)) {
    source_label <- rubric_source_label(source_label)
    if (!identical(unname(source_label), unname(label))) {
      stop("`source_label` must represent the same category as `label`.", call. = FALSE)
    }
    level$source_label <- unname(source_label)
  }
  structure(level, class = "rubric_level")
}

#' @rdname rubric_level
#' @export
rubric_trait <- function(trait_id, name, description, levels) {
  if (is.vector(levels, "numeric") && !is.null(names(levels))) {
    levels <- Map(function(label, code) rubric_level(label, numeric_value = code),
                  names(levels), levels)
  }
  new_rubric_trait(trait_id, name, description, levels, warn_mixed = TRUE)
}

new_rubric_trait <- function(trait_id, name, description, levels, warn_mixed) {
  trait_id <- assessment_text(trait_id, "trait_id", 1L, "id")
  name <- assessment_text(name, "name", 1L)
  description <- assessment_text(description, "description", 1L)
  assessment_objects(levels, "rubric_level", "levels", 2L)
  levels <- lapply(unname(levels), function(level) do.call(rubric_level, unclass(level)))
  trait <- structure(list(trait_id = unname(trait_id), name = unname(name),
                          description = unname(description), levels = levels),
                     class = "rubric_trait")
  trait_coding(trait, warn_mixed)
  trait
}

#' @rdname rubric_level
#' @export
rubric_spec <- function(rubric_id, name, traits, description = "") {
  rubric_id <- assessment_text(rubric_id, "rubric_id", 1L, "id")
  name <- assessment_text(name, "name", 1L)
  description <- assessment_text(description, "description", 1L)
  assessment_objects(traits, "rubric_trait", "traits", 1L)
  traits <- lapply(unname(traits), function(trait) {
    do.call(new_rubric_trait, c(unclass(trait), list(warn_mixed = FALSE)))
  })
  assessment_unique(vapply(traits, "[[", character(1), "trait_id"), "trait_id")
  structure(list(rubric_id = unname(rubric_id), name = unname(name),
                 description = unname(description), traits = traits), class = "rubric_spec")
}

trait_coding <- function(trait, warn_mixed = FALSE) {
  labels <- vapply(trait$levels, "[[", character(1), "label")
  assessment_unique(labels, "label")
  explicit <- vapply(trait$levels, function(level) !is.null(level$numeric_value),
                     logical(1))
  if (any(explicit)) {
    if (!all(explicit)) {
      stop("Supply `numeric_value` for every level or for none.", call. = FALSE)
    }
    codes <- vapply(trait$levels, "[[", numeric(1), "numeric_value")
    coding <- "explicit"
  } else {
    codes <- numeric_category_labels(labels)
    coding <- "numeric"
    if (anyNA(codes)) {
      indices <- seq_along(labels) - 1L
      if (warn_mixed && any(codes != indices, na.rm = TRUE)) {
        warning("Mixed numeric and textual labels use zero-based indices. ",
                "Supply explicit codes to choose another mapping.", call. = FALSE)
      }
      codes <- as.double(indices)
      coding <- "indices"
    }
  }
  if (any(codes[-1L] <= codes[-length(codes)])) {
    stop("Numeric category codes must be unique and strictly increasing in level order.",
         call. = FALSE)
  }
  data.frame(trait_id = trait$trait_id, label = labels, numeric_value = codes,
             coding_kind = coding)
}

numeric_category_labels <- function(labels) {
  # Match the pinned float-label syntax, including decimal digits outside ASCII,
  # digit separators, and decimal exponents. Leave the original labels intact.
  spaces <- "[\\x{0009}-\\x{000D}\\x{0085}\\p{Z}]"
  candidate <- gsub(paste0("\\A", spaces, "+|", spaces, "+\\z"),
                    "", labels, perl = TRUE)
  digits <- "\\p{Nd}(?:_?\\p{Nd})*"
  decimal <- paste0("\\A[+-]?(?:", digits, "(?:\\.(?:", digits, ")?)?|\\.",
                    digits, ")(?:[eE][+-]?", digits, ")?\\z")
  numeric <- grepl(decimal, candidate, perl = TRUE)
  special <- grepl("\\A[+-]?(?:inf(?:inity)?|nan)\\z", candidate,
                   ignore.case = TRUE, perl = TRUE, useBytes = TRUE)
  values <- rep(NA_real_, length(labels))
  ascii <- candidate[numeric]
  matches <- gregexpr("(?![0-9])\\p{Nd}", ascii, perl = TRUE)
  regmatches(ascii, matches) <- lapply(regmatches(ascii, matches), function(digits) {
    vapply(digits, unicode_decimal_digit, character(1), USE.NAMES = FALSE)
  })
  if (length(ascii)) {
    values[numeric] <- parse_decimal_labels(ascii)
  }
  if (any(special) || any(!is.finite(values[numeric]))) {
    stop("Numeric category labels must be finite.", call. = FALSE)
  }
  values
}

parse_decimal_labels <- function(ascii) {
  ascii <- gsub("_", "", ascii, fixed = TRUE)
  mantissa <- sub("[eE].*$", "", ascii)
  exponent <- sub("^[^eE]*[eE]?", "", ascii)
  exponent[exponent == ""] <- "0"
  power <- as.double(exponent)
  fraction <- sub("^[^.]*\\.?", "", mantissa)

  # Integer mantissas avoid a locale-dependent decimal point in jsonlite.
  # Beyond this bound, the decimal shift cannot change overflow or underflow.
  shift <- abs(power) <= nchar(ascii) + 400
  exponent[shift] <- sprintf("%.0f", power[shift] - nchar(fraction[shift]))
  mantissa <- sub(".", "", mantissa, fixed = TRUE)
  mantissa <- sub("^\\+?(-?)0*(?=[0-9])", "\\1", mantissa, perl = TRUE)
  tokens <- paste0(mantissa, "e", exponent, collapse = ",")
  vapply(jsonlite::parse_json(paste0("[", tokens, "]")), identity, numeric(1))
}

unicode_decimal_digit <- function(digit) {
  # Unicode decimal digits occur in runs of ten, sometimes adjacent.
  codepoint <- utf8ToInt(digit)
  start <- codepoint
  while (grepl("\\A\\p{Nd}\\z", intToUtf8(start - 1L), perl = TRUE)) {
    start <- start - 1L
  }
  as.character((codepoint - start) %% 10L)
}

#' @rdname rubric_level
#' @param x,object A `rubric_spec` object.
#' @param ... Additional arguments (unused).
#' @export
summary.rubric_spec <- function(object, ...) {
  do.call(rbind, lapply(object$traits, trait_coding))
}

#' @rdname rubric_level
#' @export
print.rubric_spec <- function(x, ...) {
  categories <- summary(x)
  n_traits <- length(x$traits)
  n_levels <- nrow(categories)
  cat("<rubric_spec ", x$rubric_id, ">\n", sep = "")
  cat(encodeString(x$name, quote = '"'), " (", n_traits,
      ngettext(n_traits, " trait", " traits"), ", ", n_levels, " categories)\n", sep = "")
  print(categories, row.names = FALSE)
  invisible(x)
}
